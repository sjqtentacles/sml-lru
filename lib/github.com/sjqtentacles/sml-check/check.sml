(* check.sml

   Implementation of sml-check. See check.sig for the contract.

   The design is the Hedgehog model of INTEGRATED, LAZY shrinking: a generator
   is a pure function from a size and a seed to a `rose` -- a value paired with
   a lazily-unfolded forest of strictly-smaller candidates. Because the shrink
   tree travels with the value, the structure-preserving combinators
   (`map`/`bind`/`filter`/`suchThat`/tuples) automatically carry shrinking,
   unlike a separate `shrink : 'a -> 'a list` function that `map`/`bind` would
   have to discard.

   Randomness comes from the shared sml-prng SplitMix64 (vendored), so seeds
   line up with the rest of the ecosystem; all arithmetic is on Word64, so the
   stream -- and hence every generated case and minimal counterexample -- is
   byte-identical on MLton and Poly/ML. *)

structure Check :> CHECK =
struct
  (* The shared, byte-identical RNG. *)
  structure R = Prng.SplitMix64

  type seed = Word64.word

  exception GenFailure of string

  (* ---- Lazy rose trees ----------------------------------------------- *)

  datatype 'a rose = Rose of 'a * (unit -> 'a rose list)

  fun root (Rose (x, _)) = x
  fun children (Rose (_, cs)) = cs ()

  fun roseMap f (Rose (x, cs)) =
    Rose (f x, fn () => List.map (roseMap f) (cs ()))

  (* Monadic bind on rose trees: shrink the outer value (re-running k on each
     outer shrink) and then offer the inner shrinks. This is what makes
     `bind` preserve integrated shrinking. An outer shrink from which k cannot
     generate a value is not a candidate, so it is dropped. *)
  fun roseBind (Rose (x, xs)) k =
    let val Rose (y, ys) = k x
    in Rose (y, fn () =>
         List.mapPartial
           (fn t => SOME (roseBind t k) handle GenFailure _ => NONE) (xs ())
         @ ys ())
    end

  (* Unfold a user shrinker into a tree. A shrinker may offer a value again
     (`fn n => [n div 2]` maps ~1 to ~1), which would unfold to an endless
     path, so nothing is unfolded below depth `maxUnfoldDepth`. *)
  val maxUnfoldDepth = 10000

  fun roseUnfold shr x =
    let
      fun go d v =
        Rose (v, fn () =>
          if d >= maxUnfoldDepth then [] else List.map (go (d + 1)) (shr v))
    in go 0 x end

  (* Pair two trees, shrinking the left then the right. *)
  fun roseTuple2 (ra, rb) =
    Rose ((root ra, root rb), fn () =>
      List.map (fn ra' => roseTuple2 (ra', rb)) (children ra)
      @ List.map (fn rb' => roseTuple2 (ra, rb')) (children rb))

  fun roseTuple3 (ra, rb, rc) =
    Rose ((root ra, root rb, root rc), fn () =>
      List.map (fn ra' => roseTuple3 (ra', rb, rc)) (children ra)
      @ List.map (fn rb' => roseTuple3 (ra, rb', rc)) (children rb)
      @ List.map (fn rc' => roseTuple3 (ra, rb, rc')) (children rc))

  (* Keep only the candidates whose root satisfies p (recursively). *)
  fun filterRose p (Rose (x, cs)) =
    Rose (x, fn () =>
      List.mapPartial
        (fn r => if p (root r) then SOME (filterRose p r) else NONE)
        (cs ()))

  (* ---- Generators ---------------------------------------------------- *)

  (* A generator: size -> RNG state -> value-with-shrink-tree. Pure. *)
  type 'a gen = int -> R.state -> 'a rose

  (* Split a state into two independent states (for combining sub-gens). *)
  fun split (st : R.state) : R.state * R.state =
    let val (w, st') = R.next st in (R.seed w, st') end

  fun pure x = (fn _ => fn _ => Rose (x, fn () => []))

  fun map f g = (fn size => fn st => roseMap f (g size st))

  fun bind g k =
    (fn size => fn st =>
       let val (l, r) = split st
           val t = g size l
       in roseBind t (fn a => k a size r) end)

  fun tuple2 (ga, gb) =
    (fn size => fn st =>
       let val (l, r) = split st
       in roseTuple2 (ga size l, gb size r) end)

  fun tuple3 (ga, gb, gc) =
    (fn size => fn st =>
       let val (l, m) = split st
           val (m1, r) = split m
       in roseTuple3 (ga size l, gb size m1, gc size r) end)

  fun map2 f ga gb = map (fn (a, b) => f a b) (tuple2 (ga, gb))

  fun noShrink g = (fn size => fn st => Rose (root (g size st), fn () => []))

  (* The first try uses the given state, so `filter` does not change a value
     that passes. Each retry runs on a fresh state seeded from the next output
     word (as `check` does per case); stepping the state itself would hand most
     of the rejected value's draws to the next try. The size grows by one every
     ten tries, so a predicate that no small value satisfies can still be met. *)
  val maxFilterTries = 1000

  fun filter p g =
    (fn size => fn st =>
       let
         (* st: the state for this try; src: where the next retry's seed comes
            from *)
         fun loop (k, st, src) =
           if k >= maxFilterTries then
             raise GenFailure
               ("filter: no value satisfied the predicate in "
                ^ Int.toString maxFilterTries ^ " tries")
           else
             let
               val t = g (size + k div 10) st
             in
               if p (root t) then filterRose p t
               else
                 let val (w, src') = R.next src
                 in loop (k + 1, R.seed w, src') end
             end
       in loop (0, st, st) end)

  fun suchThat g p = filter p g

  fun sized f = (fn size => fn st => f size size st)
  fun resize m g = (fn _ => fn st => g m st)
  val getSize : int gen = (fn size => fn _ => Rose (size, fn () => []))

  fun scale f g = (fn size => fn st => g (Int.max (0, f size)) st)
  fun delay th = (fn size => fn st => th () size st)

  (* ---- User-defined generators --------------------------------------- *)

  type 'a shrink = 'a -> 'a list

  (* The function gets a seed of its own: the next output word of the state. *)
  fun fromRose f = (fn size => fn st => f size (#1 (R.next st)))

  fun shrinkWith shr g = (fn size => fn st => roseUnfold shr (root (g size st)))

  (* ---- Integer shrinking toward a target ----------------------------- *)

  (* Candidates between 0 and n that approach 0, biggest jump first; uses
     `quot` (truncates toward zero) so negative n terminate (unlike `div`,
     where ~1 div 2 = ~1 loops forever). *)
  fun shrinkInt n =
    if n = 0 then []
    else
      let
        fun halves cur acc =
          if cur = 0 then List.rev acc
          else halves (Int.quot (cur, 2)) ((n - cur) :: acc)
        val cands = 0 :: halves n []
        fun dedup [] _ = []
          | dedup (x :: xs) seen =
              if x = n orelse List.exists (fn y => y = x) seen
              then dedup xs seen
              else x :: dedup xs (x :: seen)
      in dedup cands [] end

  (* Shrink x toward an arbitrary target by translation. *)
  fun shrinkTowards target x =
    List.map (fn d => target + d) (shrinkInt (x - target))

  (* Build an integer rose tree, shrinking toward `target`, constrained to
     [lo, hi]. *)
  fun intTreeIn (lo, hi, target) x =
    Rose (x, fn () =>
      List.map (intTreeIn (lo, hi, target))
        (List.filter (fn c => c >= lo andalso c <= hi andalso c <> x)
           (shrinkTowards target x)))

  (* The same candidates as `shrinkInt`, in the same order, on IntInf (so the
     distance to the origin cannot overflow) and on Word64. *)
  fun shrinkInf (n : IntInf.int) =
    if n = 0 then []
    else
      let
        fun halves (cur, acc) =
          if cur = 0 then List.rev acc
          else halves (IntInf.quot (cur, 2), (n - cur) :: acc)
      in halves (n, []) end

  fun infTree (origin : IntInf.int) x =
    Rose (x, fn () =>
      List.map (fn d => infTree origin (origin + d)) (shrinkInf (x - origin)))

  fun shrinkWord (n : Word64.word) =
    if n = 0w0 then []
    else
      let
        fun halves (cur, acc) =
          if cur = 0w0 then List.rev acc
          else halves (Word64.>> (cur, 0w1), (n - cur) :: acc)
      in halves (n, []) end

  (* x >= lo; every candidate lies in [lo, x) *)
  fun wordTree (lo : Word64.word) x =
    Rose (x, fn () =>
      List.map (fn d => wordTree lo (lo + d)) (shrinkWord (x - lo)))

  (* ---- Primitive generators ------------------------------------------ *)

  fun choose (lo, hi) =
    if lo > hi then raise Domain
    else
      let val target = if lo <= 0 andalso 0 <= hi then 0 else lo
      in (fn _ => fn st =>
            let val (v, _) = R.intRange (lo, hi) st
            in intTreeIn (lo, hi, target) v end)
      end

  fun intRange (lo, hi) = choose (lo, hi)

  (* The same draw as `choose (lo, hi)`, shrinking toward `origin`. *)
  fun chooseFrom { lo, hi, origin } =
    if lo > origin orelse origin > hi then raise Domain
    else
      let val o' = Int.toLarge origin
      in (fn _ => fn st =>
            let val (v, _) = R.intRange (lo, hi) st
            in roseMap Int.fromLarge (infTree o' (Int.toLarge v)) end)
      end

  (* size-bounded ints, both signs, shrinking toward 0 *)
  val int : int gen =
    sized (fn n => let val b = Int.max (1, n) in choose (~b, b) end)

  val bool : bool gen =
    (fn _ => fn st =>
       let val (bv, _) = R.bool st
       in Rose (bv, fn () => if bv then [Rose (false, fn () => [])] else []) end)

  val real : real gen =
    (fn _ => fn st =>
       let val (rv, _) = R.real01 st
       in Rose (rv, fn () =>
            if Real.== (rv, 0.0) then [] else [Rose (0.0, fn () => [])])
       end)

  fun realRange (lo, hi) =
    let val target = if lo <= 0.0 andalso 0.0 <= hi then 0.0 else lo
    in (fn _ => fn st =>
          let val (u, _) = R.real01 st
              val v = lo + u * (hi - lo)
          in Rose (v, fn () =>
               if Real.== (v, target) then [] else [Rose (target, fn () => [])])
          end)
    end

  (* The same draw as `realRange (lo, hi)`. A value offers the origin, its
     integer part, and then points that halve the distance to the origin;
     every candidate is strictly nearer the origin than its parent, so the
     tree is finite. *)
  fun realFrom { lo, hi, origin } =
    if not (Real.isFinite lo andalso Real.isFinite hi andalso Real.isFinite origin
            andalso Real.isFinite (hi - lo))
       orelse lo > origin orelse origin > hi
    then raise Domain
    else
      let
        fun tree x =
          Rose (x, fn () =>
            let
              val d = x - origin
              val dist = Real.abs d
              fun halves (k, step, acc) =
                if k > 60 then List.rev acc
                else halves (k + 1, step / 2.0, (x - step) :: acc)
              val cands = origin :: Real.realTrunc x :: halves (1, d / 2.0, [])
              fun ok c =
                c >= lo andalso c <= hi andalso Real.abs (c - origin) < dist
              fun dedup ([], _) = []
                | dedup (c :: cs, seen) =
                    if not (ok c) orelse List.exists (fn y => Real.== (y, c)) seen
                    then dedup (cs, seen)
                    else c :: dedup (cs, c :: seen)
            in List.map tree (dedup (cands, [])) end)
      in (fn _ => fn st =>
            let val (u, _) = R.real01 st
            in tree (lo + u * (hi - lo)) end)
      end

  fun charRange (lo, hi) =
    let
      val a = Char.ord lo and b = Char.ord hi
      val target = a
    in
      if a > b then raise Domain
      else (fn _ => fn st =>
              let val (v, _) = R.intRange (a, b) st
              in roseMap Char.chr (intTreeIn (a, b, target) v) end)
    end

  (* printable ASCII, shrinking toward 'a' *)
  val char : char gen =
    let val target = Char.ord #"a"
    in (fn _ => fn st =>
          let val (v, _) = R.intRange (32, 126) st
          in roseMap Char.chr (intTreeIn (32, 126, target) v) end)
    end

  (* ---- Words, big integers, character classes ------------------------ *)

  val word64 : Word64.word gen =
    (fn _ => fn st => wordTree 0w0 (#1 (R.next st)))

  (* Uniform in [lo, hi] by rejection, shrinking toward lo. *)
  fun word64Range (lo : Word64.word, hi) =
    if lo > hi then raise Domain
    else
      let
        val span = hi - lo + 0w1   (* 0w0 when the range is every word *)
        fun draw s =
          let val (w, s') = R.next s in
            if span = 0w0 then w
            else
              let val zone = (0w0 - span) mod span   (* 2^64 mod span *)
              in if w >= zone then w mod span else draw s' end
          end
      in (fn _ => fn st => wordTree lo (lo + draw st)) end

  val word32 : Word32.word gen =
    (fn _ => fn st =>
       let val (w, _) = R.next st
       in roseMap (fn x => Word32.fromLarge (Word64.toLarge x))
            (wordTree 0w0 (Word64.>> (w, 0w32)))
       end)

  val word8 : Word8.word gen =
    (fn _ => fn st =>
       let val (v, _) = R.intRange (0, 255) st
       in roseMap Word8.fromInt (intTreeIn (0, 255, 0) v) end)

  (* Uniform in [lo, hi]: as many 64-bit words as the span needs, masked to
     its bit length, redrawn while above the span (under half the time).
     Shrinks toward 0, or toward the bound nearest 0. *)
  fun intInfRange (lo : IntInf.int, hi : IntInf.int) =
    if lo > hi then raise Domain
    else
      let
        val m = hi - lo
        val origin : IntInf.int =
          if lo <= 0 andalso 0 <= hi then 0 else if lo > 0 then lo else hi
        val bits = if m = 0 then 0 else IntInf.log2 m + 1
        val nwords = (bits + 63) div 64
        val modulus = IntInf.pow (2, bits)
        val base = IntInf.pow (2, 64)
        fun take (0, acc, s) = (acc, s)
          | take (k, acc, s) =
              let val (w, s') = R.next s
              in take (k - 1, acc * base + Word64.toLargeInt w, s') end
        fun draw s =
          let
            val (v0, s') = take (nwords, 0, s)
            val v = v0 mod modulus
          in if v <= m then v else draw s' end
      in (fn _ => fn st => infTree origin (lo + (if m = 0 then 0 else draw st))) end

  (* A character drawn from a table, shrinking toward its first entry. *)
  fun charFrom (table : string) : char gen =
    let val n = String.size table
    in (fn _ => fn st =>
          let val (i, _) = R.intRange (0, n - 1) st
          in roseMap (fn j => String.sub (table, j)) (intTreeIn (0, n - 1, 0) i) end)
    end

  val lowers = "abcdefghijklmnopqrstuvwxyz"
  val uppers = "ABCDEFGHIJKLMNOPQRSTUVWXYZ"
  val digits = "0123456789"

  val digit    : char gen = charFrom digits
  val lower    : char gen = charFrom lowers
  val upper    : char gen = charFrom uppers
  val alpha    : char gen = charFrom (lowers ^ uppers)
  val alphaNum : char gen = charFrom (lowers ^ uppers ^ digits)

  fun charAround (hi : int) : char gen =
    let val target = Char.ord #"a"
    in (fn _ => fn st =>
          let val (v, _) = R.intRange (0, hi) st
          in roseMap Char.chr (intTreeIn (0, hi, target) v) end)
    end

  val ascii    : char gen = charAround 127
  val byteChar : char gen = charAround 255

  (* ---- List interleaving (integrated list shrinking) ----------------- *)

  fun dropAt (i, xs) = List.take (xs, i) @ List.drop (xs, i + 1)
  fun replaceAt (i, xs, y) = List.take (xs, i) @ (y :: List.drop (xs, i + 1))

  (* Interleave element trees into a tree of lists. Children offer (a) the
     list with each single element removed (shrinks length toward []), then
     (b) the list with each element replaced by one of its own shrinks. *)
  fun interleave (trees : 'a rose list) : 'a list rose =
    let val n = List.length trees in
      Rose (List.map root trees, fn () =>
        let
          val drops = List.tabulate (n, fn i => interleave (dropAt (i, trees)))
          val elemShrinks =
            List.concat (List.tabulate (n, fn i =>
              List.map (fn ci => interleave (replaceAt (i, trees, ci)))
                (children (List.nth (trees, i)))))
        in drops @ elemShrinks end)
    end

  (* Fixed-length interleave: element shrinks only, never changes length. *)
  fun interleaveFixed (trees : 'a rose list) : 'a list rose =
    let val n = List.length trees in
      Rose (List.map root trees, fn () =>
        List.concat (List.tabulate (n, fn i =>
          List.map (fn ci => interleaveFixed (replaceAt (i, trees, ci)))
            (children (List.nth (trees, i))))))
    end

  fun buildTrees (g, len, size, st) =
    let
      fun loop (0, _, acc) = List.rev acc
        | loop (k, s, acc) =
            let val (l, r) = split s
            in loop (k - 1, r, g size l :: acc) end
    in loop (len, st, []) end

  fun listOf g =
    (fn size => fn st =>
       let
         val (len, st1) = R.intRange (0, Int.max (0, size)) st
       in interleave (buildTrees (g, len, size, st1)) end)

  fun listOfLen len g =
    (fn size => fn st =>
       interleaveFixed (buildTrees (g, Int.max (0, len), size, st)))

  fun vectorOf n g = listOfLen n g

  fun nonEmptyListOf g =
    map (fn (x, xs) => x :: xs) (tuple2 (g, listOf g))

  fun stringOf cg = map String.implode (listOf cg)
  val string : string gen = stringOf char

  (* ---- Chunked list shrinking (the newer collection generators) ------ *)

  (* As `interleave`, on a vector, with the removals in Hedgehog's order: all
     n elements, then each aligned run of n/2, of n/4, ..., of 1, never going
     below `minLen`; after those, each element replaced by one of its own
     shrinks, where `accept (i, y, trees)` allows y at position i. *)
  fun interleaveChunks (minLen : int,
                        accept : int * 'a * 'a rose vector -> bool)
                       (trees : 'a rose vector) : 'a list rose =
    let val n = Vector.length trees in
      Rose (Vector.foldr (fn (t, acc) => root t :: acc) [] trees, fn () =>
        let
          fun sizes k = if k <= 0 then [] else k :: sizes (k div 2)
          val ks = List.filter (fn k => n - k >= minLen) (sizes n)
          fun without (off, k) =
            Vector.tabulate (n - k, fn i =>
              Vector.sub (trees, if i < off then i else i + k))
          fun removals k =
            List.tabulate (n div k, fn j =>
              interleaveChunks (minLen, accept) (without (j * k, k)))
          fun replaced (i, ci) =
            Vector.tabulate (n, fn j => if j = i then ci else Vector.sub (trees, j))
          val elemShrinks =
            List.concat (List.tabulate (n, fn i =>
              List.mapPartial
                (fn ci =>
                   if accept (i, root ci, trees)
                   then SOME (interleaveChunks (minLen, accept) (replaced (i, ci)))
                   else NONE)
                (children (Vector.sub (trees, i)))))
        in List.concat (List.map removals ks) @ elemShrinks end)
    end

  fun anyValue _ = true

  (* The same draws, so the same values, as `listOf`; chunked shrinking. *)
  fun listChunked g =
    (fn size => fn st =>
       let val (len, st1) = R.intRange (0, Int.max (0, size)) st
       in interleaveChunks (0, anyValue)
            (Vector.fromList (buildTrees (g, len, size, st1)))
       end)

  fun listOfRange (lo, hi) g =
    if lo < 0 orelse lo > hi then raise Domain
    else
      (fn size => fn st =>
         let val (len, st1) = R.intRange (lo, hi) st
         in interleaveChunks (lo, anyValue)
              (Vector.fromList (buildTrees (g, len, size, st1)))
         end)

  fun leaf x = Rose (x, fn () => [])

  (* Each element is kept on a coin flip, in order. *)
  fun sublist xs =
    (fn _ => fn st =>
       let
         fun loop ([], _, acc) = List.rev acc
           | loop (x :: rest, s, acc) =
               let val (keep, s') = R.bool s
               in loop (rest, s', if keep then leaf x :: acc else acc) end
       in interleaveChunks (0, anyValue) (Vector.fromList (loop (xs, st, []))) end)

  (* A permutation p of 0..n-1 offers the identity, then for each i with
     p[i] <> i the permutation with i swapped into place; each of those has
     more fixed points than p, so the tree is finite. *)
  fun permTree (p : int vector) : int list rose =
    let
      val n = Vector.length p
      fun isId q = Vector.foldli (fn (i, x, ok) => ok andalso i = x) true q
      fun fix i =
        let
          val pi = Vector.sub (p, i)
          fun find j = if Vector.sub (p, j) = i then j else find (j + 1)
          val j = find 0
        in
          Vector.tabulate (n, fn k =>
            if k = i then i else if k = j then pi else Vector.sub (p, k))
        end
    in
      Rose (Vector.foldr (op ::) [] p, fn () =>
        if isId p then []
        else
          permTree (Vector.tabulate (n, fn i => i))
          :: List.map permTree
               (List.filter (not o isId)
                  (List.mapPartial
                     (fn i => if Vector.sub (p, i) <> i then SOME (fix i) else NONE)
                     (List.tabulate (n, fn i => i)))))
    end

  fun permutation n =
    if n < 0 then raise Domain
    else
      (fn _ => fn st =>
         let val (p, _) = R.shuffle (List.tabulate (n, fn i => i)) st
         in permTree (Vector.fromList p) end)

  fun shuffle xs =
    let val v = Vector.fromList xs
    in map (List.map (fn i => Vector.sub (v, i))) (permutation (Vector.length v)) end

  (* Length 0..size before duplicates (by `same`) are dropped, keeping the
     first of each. A replacement that would repeat another element is not
     offered, so every candidate is duplicate-free too. *)
  fun uniqueListOf same g =
    (fn size => fn st =>
       let
         val (len, st1) = R.intRange (0, Int.max (0, size)) st
         fun dedup ([], acc) = List.rev acc
           | dedup (t :: ts, acc) =
               if List.exists (fn u => same (root u, root t)) acc
               then dedup (ts, acc)
               else dedup (ts, t :: acc)
         fun accept (i, y, trees) =
           not (Option.isSome
                  (Vector.findi (fn (j, t) => j <> i andalso same (root t, y)) trees))
       in
         interleaveChunks (0, accept)
           (Vector.fromList (dedup (buildTrees (g, len, size, st1), [])))
       end)

  fun assocList (kg, vg) =
    uniqueListOf (fn ((k1, _), (k2, _)) => k1 = k2) (tuple2 (kg, vg))

  fun vector g = map Vector.fromList (listChunked g)
  fun array g = map Array.fromList (listChunked g)

  val bytes : Word8Vector.vector gen = map Word8Vector.fromList (listChunked word8)
  fun bytesOfLen n = map Word8Vector.fromList (listOfLen n word8)

  fun tuple4 (ga, gb, gc, gd) =
    map (fn ((a, b), (c, d)) => (a, b, c, d))
      (tuple2 (tuple2 (ga, gb), tuple2 (gc, gd)))

  fun tuple5 (ga, gb, gc, gd, ge) =
    map (fn ((a, b), (c, d, e)) => (a, b, c, d, e))
      (tuple2 (tuple2 (ga, gb), tuple3 (gc, gd, ge)))

  fun tuple6 (ga, gb, gc, gd, ge, gf) =
    map (fn ((a, b, c), (d, e, f)) => (a, b, c, d, e, f))
      (tuple2 (tuple3 (ga, gb, gc), tuple3 (gd, ge, gf)))

  (* ---- Choice combinators -------------------------------------------- *)

  fun oneof [] = raise Domain
    | oneof gs =
        let val v = Vector.fromList gs
            val k = Vector.length v in
          (fn size => fn st =>
             let val (i, st1) = R.intRange (0, k - 1) st
             in (Vector.sub (v, i)) size st1 end)
        end

  (* The same draw as `oneof`, so the same values; the index is a shrink tree
     too, so a value also shrinks to what an earlier alternative makes of the
     same state. *)
  fun choice [] = raise Domain
    | choice gs =
        let val v = Vector.fromList gs
            val k = Vector.length v in
          (fn size => fn st =>
             let val (i, st1) = R.intRange (0, k - 1) st
             in roseBind (intTreeIn (0, k - 1, 0) i)
                  (fn j => (Vector.sub (v, j)) size st1)
             end)
        end

  fun frequency [] = raise Domain
    | frequency pairs =
        let val total = List.foldl (fn ((w, _), acc) => acc + w) 0 pairs in
          if total <= 0 then raise Domain
          else
            (fn size => fn st =>
               let
                 val (p, st1) = R.intRange (0, total - 1) st
                 fun pick (_, []) = raise Domain
                   | pick (acc, (w, g) :: rest) =
                       if p < acc + w then g else pick (acc + w, rest)
               in (pick (0, pairs)) size st1 end)
        end

  (* The same draw as `frequency`; shrinks to earlier alternatives of
     positive weight. *)
  fun weighted [] = raise Domain
    | weighted pairs =
        let
          val total = List.foldl (fn ((w, _), acc) => acc + w) 0 pairs
          val v = Vector.fromList pairs
          val k = Vector.length v
          val positive =
            List.filter (fn j => #1 (Vector.sub (v, j)) > 0) (List.tabulate (k, fn j => j))
        in
          if total <= 0 orelse List.exists (fn (w, _) => w < 0) pairs
          then raise Domain
          else
            (fn size => fn st =>
               let
                 val (p, st1) = R.intRange (0, total - 1) st
                 fun pick (i, acc) =
                   let val (w, _) = Vector.sub (v, i)
                   in if p < acc + w then i else pick (i + 1, acc + w) end
                 val i = pick (0, 0)
                 (* shrink the rank among the alternatives of positive
                    weight, so that one of weight 0 is neither offered nor in
                    the way of an earlier one *)
                 val rank =
                   List.length (List.filter (fn j => j < i) positive)
                 val idx =
                   roseMap (fn r => List.nth (positive, r))
                     (intTreeIn (0, List.length positive - 1, 0) rank)
               in roseBind idx (fn j => (#2 (Vector.sub (v, j))) size st1) end)
        end

  datatype ('a, 'b) either = Left of 'a | Right of 'b

  fun either (ga, gb) = choice [map Left ga, map Right gb]

  (* Leaves only at size <= 1; otherwise any alternative, the nodes at half
     the size. Leaves come first, so the choice shrinks toward them. *)
  fun recursive [] _ = raise Domain
    | recursive leaves nodes =
        let
          val small = choice leaves
          val any = choice (leaves @ List.map (scale (fn n => n div 2)) nodes)
        in (fn size => fn st => if size <= 1 then small size st else any size st) end

  fun elements [] = raise Domain
    | elements xs =
        let val xv = Vector.fromList xs
            val k = Vector.length xv in
          (fn _ => fn st =>
             let
               val (i, _) = R.intRange (0, k - 1) st
               fun tree idx =
                 Rose (Vector.sub (xv, idx), fn () =>
                   List.map tree
                     (List.filter (fn j => j >= 0 andalso j < idx)
                        (shrinkTowards 0 idx)))
             in tree i end)
        end

  fun option g =
    (fn size => fn st =>
       let val (isSome, st1) = R.bool st in
         if not isSome then Rose (NONE, fn () => [])
         else
           let
             fun wrap (Rose (x, cs)) =
               Rose (SOME x, fn () =>
                 Rose (NONE, fn () => []) :: List.map wrap (cs ()))
           in wrap (g size st1) end
       end)

  (* ---- Unicode -------------------------------------------------------- *)

  (* One of the four UTF-8 length classes, then a scalar value uniform in it.
     The surrogates D800-DFFF are never produced. The shrink tree is that of
     the value's rank among the scalar values (the surrogate gap closed up),
     toward the rank of #"a": a value shrinks numerically, across classes. *)
  val codePoint : int gen =
    let
      val drawn =
        bind (choose (0, 3))
          (fn 0 => choose (0, 127)
            | 1 => choose (128, 2047)
            | 2 => map (fn n => if n >= 55296 then n + 2048 else n)
                     (choose (2048, 65535 - 2048))
            | _ => choose (65536, 1114111))
    in
      (fn size => fn st =>
         let val v = root (drawn size st)
         in roseMap (fn r => if r >= 55296 then r + 2048 else r)
              (intTreeIn (0, 1114111 - 2048, 97) (if v >= 57344 then v - 2048 else v))
         end)
    end

  fun utf8Encode cp =
    let
      fun b n = String.str (Char.chr n)
      fun cont n = b (128 + n mod 64)
    in
      if cp < 128 then b cp
      else if cp < 2048 then b (192 + cp div 64) ^ cont cp
      else if cp < 65536 then
        b (224 + cp div 4096) ^ cont (cp div 64) ^ cont cp
      else
        b (240 + cp div 262144) ^ cont (cp div 4096) ^ cont (cp div 64) ^ cont cp
    end

  val utf8String : string gen =
    map (fn cps => String.concat (List.map utf8Encode cps)) (listChunked codePoint)

  (* ---- Samples / running a generator --------------------------------- *)

  val defaultMaxSize = 100
  val defaultNumTests = 100
  val defaultSeed : seed = 0wx853C49E6748FEA9B

  fun generate g size sd =
    let val st = R.seed sd
        val t = g size st
        val (w, _) = R.next st
    in (t, w) end

  (* Every sample gets its own state, seeded from the next output word. *)
  fun sampleN count sd g =
    let
      fun loop (0, _, acc) = List.rev acc
        | loop (k, st, acc) =
            let val (w, st') = R.next st
                val t = g defaultMaxSize (R.seed w)
            in loop (k - 1, st', root t :: acc) end
    in if count <= 0 then [] else loop (count, R.seed sd, []) end

  (* ---- Printers ------------------------------------------------------- *)

  structure Show =
  struct
    val int = Int.toString
    val bool = Bool.toString
    val unit = fn () => "()"
    fun char c = "#\"" ^ Char.toString c ^ "\""
    fun string s = "\"" ^ String.toString s ^ "\""
    fun word64 w = "0wx" ^ Word64.toString w

    (* Real.toString differs between compilers ("30" against "30.0"), and
       Real.fmt does not: the shortest fixed-point form that reads back as the
       same real, or 17 significant digits when 15 decimals are not enough. *)
    fun real r =
      if Real.isNan r then "nan"
      else if Real.== (r, Real.posInf) then "inf"
      else if Real.== (r, Real.negInf) then "~inf"
      else
        let
          val a = Real.abs r
          fun tryDigits n =
            if n > 15 then NONE
            else
              let val s = Real.fmt (StringCvt.FIX (SOME n)) a
              in case Real.fromString s of
                     SOME a' => if Real.== (a', a) then SOME s else tryDigits (n + 1)
                   | NONE => tryDigits (n + 1)
              end
          val body =
            case tryDigits 0 of
                SOME s => s
              | NONE => Real.fmt (StringCvt.SCI (SOME 16)) a
        in if Real.signBit r then "~" ^ body else body end

    fun commas f xs = String.concatWith ", " (List.map f xs)
    fun list f xs = "[" ^ commas f xs ^ "]"
    fun vector f v = "#[" ^ commas f (Vector.foldr (op ::) [] v) ^ "]"

    (* Parenthesise an argument that has a space in it, unless it is already
       bracketed or quoted. *)
    fun atom s =
      if s <> "" andalso Char.contains s #" "
         andalso not (Char.contains "([{\"#" (String.sub (s, 0)))
      then "(" ^ s ^ ")" else s

    fun option _ NONE = "NONE"
      | option f (SOME x) = "SOME " ^ atom (f x)
    fun pair (fa, fb) (a, b) = "(" ^ fa a ^ ", " ^ fb b ^ ")"
    fun triple (fa, fb, fc) (a, b, c) =
      "(" ^ fa a ^ ", " ^ fb b ^ ", " ^ fc c ^ ")"
    fun record fields =
      "{" ^ commas (fn (k, v) => k ^ " = " ^ v) fields ^ "}"
  end

  (* ---- Properties ---------------------------------------------------- *)

  (* covers: (label, required share in tenths of a percent, tagged?)
     tables: (table name, value) *)
  type prop =
    { ok : bool, discarded : bool, labels : string list, notes : string list
    , covers : (string * int * bool) list, tables : (string * string) list
    , exn : string option }

  fun mkProp (ok, discarded) : prop =
    { ok = ok, discarded = discarded, labels = [], notes = [], covers = []
    , tables = [], exn = NONE }

  val tt : prop = mkProp (true, false)
  val ff : prop = mkProp (false, false)
  val discard : prop = mkProp (true, true)
  fun bool' b = mkProp (b, false)

  fun addLabel lbl ({ ok, discarded, labels, notes, covers, tables, exn } : prop) : prop =
    { ok = ok, discarded = discarded, labels = lbl :: labels, notes = notes
    , covers = covers, tables = tables, exn = exn }

  fun classify cond lbl (p : prop) = if cond then addLabel lbl p else p
  fun label lbl (p : prop) = addLabel lbl p
  fun collect lbl (p : prop) = addLabel lbl p
  fun collectWith show x (p : prop) = addLabel (show x) p

  fun counterexample note ({ ok, discarded, labels, notes, covers, tables, exn } : prop) : prop =
    { ok = ok, discarded = discarded, labels = labels, notes = note :: notes
    , covers = covers, tables = tables, exn = exn }

  fun implies cond (p : prop) = if cond then p else discard
  fun impliesLazy cond (th : unit -> prop) = if cond then th () else discard

  fun eq show (a, b) =
    if a = b then tt
    else counterexample ("left:  " ^ show a) (counterexample ("right: " ^ show b) ff)

  (* Half a tenth rounds up. Real.round is not used: on a half it rounds to
     even under MLton and away from zero under Poly/ML. *)
  fun toTenths (pct : real) =
    if Real.isNan pct orelse pct <= 0.0 then 0
    else if pct >= 100.0 then 1000
    else Real.floor (pct * 10.0 + 0.5)

  fun cover pct cond lbl ({ ok, discarded, labels, notes, covers, tables, exn } : prop) : prop =
    { ok = ok, discarded = discarded, labels = labels, notes = notes
    , covers = (lbl, toTenths pct, cond) :: covers, tables = tables, exn = exn }

  fun tabulate name values ({ ok, discarded, labels, notes, covers, tables, exn } : prop) : prop =
    { ok = ok, discarded = discarded, labels = labels, notes = notes
    , covers = covers
    , tables = List.map (fn v => (name, v)) values @ tables, exn = exn }

  (* Only the constructor name, plus the message of the two exceptions that
     carry one for a reader: exnMessage text differs between compilers. *)
  fun describeExn (Fail m) = "Fail: " ^ m
    | describeExn (Test.TestFailure m) = "TestFailure: " ^ m
    | describeExn e = General.exnName e

  fun raised e : prop =
    { ok = false, discarded = false, labels = [], notes = [], covers = []
    , tables = [], exn = SOME (describeExn e) }

  datatype status = SPass | SFail | SDiscard

  type caseResult =
    { status : status, counterexample : string, shrinks : int
    , labels : string list, notes : string list
    , covers : (string * int * bool) list, tables : (string * string) list
    , exn : string option }

  (* run: shrink-step limit -> size -> state -> the outcome of one case *)
  type property =
    { run : int option -> int -> R.state -> caseResult
    , tests : int option, maxSize : int option, expectFail : bool }

  fun mkProperty run : property =
    { run = run, tests = NONE, maxSize = NONE, expectFail = false }

  fun casePass (p : prop) : caseResult =
    { status = SPass, counterexample = "", shrinks = 0, labels = #labels p
    , notes = [], covers = #covers p, tables = #tables p, exn = NONE }

  val caseDiscard : caseResult =
    { status = SDiscard, counterexample = "", shrinks = 0, labels = []
    , notes = [], covers = [], tables = [], exn = NONE }

  fun isBad (p : prop) = not (#ok p) andalso not (#discarded p)

  (* Greedy DFS minimisation: descend into the first child that still fails,
     for at most `limit` steps if one is given. A discarded candidate is not
     a failure. Returns the value reached, its outcome, and the step count. *)
  fun minimise (limit : int option) (eval : 'a -> prop) (tree : 'a rose, p0 : prop) =
    let
      fun firstBad [] = NONE
        | firstBad (c :: cs) =
            let val p = eval (root c)
            in if isBad p then SOME (c, p) else firstBad cs end
      fun go (r, p, steps) =
        if limit = SOME steps then (root r, p, steps)
        else
          case firstBad (children r) of
              NONE => (root r, p, steps)
            | SOME (c, pc) => go (c, pc, steps + 1)
    in go (tree, p0, 0) end

  fun forAllP (g : 'a gen) (showf : 'a -> string) (body : 'a -> prop) : property =
    mkProperty (fn limit => fn size => fn st =>
       let
         val tree = g size st
         fun eval v = (body v) handle e => raised e
         val p0 = eval (root tree)
       in
         if #discarded p0 then caseDiscard
         else if #ok p0 then casePass p0
         else
           let val (v, p, steps) = minimise limit eval (tree, p0)
           in
             { status = SFail, counterexample = showf v, shrinks = steps
             , labels = [], notes = #notes p, covers = [], tables = []
             , exn = #exn p }
           end
       end)

  fun forAll g showf pred = forAllP g showf (fn x => bool' (pred x))

  (* The user shrinker's tree stops at depth maxUnfoldDepth, which is what
     bounds the minimisation. *)
  fun forAllShrinkP g shr showf body = forAllP (shrinkWith shr g) showf body

  fun forAllShrink g shr showf pred =
    forAllShrinkP g shr showf (fn x => bool' (pred x))

  fun forAll2P (ga, sa) (gb, sb) body =
    forAllP (tuple2 (ga, gb)) (Show.pair (sa, sb)) body
  fun forAll2 a b pred = forAll2P a b (fn x => bool' (pred x))

  fun forAll3P (ga, sa) (gb, sb) (gc, sc) body =
    forAllP (tuple3 (ga, gb, gc)) (Show.triple (sa, sb, sc)) body
  fun forAll3 a b c pred = forAll3P a b c (fn x => bool' (pred x))

  fun withTests n ({ run, maxSize, expectFail, ... } : property) : property =
    if n < 0 then raise Domain
    else { run = run, tests = SOME n, maxSize = maxSize, expectFail = expectFail }

  fun once p = withTests 1 p

  fun withMaxSize m ({ run, tests, expectFail, ... } : property) : property =
    if m < 0 then raise Domain
    else { run = run, tests = tests, maxSize = SOME m, expectFail = expectFail }

  fun expectFailure ({ run, tests, maxSize, ... } : property) : property =
    { run = run, tests = tests, maxSize = maxSize, expectFail = true }

  (* Each part runs on a state of its own, seeded from the case's stream. *)
  fun parts (ps : property list, st) =
    ListPair.zip (ps, #1 (R.words (List.length ps) st))

  fun conjoin (ps : property list) : property =
    mkProperty (fn limit => fn size => fn st =>
      let
        fun loop ([], anyDiscard, labels, covers, tables) =
              if anyDiscard then caseDiscard
              else
                { status = SPass, counterexample = "", shrinks = 0
                , labels = labels, notes = [], covers = covers, tables = tables
                , exn = NONE }
          | loop ((p : property, w) :: rest, anyDiscard, labels, covers, tables) =
              let val r = #run p limit size (R.seed w) in
                case #status r of
                    SFail => r
                  | SDiscard => loop (rest, true, labels, covers, tables)
                  | SPass =>
                      loop (rest, anyDiscard, labels @ #labels r,
                            covers @ #covers r, tables @ #tables r)
              end
      in loop (parts (ps, st), false, [], [], []) end)

  fun disjoin (ps : property list) : property =
    mkProperty (fn limit => fn size => fn st =>
      let
        fun loop ([], anyDiscard, fails : caseResult list) =
              if anyDiscard then caseDiscard
              else
                let val fs = List.rev fails in
                  { status = SFail
                  , counterexample =
                      if List.null fs then "<no alternatives>"
                      else String.concatWith "; " (List.map #counterexample fs)
                  , shrinks = List.foldl (fn (f, n) => n + #shrinks f) 0 fs
                  , labels = [], notes = List.concat (List.map #notes fs)
                  , covers = [], tables = []
                  , exn = (case List.mapPartial #exn fs of [] => NONE | e :: _ => SOME e) }
                end
          | loop ((p : property, w) :: rest, anyDiscard, fails) =
              let val r = #run p limit size (R.seed w) in
                case #status r of
                    SPass => r
                  | SDiscard => loop (rest, true, fails)
                  | SFail => loop (rest, anyDiscard, r :: fails)
              end
      in loop (parts (ps, st), false, []) end)

  (* ---- Results ------------------------------------------------------- *)

  datatype result =
      Passed of { tests : int, labels : (string * int) list }
    | Failed of { counterexample : string
                , seed    : seed
                , shrinks : int
                , tests   : int }

  type stats =
    { seed : seed, tests : int, discarded : int
    , labels : (string * int) list
    , coverage : { label : string, required : int, count : int } list
    , tables : (string * (string * int) list) list }

  type failure =
    { counterexample : string, notes : string list, exn : string option
    , seed : seed, caseSeed : seed, size : int
    , shrinks : int, tests : int, discarded : int }

  datatype outcome =
      Success of stats
    | Failure of failure
    | GaveUp of stats
    | InsufficientCoverage of stats
    | NoExpectedFailure of stats
    | FailedAsExpected of failure

  type config =
    { seed : seed, numTests : int, maxSize : int, maxShrinks : int
    , maxDiscard : int }

  val defaultMaxShrinks = 10000
  val defaultMaxDiscard = 1000

  val defaultConfig : config =
    { seed = defaultSeed, numTests = defaultNumTests, maxSize = defaultMaxSize
    , maxShrinks = defaultMaxShrinks, maxDiscard = defaultMaxDiscard }

  (* Stable merge sort; `le (a, b)` when a may come before b. *)
  fun sortBy le xs =
    let
      fun merge ([], ys) = ys
        | merge (xs, []) = xs
        | merge (x :: xs, y :: ys) =
            if le (x, y) then x :: merge (xs, y :: ys) else y :: merge (x :: xs, ys)
      fun halve ([], a, b) = (a, b)
        | halve (x :: rest, a, b) = halve (rest, x :: b, a)
      fun sort [] = []
        | sort [x] = [x]
        | sort ys = let val (a, b) = halve (List.rev ys, [], [])
                    in merge (sort a, sort b) end
    in sort xs end

  (* Tally label occurrences, sorted by descending count then name (so the
     output is deterministic): sort the names, count the runs, sort again. *)
  fun tally labels =
    let
      fun runs ([], acc) = List.rev acc
        | runs (l :: rest, (k, c) :: acc) =
            if k = l then runs (rest, (k, c + 1) :: acc)
            else runs (rest, (l, 1) :: (k, c) :: acc)
        | runs (l :: rest, []) = runs (rest, [(l, 1)])
      val counts = runs (sortBy (fn (a, b) => String.compare (a, b) <> GREATER) labels, [])
    in
      sortBy (fn ((a, ca), (b, cb)) =>
                ca > cb orelse (ca = cb andalso String.compare (a, b) <> GREATER))
        counts
    end

  (* A case counts once per label, however often it was tagged with it. *)
  fun distinct labels =
    List.foldr
      (fn (l, acc) => if List.exists (fn m => m = l) acc then acc else l :: acc)
      [] labels

  (* One requirement per label (the highest share asked for), with the number
     of cases tagged; sorted by label. *)
  fun coverageOf (covers : (string * int * bool) list) =
    let
      val sorted = sortBy (fn ((a, _, _), (b, _, _)) => String.compare (a, b) <> GREATER) covers
      fun runs ([], acc) = List.rev acc
        | runs ((l, req, hit) :: rest, { label, required, count } :: acc) =
            if label = l then
              runs (rest, { label = label, required = Int.max (required, req)
                          , count = if hit then count + 1 else count } :: acc)
            else
              runs (rest, { label = l, required = req, count = if hit then 1 else 0 }
                          :: { label = label, required = required, count = count } :: acc)
        | runs ((l, req, hit) :: rest, []) =
            runs (rest, [{ label = l, required = req, count = if hit then 1 else 0 }])
    in runs (sorted, []) end

  (* Within one case a label is one requirement, tagged if any use tagged it. *)
  fun distinctCovers (covers : (string * int * bool) list) =
    List.map (fn { label, required, count } => (label, required, count > 0))
      (coverageOf covers)

  fun tablesOf (entries : (string * string) list) =
    let
      val names = List.map #1 (tally (List.map #1 entries))
      val names = sortBy (fn (a, b) => String.compare (a, b) <> GREATER) names
    in
      List.map (fn n =>
        (n, tally (List.mapPartial (fn (m, v) => if m = n then SOME v else NONE) entries)))
        names
    end

  fun missed tests ({ required, count, ... } : { label : string, required : int, count : int }) =
    Int.toLarge count * 1000 < Int.toLarge required * Int.toLarge tests

  type runArgs =
    { seed : seed, numTests : int, maxSize : int, limit : int option
    , maxDiscard : int }

  fun generatorFailed msg : caseResult =
    { status = SFail, counterexample = "<generator failed: " ^ msg ^ ">"
    , shrinks = 0, labels = [], notes = [], covers = [], tables = [], exn = NONE }

  fun runProperty ({ seed, numTests, maxSize, limit, maxDiscard } : runArgs)
                  (property : property) : outcome =
    let
      val numTests = Option.getOpt (#tests property, numTests)
      val maxSize = Option.getOpt (#maxSize property, maxSize)
      (* in IntInf: (i - 1) * (maxSize - 1) need not fit a 32-bit int *)
      fun sizeFor i =
        if numTests <= 1 orelse maxSize <= 1 then maxSize
        else
          1 + Int.fromLarge
                ((Int.toLarge (i - 1) * Int.toLarge (maxSize - 1))
                 div Int.toLarge (numTests - 1))
      (* Every ten discards raise the size by one, up to maxSize, so that a
         precondition no small value meets can still be met. A run without
         discards has the sizes of sizeFor alone. *)
      fun sizeAt (i, disc) = Int.min (maxSize, sizeFor i + disc div 10)
      fun stats (tests, disc, labelAcc, coverAcc, tableAcc) : stats =
        { seed = seed, tests = tests, discarded = disc, labels = tally labelAcc
        , coverage = coverageOf coverAcc, tables = tablesOf tableAcc }
      (* i: the number of the case being tried, counting the passed ones *)
      fun loop (i, st, disc, labelAcc, coverAcc, tableAcc) =
        if i > numTests then
          let val s = stats (numTests, disc, labelAcc, coverAcc, tableAcc) in
            if #expectFail property then NoExpectedFailure s
            else if List.exists (missed numTests) (#coverage s)
            then InsufficientCoverage s
            else Success s
          end
        else
          let
            val (w, st') = R.next st
            val size = sizeAt (i, disc)
            val r = #run property limit size (R.seed w)
              handle GenFailure msg => generatorFailed msg
          in
            case #status r of
                SPass =>
                  loop (i + 1, st', disc, distinct (#labels r) @ labelAcc,
                        distinctCovers (#covers r) @ coverAcc,
                        #tables r @ tableAcc)
              | SDiscard =>
                  if disc >= maxDiscard then
                    GaveUp (stats (i - 1, disc + 1, labelAcc, coverAcc, tableAcc))
                  else loop (i, st', disc + 1, labelAcc, coverAcc, tableAcc)
              | SFail =>
                  let
                    val f : failure =
                      { counterexample = #counterexample r, notes = #notes r
                      , exn = #exn r, seed = seed, caseSeed = w, size = size
                      , shrinks = #shrinks r, tests = i, discarded = disc }
                  in
                    if #expectFail property then FailedAsExpected f else Failure f
                  end
          end
    in loop (1, R.seed seed, 0, [], [], []) end

  fun checkWith ({ seed, numTests, maxSize, maxShrinks, maxDiscard } : config) property =
    if numTests < 0 orelse maxSize < 0 orelse maxShrinks < 0 orelse maxDiscard < 0
    then raise Domain
    else
      runProperty { seed = seed, numTests = numTests, maxSize = maxSize
                  , limit = SOME maxShrinks, maxDiscard = maxDiscard } property

  fun recheck { caseSeed, size } (property : property) : outcome =
    if size < 0 then raise Domain else
    let
      val r = #run property (SOME defaultMaxShrinks) size (R.seed caseSeed)
        handle GenFailure msg => generatorFailed msg
      fun stats (tests, disc) : stats =
        { seed = caseSeed, tests = tests, discarded = disc
        , labels = tally (distinct (#labels r))
        , coverage = coverageOf (distinctCovers (#covers r))
        , tables = tablesOf (#tables r) }
    in
      case #status r of
          SPass => Success (stats (1, 0))
        | SDiscard => GaveUp (stats (0, 1))
        | SFail =>
            Failure { counterexample = #counterexample r, notes = #notes r
                    , exn = #exn r, seed = caseSeed, caseSeed = caseSeed
                    , size = size, shrinks = #shrinks r, tests = 1, discarded = 0 }
    end

  fun isSuccess (Success _) = true
    | isSuccess (FailedAsExpected _) = true
    | isSuccess _ = false

  (* ---- Rendering ----------------------------------------------------- *)

  fun plural (n, word) = Int.toString n ^ " " ^ word ^ (if n = 1 then "" else "s")

  (* count out of total as a percentage with one decimal, rounded half up *)
  fun pct1 (count, total) =
    let
      val t =
        if total <= 0 then 0
        else Int.fromLarge
               ((Int.toLarge count * 2000 + Int.toLarge total)
                div (2 * Int.toLarge total))
    in Int.toString (t div 10) ^ "." ^ Int.toString (t mod 10) ^ "%" end

  fun tenths t = Int.toString (t div 10) ^ "." ^ Int.toString (t mod 10) ^ "%"

  fun labelLines (tests, labels) =
    let fun pct c = Int.toString ((c * 100) div (Int.max (1, tests))) ^ "%"
    in String.concat (List.map (fn (l, c) => "  " ^ pct c ^ " " ^ l ^ "\n") labels) end

  fun coverageLines ({ tests, coverage, ... } : stats) =
    String.concat
      (List.map (fn { label, required, count } =>
         "  " ^ pct1 (count, tests) ^ " " ^ label ^ " (required "
         ^ tenths required ^ ")\n") coverage)

  fun tableLines ({ tables, ... } : stats) =
    String.concat
      (List.map (fn (name, rows) =>
         let val total = List.foldl (fn ((_, c), n) => n + c) 0 rows in
           "  " ^ name ^ " (" ^ plural (total, "value") ^ "):\n"
           ^ String.concat
               (List.map (fn (v, c) => "    " ^ pct1 (c, total) ^ " " ^ v ^ "\n") rows)
         end) tables)

  fun shortfalls ({ tests, coverage, ... } : stats) =
    List.map (fn { label, required, count } =>
                pct1 (count, tests) ^ " " ^ label ^ ", required " ^ tenths required)
      (List.filter (missed tests) coverage)

  fun toResult (Success { tests, labels, ... }) = Passed { tests = tests, labels = labels }
    | toResult (FailedAsExpected { tests, ... }) = Passed { tests = tests, labels = [] }
    | toResult (Failure { counterexample, notes, seed, shrinks, tests, ... }) =
        Failed { counterexample =
                   counterexample ^ String.concat (List.map (fn n => "\n  " ^ n) notes)
               , seed = seed, shrinks = shrinks, tests = tests }
    | toResult (GaveUp { seed, tests, discarded, ... }) =
        Failed { counterexample =
                   "<gave up: " ^ plural (tests, "test") ^ " passed, "
                   ^ Int.toString discarded ^ " discarded>"
               , seed = seed, shrinks = 0, tests = tests }
    | toResult (InsufficientCoverage (s as { seed, tests, ... })) =
        Failed { counterexample =
                   "<insufficient coverage: "
                   ^ String.concatWith "; " (shortfalls s) ^ ">"
               , seed = seed, shrinks = 0, tests = tests }
    | toResult (NoExpectedFailure { seed, tests, ... }) =
        Failed { counterexample =
                   "<expected a failure, but " ^ plural (tests, "test") ^ " passed>"
               , seed = seed, shrinks = 0, tests = tests }

  fun check { seed, numTests } (property : property) : result =
    if numTests < 0 then raise Domain
    else
      let
        val n = Int.max (100, Option.getOpt (#tests property, numTests))
        val maxDiscard = if n > 100000000 then n else 10 * n
      in
        toResult
          (runProperty { seed = seed, numTests = numTests, maxSize = defaultMaxSize
                       , limit = NONE, maxDiscard = maxDiscard } property)
      end

  fun quickCheck p = check { seed = defaultSeed, numTests = defaultNumTests } p

  fun report (Passed { tests, labels }) =
        "+++ OK, passed " ^ Int.toString tests ^ " tests.\n" ^ labelLines (tests, labels)
    | report (Failed { counterexample, seed, shrinks, tests }) =
        "*** Failed! Falsifiable (after " ^ Int.toString tests ^ " tests"
        ^ (if shrinks > 0 then " and " ^ Int.toString shrinks ^ " shrinks" else "")
        ^ "):\n  counterexample: " ^ counterexample
        ^ "\n  seed: " ^ Word64.toString seed ^ "\n"

  fun replayText ({ caseSeed, size, ... } : failure) =
    "recheck {caseSeed = 0wx" ^ Word64.toString caseSeed ^ ", size = "
    ^ Int.toString size ^ "}"

  fun discardedText d = if d > 0 then "; " ^ Int.toString d ^ " discarded" else ""

  fun reportOutcome (Success (s as { tests, discarded, labels, ... })) =
        "+++ OK, passed " ^ Int.toString tests ^ " tests" ^ discardedText discarded
        ^ ".\n" ^ labelLines (tests, labels) ^ coverageLines s ^ tableLines s
    | reportOutcome (FailedAsExpected { tests, ... }) =
        "+++ OK, failed as expected (after " ^ plural (tests, "test") ^ ").\n"
    | reportOutcome (Failure (f as { counterexample, notes, exn, seed, shrinks, tests, ... })) =
        "*** Failed! Falsifiable (after " ^ Int.toString tests ^ " tests"
        ^ (if shrinks > 0 then " and " ^ Int.toString shrinks ^ " shrinks" else "")
        ^ "):\n  counterexample: " ^ counterexample ^ "\n"
        ^ String.concat (List.map (fn n => "  " ^ n ^ "\n") notes)
        ^ (case exn of NONE => "" | SOME e => "  exception: " ^ e ^ "\n")
        ^ "  seed: " ^ Word64.toString seed ^ "\n"
        ^ "  replay: " ^ replayText f ^ "\n"
    | reportOutcome (GaveUp { tests, discarded, ... }) =
        "*** Gave up! Passed only " ^ plural (tests, "test") ^ "; "
        ^ Int.toString discarded ^ " discarded.\n"
    | reportOutcome (InsufficientCoverage (s as { tests, ... })) =
        "*** Insufficient coverage (after " ^ plural (tests, "test") ^ "):\n"
        ^ String.concat (List.map (fn l => "  only " ^ l ^ "\n") (shortfalls s))
    | reportOutcome (NoExpectedFailure { tests, ... }) =
        "*** Failed! Passed " ^ plural (tests, "test") ^ " (expected a failure).\n"

  (* ---- Bridge into sml-test ------------------------------------------ *)

  fun toTest name (property : property) =
    Test.test name (fn () =>
      case check { seed = defaultSeed, numTests = defaultNumTests } property of
          Passed _ => ()
        | Failed { counterexample, seed, shrinks, tests } =>
            raise Test.TestFailure
              ("property falsified after " ^ Int.toString tests ^ " tests: "
               ^ counterexample ^ " (" ^ Int.toString shrinks ^ " shrinks, seed "
               ^ Word64.toString seed ^ ")"))

  fun toTestWith config name (property : property) =
    Test.test name (fn () =>
      case checkWith config property of
          Success _ => ()
        | FailedAsExpected _ => ()
        | Failure (f as { counterexample, notes, exn, seed, shrinks, tests, ... }) =>
            raise Test.TestFailure
              ("property falsified after " ^ Int.toString tests ^ " tests: "
               ^ counterexample
               ^ String.concat (List.map (fn n => "; " ^ n) notes)
               ^ (case exn of NONE => "" | SOME e => "; exception: " ^ e)
               ^ " (" ^ Int.toString shrinks ^ " shrinks, seed "
               ^ Word64.toString seed ^ ", " ^ replayText f ^ ")")
        | other =>
            (case toResult other of
                 Failed { counterexample, ... } =>
                   raise Test.TestFailure ("property not passed: " ^ counterexample)
               | Passed _ => ()))
end
