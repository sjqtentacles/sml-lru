(* test.sml

   Implementation of the TEST framework. See test.sig for the contract.

   The framework is dependency-free; the property-testing RNG (Prop) is a
   self-contained SplitMix64, kept here so the library pulls in nothing beyond
   the Basis. All output is plain text and deterministic across compilers. *)

structure Test :> TEST =
struct
  exception TestFailure of string

  (* How a test is reported: run and counted normally, not run at all
     (Skip), or run but expected to fail (Todo). *)
  datatype status = Normal | Skip of string | Todo of string

  type test =
    { name : string, body : unit -> unit, status : status, only : bool }
  type suite = string * test list

  fun test name body : test =
    { name = name, body = body, status = Normal, only = false }
  fun suite name tests = (name, tests)

  fun skip reason ({ name, body, only, ... } : test) : test =
    { name = name, body = body, status = Skip reason, only = only }
  fun todo reason ({ name, body, only, ... } : test) : test =
    { name = name, body = body, status = Todo reason, only = only }
  fun only ({ name, body, status, ... } : test) : test =
    { name = name, body = body, status = status, only = true }

  fun fail msg = raise TestFailure msg

  (* Deterministic real formatting for diagnostic messages and the property
     generator's `show`. Real.toString differs between MLton and Poly/ML
     (e.g. "30" vs "30.0"), which would make failure messages and
     counterexample reports depend on the compiler. Searches Real.fmt
     FIX(0), FIX(1), ... for the first fixed-decimal rendering that
     reparses to the same real (Real.fmt is byte-identical across both
     compilers); falls back to scientific notation past 15 fixed digits. *)
  fun fmtRealDet r =
    if Real.isNan r then "nan"
    else if Real.== (r, Real.posInf) then "inf"
    else if Real.== (r, Real.negInf) then "~inf"
    else
      let
        val neg = r < 0.0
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
      in if neg then "~" ^ body else body end

  (* A string or character as SML source text would escape it, following the
     Basis rules for String.toString. Written out here so that the text is
     the same under every compiler. *)
  fun escapeChar c =
    case c of
        #"\\" => "\\\\"
      | #"\"" => "\\\""
      | #"\a" => "\\a"
      | #"\b" => "\\b"
      | #"\t" => "\\t"
      | #"\n" => "\\n"
      | #"\v" => "\\v"
      | #"\f" => "\\f"
      | #"\r" => "\\r"
      | _ =>
          let val n = Char.ord c in
            if n < 32 then "\\^" ^ String.str (Char.chr (n + 64))
            else if n < 127 then String.str c
            else "\\" ^ StringCvt.padLeft #"0" 3 (Int.toString n)
          end
  val escapeString = String.translate escapeChar
  fun quoteString s = "\"" ^ escapeString s ^ "\""

  val hexDigits = "0123456789ABCDEF"
  fun hexByte (b : Word8.word) =
    let val n = Word8.toInt b
    in String.implode [String.sub (hexDigits, n div 16),
                       String.sub (hexDigits, n mod 16)] end
  fun bytesHex (v : Word8Vector.vector) =
    if Word8Vector.length v = 0 then "<empty>"
    else String.concat (List.rev (Word8Vector.foldl
                                    (fn (b, acc) => hexByte b :: acc) [] v))

  (* A deterministic rendering of an exception. General.exnMessage is not
     used: its text differs between compilers. The `function` field of IO.Io
     differs too ("openIn" against "TextIO.openIn"), so only the name is
     shown. *)
  fun exnText e =
    case e of
        Fail s => "Fail: " ^ s
      | TestFailure s => "TestFailure: " ^ s
      | IO.Io { name, ... } => "Io: " ^ name
      | OS.SysErr (s, _) => "SysErr: " ^ s
      | _ => exnName e

  fun assert b = if b then () else fail "assertion failed"
  fun assertMsg msg b = if b then () else fail msg
  fun assertEq (expected, actual) =
    if expected = actual then () else fail "values differ"
  fun assertNeq (a, b) =
    if a <> b then () else fail "values unexpectedly equal"
  fun assertRaises thunk =
    let val raised = (ignore (thunk ()); false) handle _ => true
    in if raised then () else fail "expected an exception" end
  fun assertNear (expected, actual, epsilon) =
    if Real.isFinite (expected - actual)
       andalso Real.abs (expected - actual) <= epsilon
    then ()
    else fail (fmtRealDet expected ^ " not within " ^ fmtRealDet epsilon
               ^ " of " ^ fmtRealDet actual)

  fun differ show (expected, actual) =
    fail ("expected " ^ show expected ^ ", got " ^ show actual)

  fun assertEqBy eq show (expected, actual) =
    if eq (expected, actual) then () else differ show (expected, actual)
  fun assertEqWith show (expected, actual) =
    if expected = actual then () else differ show (expected, actual)
  val assertEqInt : int * int -> unit = assertEqWith Int.toString
  val assertEqBool : bool * bool -> unit = assertEqWith Bool.toString

  fun assertEqString (expected : string, actual : string) =
    if expected = actual then ()
    else
      let
        val n = Int.min (String.size expected, String.size actual)
        fun firstDiff i =
          if i < n andalso String.sub (expected, i) = String.sub (actual, i)
          then firstDiff (i + 1) else i
      in
        fail ("expected " ^ quoteString expected ^ ", got "
              ^ quoteString actual ^ " (first difference at index "
              ^ Int.toString (firstDiff 0) ^ ")")
      end

  fun assertEqList show (expected, actual) =
    let
      fun differAt (i, e, a) =
        fail ("lists differ at index " ^ Int.toString i ^ ": expected " ^ e
              ^ ", got " ^ a ^ " (lengths "
              ^ Int.toString (List.length expected) ^ " and "
              ^ Int.toString (List.length actual) ^ ")")
      fun go (_, [], []) = ()
        | go (i, e :: es, a :: acts) =
            if e = a then go (i + 1, es, acts)
            else differAt (i, show e, show a)
        | go (i, e :: _, []) = differAt (i, show e, "end of list")
        | go (i, [], a :: _) = differAt (i, "end of list", show a)
    in go (0, expected, actual) end

  fun assertBytes (expected, actual) =
    let
      val ne = Word8Vector.length expected
      val na = Word8Vector.length actual
      fun at (v, i) =
        if i < Word8Vector.length v then hexByte (Word8Vector.sub (v, i))
        else "end of input"
      fun firstDiff i =
        if i < ne andalso i < na
           andalso Word8Vector.sub (expected, i) = Word8Vector.sub (actual, i)
        then firstDiff (i + 1) else i
      val i = firstDiff 0
    in
      if i = ne andalso i = na then ()
      else fail ("bytes differ at offset " ^ Int.toString i ^ ": expected "
                 ^ at (expected, i) ^ ", got " ^ at (actual, i)
                 ^ " (lengths " ^ Int.toString ne ^ " and " ^ Int.toString na
                 ^ "); expected " ^ bytesHex expected ^ ", got "
                 ^ bytesHex actual)
    end

  datatype 'a attempt = Returned of 'a | Raised of exn

  fun assertRaisesWith accepts thunk =
    case (Returned (thunk ()) handle e => Raised e) of
        Returned _ => fail "expected an exception"
      | Raised e =>
          if accepts e then ()
          else fail ("unexpected exception: " ^ exnText e)

  fun assertSome (SOME x) = x
    | assertSome NONE = fail "expected SOME, got NONE"
  fun assertNone _ NONE = ()
    | assertNone show (SOME x) = fail ("expected NONE, got SOME " ^ show x)

  fun assertNearRel (expected, actual, tolerance) =
    let
      val gap = Real.abs (expected - actual)
      val scale = Real.max (Real.abs expected, Real.abs actual)
    in
      if Real.isFinite gap andalso Real.isFinite scale
         andalso gap <= tolerance * scale
      then ()
      else fail (fmtRealDet expected ^ " not within relative "
                 ^ fmtRealDet tolerance ^ " of " ^ fmtRealDet actual)
    end

  (* ---- Property-based testing ---------------------------------------
     A self-contained SplitMix64 drives generation. A generator bundles a
     sampler, a shrinker (candidate smaller values to try on failure), and a
     printer, so `forAll` can both find and minimise a counterexample and
     display it -- all without any external RNG dependency. *)

  structure Prop =
  struct
    structure W = Word64

    type seed = W.word

    (* SplitMix64 step: an output word and the successor seed. *)
    fun nextWord (z0 : seed) : W.word * seed =
      let
        val z1 = W.+ (z0, 0wx9E3779B97F4A7C15)
        val z2 = W.* (W.xorb (z1, W.>> (z1, 0w30)), 0wxBF58476D1CE4E5B9)
        val z3 = W.* (W.xorb (z2, W.>> (z2, 0w27)), 0wx94D049BB133111EB)
        val z4 = W.xorb (z3, W.>> (z3, 0w31))
      in
        (z4, z1)
      end

    (* Split a seed into two independent seeds (for combinators). *)
    fun split (s : seed) : seed * seed =
      let val (a, s1) = nextWord s
          val (b, _)  = nextWord s1
      in (a, W.xorb (b, 0wx9E3779B97F4A7C15)) end

    (* A generator: sample from a seed, propose shrinks, and show. *)
    type 'a gen =
      { sample : seed -> 'a
      , shrink : 'a -> 'a list
      , show   : 'a -> string }

    structure Gen =
    struct
      type 'a t = 'a gen

      fun pure x = { sample = fn _ => x, shrink = fn _ => [], show = fn _ => "<?>" }

      (* map loses shrinking (no inverse) and uses a placeholder printer. *)
      fun map f (g : 'a gen) : 'b gen =
        { sample = fn s => f (#sample g s)
        , shrink = fn _ => []
        , show   = fn _ => "<mapped>" }

      fun bind (g : 'a gen) (k : 'a -> 'b gen) : 'b gen =
        { sample = fn s =>
            let val (s1, s2) = split s
                val a = #sample g s1
            in #sample (k a) s2 end
        , shrink = fn _ => []
        , show   = fn _ => "<bound>" }

      (* Access to the three parts of a generator. *)
      fun sample (g : 'a gen) (s : seed) : 'a = #sample g s
      fun shrink (g : 'a gen) (x : 'a) : 'a list = #shrink g x
      fun show (g : 'a gen) (x : 'a) : string = #show g x

      (* Replace the printer or the shrinker; sampling is untouched. *)
      fun withShow (f : 'a -> string) (g : 'a gen) : 'a gen =
        { sample = #sample g, shrink = #shrink g, show = f }
      fun withShrink (f : 'a -> 'a list) (g : 'a gen) : 'a gen =
        { sample = #sample g, shrink = f, show = #show g }

      (* map with an inverse: the result is shrunk and shown through its
         pre-image, so nothing is lost. *)
      fun imap (f : 'a -> 'b, inv : 'b -> 'a) (g : 'a gen) : 'b gen =
        { sample = fn s => f (#sample g s)
        , shrink = fn b => List.map f (#shrink g (inv b))
        , show   = fn b => #show g (inv b) }

      (* uniform word in [0, n) for n > 0, via rejection sampling. *)
      fun wordBelow (n : W.word) (s : seed) : W.word * seed =
        if n = 0w0 then (0w0, s)
        else
          let
            val limit = W.- (0w0, W.mod (W.- (0w0, n), n))
            fun loop s =
              let val (w, s') = nextWord s
              in if W.> (w, W.- (limit, 0w1)) then loop s'
                 else (W.mod (w, n), s') end
          in loop s end

      (* A word as a non-negative integer and back (for integers below
         2^64), in 32-bit halves: conversions of words with the top bit set
         are where compilers have disagreed. *)
      val two32 : IntInf.int = 4294967296
      fun bigOfWord (w : W.word) : IntInf.int =
        let fun half h = IntInf.fromLarge (W.toLargeInt h)
        in half (W.>> (w, 0w32)) * two32 + half (W.andb (w, 0wxFFFFFFFF)) end
      fun wordOfBig (n : IntInf.int) : W.word =
        let fun half h = W.fromLargeInt (IntInf.toLarge h)
        in W.orb (W.<< (half (n div two32), 0w32), half (n mod two32)) end

      (* Shrink an int toward 0: halve the gap, plus 0 itself. Ordered so the
         binary search lands on the boundary value. Halving uses `quot`, which
         truncates toward zero: `~1 div 2 = ~1` would never reach 0. *)
      fun shrinkInt n =
        if n = 0 then []
        else
          let
            fun halves cur acc =
              if cur = 0 then List.rev acc
              else halves (Int.quot (cur, 2)) ((n - cur) :: acc)
            val cands = 0 :: halves n []
            (* dedupe while preserving order, drop n itself *)
            fun dedup [] _ = []
              | dedup (x :: xs) seen =
                  if x = n orelse List.exists (fn y => y = x) seen
                  then dedup xs seen
                  else x :: dedup xs (x :: seen)
          in dedup cands [] end

      fun intRange (lo, hi) : int gen =
        if lo > hi then raise Domain
        else
          let
            (* The width is computed in LargeInt: `hi - lo` overflows a 32-bit
               int for wide ranges. Only the non-negative width is converted
               to a word (Word64.fromInt drops the sign bit of a negative int
               on Poly/ML 5.7.1). *)
            val width = Int.toLarge hi - Int.toLarge lo + 1
            val two64 = 18446744073709551616 : LargeInt.int
            val () = if width > two64 then raise Domain else ()
            fun draw s =
              if width = two64 then nextWord s
              else wordBelow (W.fromLargeInt width) s
          in
          { sample = fn s =>
              let val (w, _) = draw s
              in Int.fromLarge (Int.toLarge lo + W.toLargeInt w) end
          , shrink = fn n =>
              List.filter (fn m => m >= lo andalso m <= hi andalso m <> n)
                (shrinkInt n)
          , show = Int.toString }
          end

      val int : int gen = intRange (~1000, 1000)

      val bool : bool gen =
        { sample = fn s => let val (w, _) = nextWord s in W.andb (w, 0w1) = 0w1 end
        , shrink = fn true => [false] | false => []
        , show = Bool.toString }

      val real : real gen =
        { sample = fn s =>
            let val (w, _) = nextWord s
                val top53 = W.>> (w, 0w11)
            in Real.fromLargeInt (W.toLargeInt top53) / 9007199254740992.0 end
        , shrink = fn _ => []
        , show = fmtRealDet }

      (* printable ASCII 32..126 *)
      val char : char gen =
        { sample = fn s =>
            let val (w, _) = wordBelow 0w95 s
            in Char.chr (32 + W.toInt w) end
        , shrink = fn c =>
            if c = #"a" then []
            else if Char.ord c > Char.ord #"a" then [#"a"]
            else [],
          show = fn c => "#\"" ^ Char.toString c ^ "\"" }

      fun showList (showElem : 'a -> string) (xs : 'a list) =
        "[" ^ String.concatWith "," (List.map showElem xs) ^ "]"

      (* Shrink a list: first try removing elements (toward []), then shrink
         each element in place. Removal-first yields a minimal length. *)
      fun shrinkList (shrinkElem : 'a -> 'a list) (xs : 'a list) : 'a list list =
        let
          (* xs without its element 0, 1, 2, ..., in that order *)
          fun removals [] = []
            | removals (x :: rest) =
                rest :: List.map (fn ys => x :: ys) (removals rest)
          (* element 0 replaced by each of its candidates, then element 1, ... *)
          fun elemShrinks [] = []
            | elemShrinks (x :: rest) =
                let val here = List.map (fn x' => x' :: rest) (shrinkElem x)
                in here @ List.map (fn ys => x :: ys) (elemShrinks rest) end
        in
          removals xs @ elemShrinks xs
        end

      (* For a long list, removing one element per shrink step is too slow:
         first offer the list without a run of n/2 elements, then n/4, ...,
         down to runs of 2, at every offset that is a multiple of the run
         length. Lists of up to 8 elements (all that `list` and `string` can
         draw) get no such candidates. *)
      fun chunkRemovals (xs : 'a list) : 'a list list =
        let
          val n = List.length xs
          fun atOffsets (size, offset) =
            if offset >= n then []
            else (List.take (xs, offset)
                  @ List.drop (xs, Int.min (n, offset + size)))
                 :: atOffsets (size, offset + size)
          fun sizes size =
            if size < 2 then [] else atOffsets (size, 0) @ sizes (size div 2)
        in
          if n <= 8 then [] else sizes (n div 2)
        end

      (* A length in [lo, hi], then that many elements, each from its own
         split of the seed. `list` and `string` are the (0, 5) and (0, 7)
         instances and must keep drawing exactly the values they always did. *)
      fun sampleItems (lo, hi) (elem : seed -> 'a) (s : seed) : 'a list =
        let
          (* in words: hi - lo + 1 overflows a 32-bit int for (0, maxInt) *)
          val (lenW, s1) =
            wordBelow (W.+ (W.- (W.fromInt hi, W.fromInt lo), 0w1)) s
          val len = lo + W.toInt lenW
          fun build (0, _, acc) = List.rev acc
            | build (k, s, acc) =
                let val (s', s'') = split s
                    val x = elem s'
                in build (k - 1, s'', x :: acc) end
        in build (len, s1, []) end

      (* Candidates shorter than `lo` are dropped; only removals shorten. *)
      fun shrinkItems lo (shrinkElem : 'a -> 'a list) (xs : 'a list) =
        let val candidates = chunkRemovals xs @ shrinkList shrinkElem xs
        in
          if lo = 0 then candidates
          else List.filter (fn ys => List.length ys >= lo) candidates
        end

      fun checkLengths (lo, hi) =
        if lo < 0 orelse lo > hi then raise Domain else ()

      fun listOfRange (lo, hi) (g : 'a gen) : 'a list gen =
        ( checkLengths (lo, hi)
        ; { sample = sampleItems (lo, hi) (#sample g)
          , shrink = shrinkItems lo (#shrink g)
          , show = showList (#show g) } )

      (* short list: length in [0, 5] *)
      fun list (g : 'a gen) : 'a list gen = listOfRange (0, 5) g

      fun listOfLength n (g : 'a gen) : 'a list gen = listOfRange (n, n) g
      fun nonEmptyList (g : 'a gen) : 'a list gen = listOfRange (1, 5) g

      fun stringOfChars (lo, hi) (cg : char gen) : string gen =
        ( checkLengths (lo, hi)
        ; { sample = fn s =>
              String.implode (sampleItems (lo, hi) (#sample cg) s)
          , shrink = fn str =>
              List.map String.implode
                (shrinkItems lo (#shrink cg) (String.explode str))
          , show = fn str => "\"" ^ String.toString str ^ "\"" } )

      fun stringOfRange (lo, hi) : string gen = stringOfChars (lo, hi) char
      fun stringOf (cg : char gen) : string gen = stringOfChars (0, 7) cg

      (* short printable string: length in [0, 7] *)
      val string : string gen = stringOfRange (0, 7)

      fun tuple2 (ga : 'a gen, gb : 'b gen) : ('a * 'b) gen =
        { sample = fn s =>
            let val (s1, s2) = split s
            in (#sample ga s1, #sample gb s2) end
        , shrink = fn (a, b) =>
            List.map (fn a' => (a', b)) (#shrink ga a)
            @ List.map (fn b' => (a, b')) (#shrink gb b)
        , show = fn (a, b) => "(" ^ #show ga a ^ "," ^ #show gb b ^ ")" }

      fun oneof (gs : 'a gen list) : 'a gen =
        case gs of
            [] => raise Domain
          | _ =>
            let val k = List.length gs in
              { sample = fn s =>
                  let val (w, s1) = wordBelow (W.fromInt k) s
                      val g = List.nth (gs, W.toInt w)
                  in #sample g s1 end
              , shrink = fn _ => []
              , show = fn _ => "<oneof>" }
            end

      fun choose (xs : 'a list) : 'a gen =
        case xs of
            [] => raise Domain
          | _ =>
            let val k = List.length xs in
              { sample = fn s =>
                  let val (w, _) = wordBelow (W.fromInt k) s
                  in List.nth (xs, W.toInt w) end
              , shrink = fn _ => []
              , show = fn _ => "<choose>" }
            end

      (* As `oneof`, with a printer (the first sub-generator's) and a
         shrinker (every sub-generator's candidates, in order). *)
      fun union (gs : 'a gen list) : 'a gen =
        case gs of
            [] => raise Domain
          | first :: _ =>
            { sample = #sample (oneof gs)
            , shrink = fn x => List.concat (List.map (fn g => #shrink g x) gs)
            , show = #show first }

      (* As `choose`, with a printer. A value is found again in the list by
         its printed form, and shrinks toward the head of the list. *)
      fun elements (showElem : 'a -> string) (xs : 'a list) : 'a gen =
        let
          val base = choose xs
          val shown = List.map showElem xs
          fun position text =
            let
              fun go (_, []) = NONE
                | go (i, t :: rest) =
                    if t = text then SOME i else go (i + 1, rest)
            in go (0, shown) end
        in
          { sample = #sample base
          , shrink = fn x =>
              (case position (showElem x) of
                   NONE => []
                 | SOME i =>
                     List.map (fn j => List.nth (xs, j)) (shrinkInt i))
          , show = showElem }
        end

      (* Weighted `union`. Weights are non-negative and not all zero. *)
      fun frequency (wgs : (int * 'a gen) list) : 'a gen =
        let
          val () =
            if List.exists (fn (w, _) => w < 0) wgs then raise Domain else ()
          val live = List.filter (fn (w, _) => w > 0) wgs
          fun weight w = IntInf.fromLarge (Int.toLarge w)
          val total : IntInf.int =
            List.foldl (fn ((w, _), acc) => weight w + acc) 0 live
          val () =
            if total = 0 orelse total >= two32 * two32
            then raise Domain else ()
          fun pick (_, []) = raise Domain
            | pick (_, [(_, g)]) = g
            | pick (n : IntInf.int, (w, g) :: rest) =
                if n < weight w then g else pick (n - weight w, rest)
          val gens = List.map (fn (_, g) => g) live
        in
          { sample = fn s =>
              let val (w, s1) = wordBelow (wordOfBig total) s
              in #sample (pick (bigOfWord w, live)) s1 end
          , shrink = fn x =>
              List.concat (List.map (fn (g : 'a gen) => #shrink g x) gens)
          , show = #show (List.hd gens) }
        end

      fun option (g : 'a gen) : 'a option gen =
        { sample = fn s =>
            let val (w, s1) = wordBelow 0w4 s
            in if w = 0w0 then NONE else SOME (#sample g s1) end
        , shrink = fn NONE => []
                    | SOME x => NONE :: List.map SOME (#shrink g x)
        , show = fn NONE => "NONE"
                  | SOME x =>
                      let val t = #show g x
                      in if String.isPrefix "SOME " t
                         then "SOME (" ^ t ^ ")" else "SOME " ^ t end }

      fun tuple3 (ga : 'a gen, gb : 'b gen, gc : 'c gen) : ('a * 'b * 'c) gen =
        { sample = fn s =>
            let val (s1, rest) = split s
                val (s2, s3) = split rest
            in (#sample ga s1, #sample gb s2, #sample gc s3) end
        , shrink = fn (a, b, c) =>
            List.map (fn a' => (a', b, c)) (#shrink ga a)
            @ List.map (fn b' => (a, b', c)) (#shrink gb b)
            @ List.map (fn c' => (a, b, c')) (#shrink gc c)
        , show = fn (a, b, c) =>
            "(" ^ #show ga a ^ "," ^ #show gb b ^ "," ^ #show gc c ^ ")" }

      fun vector (g : 'a gen) : 'a vector gen =
        let fun toList v = Vector.foldr (op ::) [] v
        in withShow (fn v => "#" ^ showList (#show g) (toList v))
             (imap (Vector.fromList, toList) (list g))
        end

      val word8 : Word8.word gen =
        withShow (fn b => "0wx" ^ Word8.toString b)
          (imap (Word8.fromInt, Word8.toInt) (intRange (0, 255)))

      fun bytes (lo, hi) : Word8Vector.vector gen =
        withShow bytesHex
          (imap (Word8Vector.fromList, Word8Vector.foldr (op ::) [])
             (listOfRange (lo, hi) word8))

      (* Toward 0w0 by the same halving steps as shrinkInt. *)
      fun shrinkWord (n : W.word) : W.word list =
        if n = 0w0 then []
        else
          let
            fun halves cur acc =
              if cur = 0w0 then List.rev acc
              else halves (W.>> (cur, 0w1)) (W.- (n, cur) :: acc)
          in
            (* the first entry of `halves` is n - n = 0w0 *)
            halves n []
          end

      val word64 : W.word gen =
        { sample = fn s => let val (w, _) = nextWord s in w end
        , shrink = shrinkWord
        , show = fn w => "0wx" ^ W.toString w }

      fun intInfRange (lo : IntInf.int, hi : IntInf.int) : IntInf.int gen =
        if lo > hi then raise Domain
        else
          let
            val two64 : IntInf.int = two32 * two32
            val width = hi - lo + 1
            val top = width - 1
            val toWord = wordOfBig
            val ofWord = bigOfWord
            (* The number of 64-bit limbs of `top` and its highest limb. *)
            fun limbs (n : IntInf.int, k) =
              if n < two64 then (k + 1, n) else limbs (n div two64, k + 1)
            val (count, high) = limbs (top, 0)
            fun smear (w, shift) = W.orb (w, W.>> (w, shift))
            val mask =
              List.foldl (fn (shift, w) => smear (w, shift)) (toWord high)
                [0w1, 0w2, 0w4, 0w8, 0w16, 0w32]
            (* Wider than one word: draw `count` words, the first cut to the
               bits `top` uses, and retry while the result exceeds `top`. *)
            fun wide s =
              let
                val (w, s1) = nextWord s
                fun more (0, acc, s) = (acc, s)
                  | more (k, acc, s) =
                      let val (w, s') = nextWord s
                      in more (k - 1, acc * two64 + ofWord w, s') end
                val (n, s2) = more (count - 1, ofWord (W.andb (w, mask)), s1)
              in if n > top then wide s2 else n end
            (* At most one word: the same draw as intRange. *)
            fun narrow s =
              let val (w, _) =
                    if width = two64 then nextWord s
                    else wordBelow (toWord width) s
              in ofWord w end
            fun shrinkBig (n : IntInf.int) =
              if n = 0 then []
              else
                let
                  fun halves (cur : IntInf.int) acc =
                    if cur = 0 then List.rev acc
                    else halves (IntInf.quot (cur, 2)) ((n - cur) :: acc)
                in
                  (* the first entry of `halves` is n - n = 0 *)
                  halves n []
                end
          in
            { sample = fn s => lo + (if count = 1 then narrow s else wide s)
            , shrink = fn n =>
                List.filter (fn m => m >= lo andalso m <= hi andalso m <> n)
                  (shrinkBig n)
            , show = IntInf.toString }
          end

      fun realRange (lo : real, hi : real) : real gen =
        if not (Real.isFinite lo andalso Real.isFinite hi) orelse lo > hi
        then raise Domain
        else
          let
            (* Real constants are named, not written where they are used. *)
            val zero = 0.0
            val one = 1.0
            val two = 2.0
            fun inRange x = x >= lo andalso x <= hi
            (* A whole number shrinks like an int; anything else first loses
               its fraction. *)
            fun candidates r =
              let val whole = Real.realTrunc r in
                if Real.== (whole, r) then
                  let
                    fun halves cur acc =
                      if Real.== (cur, zero) then List.rev acc
                      else halves (Real.realTrunc (cur / two))
                             ((r - cur) :: acc)
                  in halves r [] end
                else if Real.== (whole, zero) then [zero]
                else [zero, whole]
              end
          in
            { sample = fn s =>
                let val u = #sample real s
                    val x = lo * (one - u) + hi * u
                in
                  (* Not Real.max/min: for bounds of ~0.0 and 0.0 they return
                     a different zero under each compiler. *)
                  if x < lo then lo else if x > hi then hi else x
                end
            , shrink = fn r =>
                if Real.isFinite r then
                  List.filter (fn c => inRange c andalso Real.!= (c, r))
                    (candidates r)
                else []
            , show = fmtRealDet }
          end

      fun charRange (lo : char, hi : char) : char gen =
        if lo > hi then raise Domain
        else
          let
            val base = intRange (Char.ord lo, Char.ord hi)
            (* Simplest first; a character shrinks to those listed before
               it, or to all of them if it is not listed. *)
            val simple =
              List.rev
                (List.foldl
                   (fn (c, acc) =>
                      if c < lo orelse c > hi
                         orelse List.exists (fn d => d = c) acc
                      then acc else c :: acc)
                   [] [#"a", #"A", #"0", #" ", lo])
            fun earlier (_, []) = []
              | earlier (c, d :: rest) =
                  if c = d then [] else d :: earlier (c, rest)
          in
            { sample = fn s => Char.chr (#sample base s)
            , shrink = fn c => earlier (c, simple)
            , show = fn c => "#\"" ^ escapeChar c ^ "\"" }
          end
    end

    (* A property, with the element type existentially hidden: given a shrink
       budget (NONE for no limit) and a seed it samples one value, checks the
       predicate, and (on failure) shrinks the value to a minimal failing one,
       returning its rendering. *)
    type property =
      int option -> seed
      -> { failed : bool, counterexample : string, shrinks : int }

    datatype result =
        Passed of int
      | Failed of { counterexample : string
                  , seed : Word64.word
                  , shrinks : int }

    val numTests = 100
    val defaultSeed = 0wx853C49E6748FEA9B : Word64.word

    (* Greedily shrink while the value still fails. `verdict` is NONE for a
       value that passes and SOME reason for one that fails. *)
    fun minimise (g : 'a gen) (verdict : 'a -> string option) budget start =
      let
        fun firstFailing [] = NONE
          | firstFailing (c :: cs) =
              (case verdict c of
                   NONE => firstFailing cs
                 | SOME reason => SOME (c, reason))
        fun spent steps =
          case budget of NONE => false | SOME limit => steps >= limit
        fun go (v, reason, steps) =
          if spent steps then (v, reason, steps)
          else
            case firstFailing (#shrink g v) of
                NONE => (v, reason, steps)
              | SOME (c, reason') => go (c, reason', steps + 1)
      in go start end

    val passedCase = { failed = false, counterexample = "", shrinks = 0 }

    fun forAll (g : 'a gen) (pred : 'a -> bool) : property =
      fn budget => fn s =>
        let
          val x = #sample g s
          fun verdict v =
            if (pred v handle _ => false) then NONE else SOME ""
        in
          case verdict x of
              NONE => passedCase
            | SOME _ =>
                let val (v, _, steps) = minimise g verdict budget (x, "", 0)
                in { failed = true, counterexample = #show g v
                   , shrinks = steps } end
        end

    datatype 'a drawn = Drawn of 'a | Threw of exn

    (* The newer property builders: the reason a value failed is appended to
       the counterexample, and an exception raised while sampling is a
       failure of the property rather than of the run. *)
    fun forAllReason (g : 'a gen) (verdict : 'a -> string option) : property =
      fn budget => fn s =>
        case (Drawn (#sample g s) handle e => Threw e) of
            Threw e =>
              { failed = true
              , counterexample =
                  "<exception " ^ exnText e ^ " while generating>"
              , shrinks = 0 }
          | Drawn x =>
              (case verdict x of
                   NONE => passedCase
                 | SOME reason =>
                     let
                       val (v, why, steps) =
                         minimise g verdict budget (x, reason, 0)
                     in
                       { failed = true
                       , counterexample =
                           #show g v
                           ^ (if why = "" then "" else " (" ^ why ^ ")")
                       , shrinks = steps }
                     end)

    fun forAllShow (g : 'a gen) (showValue : 'a -> string)
                   (pred : 'a -> bool) : property =
      forAllReason (Gen.withShow showValue g)
        (fn v =>
           (if pred v then NONE else SOME "")
           handle e => SOME ("raised " ^ exnText e))

    fun forAllUnit (g : 'a gen) (body : 'a -> unit) : property =
      forAllReason g
        (fn v =>
           (body v; NONE)
           handle TestFailure msg => SOME msg
                | e => SOME ("raised " ^ exnText e))

    (* Check a property over `numTests` cases. The per-case seed is derived
       from `seed` by stepping SplitMix64, so a given starting seed always
       produces the same sequence of cases (hence reproducible failures). *)
    fun checkCases (seed : Word64.word, cases, budget) (prop : property) =
      let
        fun loop (0, _, n) = { result = Passed cases, testsRun = n }
          | loop (k, s, n) =
              let val (_, s') = nextWord s
                  val r = prop budget s'
              in
                if #failed r then
                  { result = Failed { counterexample = #counterexample r
                                    , seed = seed
                                    , shrinks = #shrinks r }
                  , testsRun = n + 1 }
                else loop (k - 1, s', n + 1)
              end
      in
        loop (cases, seed, 0)
      end

    fun check (seed : Word64.word) (prop : property) : result =
      #result (checkCases (seed, numTests, NONE) prop)

    fun checkWith { seed : Word64.word, numTests = cases, maxShrinks }
                  (prop : property) =
      if cases < 0 orelse maxShrinks < 0 then raise Domain
      else checkCases (seed, cases, SOME maxShrinks) prop
  end

  fun falsified (counterexample, detail, seed) =
    raise TestFailure
      ("property falsified: " ^ counterexample ^ " (after " ^ detail
       ^ " shrinks, seed " ^ Word64.toString seed ^ ")")

  fun propTest name (prop : Prop.property) : test =
    test name
      (fn () =>
         case Prop.check Prop.defaultSeed prop of
             Prop.Passed _ => ()
           | Prop.Failed { counterexample, seed, shrinks } =>
               falsified (counterexample, Int.toString shrinks, seed))

  fun propTestWith (config : { seed : Word64.word, numTests : int
                             , maxShrinks : int })
                   name (prop : Prop.property) : test =
    test name
      (fn () =>
         case Prop.checkWith config prop of
             { result = Prop.Passed _, ... } => ()
           | { result = Prop.Failed { counterexample, seed, shrinks }
             , testsRun } =>
               falsified
                 ( counterexample
                 , Int.toString testsRun ^ " tests, " ^ Int.toString shrinks
                 , seed ))

  (* Keep a name or failure reason on its own line and out of the reach of TAP
     directives: line breaks become \n and \r, and `\` and `#` are escaped
     with a backslash. *)
  val escape =
    String.translate
      (fn #"\n" => "\\n"
        | #"\r" => "\\r"
        | #"\\" => "\\\\"
        | #"#" => "\\#"
        | c => String.str c)

  (* The reason is printed after ` # `, where a leading TODO or SKIP (in any
     case) would tell a TAP consumer to ignore the failure. *)
  fun showReason reason =
    let
      val word =
        String.map Char.toUpper
          (Substring.string
             (Substring.dropl Char.isSpace (Substring.full reason)))
      val directive =
        String.isPrefix "TODO" word orelse String.isPrefix "SKIP" word
    in
      (if directive then "failed: " else "") ^ escape reason
    end

  fun resultLine (n, name, outcome) =
    case outcome of
        NONE => "ok " ^ Int.toString n ^ " - " ^ escape name
      | SOME reason =>
          "not ok " ^ Int.toString n ^ " - " ^ escape name
          ^ " # " ^ showReason reason

  (* ---- Running ---------------------------------------------------------- *)

  type summary =
    { passed : int, failed : int, skipped : int
    , failures : { suite : string, name : string, reason : string } list }

  datatype outcome =
      Pass
    | Failure of string
    | Skipped of string             (* not run *)
    | TodoFailed of string * string (* the todo reason, the failure *)
    | TodoPassed of string

  datatype format = Plain | Tap14

  fun directive (word, reason) =
    " # " ^ word ^ (if reason = "" then "" else " " ^ escape reason)

  (* The plain report's line for one result, without the final newline. *)
  fun plainLine (n, name, outcome) =
    case outcome of
        Pass => resultLine (n, name, NONE)
      | Failure reason => resultLine (n, name, SOME reason)
      | Skipped why => resultLine (n, name, NONE) ^ directive ("SKIP", why)
      | TodoPassed why => resultLine (n, name, NONE) ^ directive ("TODO", why)
      | TodoFailed (why, _) =>
          "not ok " ^ Int.toString n ^ " - " ^ escape name
          ^ directive ("TODO", why)

  (* A YAML double-quoted scalar. *)
  fun yamlString text =
    let
      fun hex n = String.str (String.sub (hexDigits, n))
      fun one c =
        case c of
            #"\\" => "\\\\"
          | #"\"" => "\\\""
          | #"\n" => "\\n"
          | #"\r" => "\\r"
          | #"\t" => "\\t"
          | _ =>
              let val n = Char.ord c in
                if n < 32 orelse n = 127
                then "\\x" ^ hex (n div 16) ^ hex (n mod 16)
                else String.str c
              end
    in "\"" ^ String.translate one text ^ "\"" end

  (* The TAP 14 lines for one result, each with its newline. *)
  fun tapLines (n, sname, name, outcome) =
    let
      val point = Int.toString n ^ " - " ^ escape sname ^ ": " ^ escape name
      fun diagnostics reason =
        [ "  ---\n"
        , "  message: " ^ yamlString reason ^ "\n"
        , "  suite: " ^ yamlString sname ^ "\n"
        , "  ...\n" ]
    in
      case outcome of
          Pass => ["ok " ^ point ^ "\n"]
        | Failure reason => ("not ok " ^ point ^ "\n") :: diagnostics reason
        | Skipped why => ["ok " ^ point ^ directive ("SKIP", why) ^ "\n"]
        | TodoPassed why => ["ok " ^ point ^ directive ("TODO", why) ^ "\n"]
        | TodoFailed (why, reason) =>
            ("not ok " ^ point ^ directive ("TODO", why) ^ "\n")
            :: diagnostics reason
    end

  (* The one runner behind `run`, `runWith` and `runTap14`. `describe`
     renders an exception that is not a TestFailure. *)
  fun runSuites { emit : string -> unit, filter : string -> bool
                , failFast : bool, describe : exn -> string, format : format }
                (suites : suite list) : summary =
    let
      val count   = ref 0
      val passed  = ref 0
      val failed  = ref 0
      val skipped = ref 0
      val failures = ref []
      val stopped = ref false

      (* A suite keeps its header when the filter leaves it a test, or when it
         had none to begin with. *)
      val selected =
        List.mapPartial
          (fn (sname, tests) =>
             let
               val kept =
                 List.filter
                   (fn (t : test) => filter (sname ^ "/" ^ #name t)) tests
             in
               if List.null kept andalso not (List.null tests) then NONE
               else SOME (sname, kept)
             end)
          suites
      val anyOnly =
        List.exists (fn (_, tests) => List.exists (fn (t : test) => #only t) tests)
          selected
      val total =
        List.foldl (fn ((_, tests), n) => n + List.length tests) 0 selected

      fun attempt body =
        (body (); NONE)
        handle TestFailure msg => SOME msg
             | e => SOME ("unexpected exception: " ^ describe e)

      fun outcomeOf ({ body, status, only, ... } : test) =
        case status of
            Skip why => Skipped why
          | _ =>
            if anyOnly andalso not only then Skipped "not marked only"
            else
              case (status, attempt body) of
                  (Todo why, NONE) => TodoPassed why
                | (Todo why, SOME reason) => TodoFailed (why, reason)
                | (_, NONE) => Pass
                | (_, SOME reason) => Failure reason

      fun runTest sname (t : test) =
        if !stopped then ()
        else
          let
            val () = count := !count + 1
            val n = !count
            val outcome = outcomeOf t
          in
            (case outcome of
                 Pass => passed := !passed + 1
               | TodoPassed _ => passed := !passed + 1
               | Skipped _ => skipped := !skipped + 1
               | TodoFailed _ => skipped := !skipped + 1
               | Failure reason =>
                   ( failed := !failed + 1
                   ; failures :=
                       { suite = sname, name = #name t, reason = reason }
                       :: !failures
                   ; if failFast then stopped := true else () ));
            (case format of
                 Plain => emit (plainLine (n, #name t, outcome) ^ "\n")
               | Tap14 => List.app emit (tapLines (n, sname, #name t, outcome)))
          end

      fun runSuite (sname, tests) =
        if !stopped then ()
        else
          ( (case format of
                 Plain => emit ("# Suite: " ^ escape sname ^ "\n")
               | Tap14 => ())
          ; List.app (runTest sname) tests )

      val () =
        case format of
            Plain => ()
          | Tap14 =>
              ( emit "TAP version 14\n"
              ; emit ("1.." ^ Int.toString total ^ "\n") )
      val () = List.app runSuite selected
      val () =
        case format of
            Plain =>
              emit ("\n" ^ Int.toString (!passed) ^ " passed, "
                    ^ Int.toString (!failed) ^ " failed"
                    ^ (if !skipped = 0 then ""
                       else ", " ^ Int.toString (!skipped) ^ " skipped")
                    ^ "\n")
          | Tap14 =>
              ( if !stopped
                then emit "Bail out! stopped at the first failure\n" else ()
              ; emit ("# passed: " ^ Int.toString (!passed) ^ "\n")
              ; emit ("# failed: " ^ Int.toString (!failed) ^ "\n")
              ; emit ("# skipped: " ^ Int.toString (!skipped) ^ "\n") )
    in
      { passed = !passed, failed = !failed, skipped = !skipped
      , failures = List.rev (!failures) }
    end

  (* Execute each test, catching failures per-test. Prints a TAP-like line
     per test ("ok N - name" / "not ok N - name # reason"), a "# Suite: name"
     header per suite, and a final summary. Returns true iff all passed. *)
  fun run suites =
    #failed (runSuites { emit = print, filter = fn _ => true
                       , failFast = false, describe = exnName
                       , format = Plain } suites) = 0

  fun runWith { emit, filter, failFast } suites =
    runSuites { emit = emit, filter = filter, failFast = failFast
              , describe = exnText, format = Plain } suites

  fun runTap14 { emit, filter, failFast } suites =
    runSuites { emit = emit, filter = filter, failFast = failFast
              , describe = exnText, format = Tap14 } suites
end
