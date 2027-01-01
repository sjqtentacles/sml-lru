(* A reference model for the whole cache API, and a driver that runs one
   operation sequence through the model and a real cache side by side.

   The model shares no code with the library: it is an unordered list of
   items, each remembering its frequency and the number of the operation that
   last used it, and it answers every question by scanning or sorting that
   list. The driver compares every result and, after every operation, the
   size and `toList`. *)

functor LruModel (structure C : LRU
                  (* an empty cache; `kind` tells the constructors apart *)
                  val newCache : {kind : int, capacity : int,
                                  policy : C.policy, ttl : int option,
                                  sliding : bool} -> (int, int) C.cache
                  (* per-entry ttl, where the structure has it *)
                  val putAtTtl : ((int, int) C.cache -> int -> int -> int -> int
                                  -> (int, int) C.cache) option
                  (* where the library stops counting frequencies *)
                  val maxFreq : int option) =
struct
  type item = {k : int, v : int, freq : int, last : int,
               stamp : int option, life : int option}

  type model = {cap : int, lfu : bool, ttl : int option, sliding : bool,
                clock : int, items : item list}

  type config = {kind : int,        (* 0 and 1 (make/makeTtl) do not slide *)
                 cap : int, lfu : bool, ttl : int option, sliding : bool}

  (* (code, key, value, now) *)
  type operation = int * int * int * int

  fun mk ({cap, lfu, ttl, sliding, ...} : model, clock, items) : model =
    {cap = cap, lfu = lfu, ttl = ttl, sliding = sliding, clock = clock,
     items = items}

  fun governing (m : model) (it : item) =
    case #life it of SOME l => SOME l | NONE => #ttl m

  fun alive (m : model) now (it : item) =
    case (#stamp it, governing m it) of
        (SOME w, SOME t) => now - w <= t
      | _ => true

  fun older (a : item, b : item) = #last a < #last b

  fun sooner (m : model) (a : item, b : item) =
    if #lfu m andalso #freq a <> #freq b then #freq a < #freq b
    else older (a, b)

  fun sortBy lt xs =
    let
      fun ins (x, []) = [x]
        | ins (x, y :: ys) = if lt (x, y) then x :: y :: ys else y :: ins (x, ys)
    in
      List.foldl ins [] xs
    end

  fun ordered (m : model) = sortBy (sooner m) (#items m)
  fun pair (it : item) = (#k it, #v it)
  fun find (m : model) k = List.find (fn (it : item) => #k it = k) (#items m)
  fun without (m : model) k = List.filter (fn (it : item) => #k it <> k) (#items m)

  fun bump f =
    case maxFreq of
        SOME x => if f >= x then f else f + 1
      | NONE => f + 1

  (* drop what is expired at `now`; the dropped items, oldest use first *)
  fun purge (m : model) NONE = (m, [])
    | purge m (SOME now) =
        let val (live, dead) = List.partition (alive m now) (#items m)
        in (mk (m, #clock m, live), sortBy older dead) end

  fun mPut (m : model) now life k v =
    if #cap m = 0 then (m, NONE, [])
    else
      let
        val (m, dead) = purge m now
        val clock = #clock m + 1
        fun item freq = {k = k, v = v, freq = freq, last = clock,
                         stamp = now, life = life}
      in
        case find m k of
            SOME it => (mk (m, clock, item (bump (#freq it)) :: without m k), NONE, dead)
          | NONE =>
              if List.length (#items m) < #cap m
              then (mk (m, clock, item 1 :: #items m), NONE, dead)
              else
                (case ordered m of
                     victim :: _ =>
                       (mk (m, clock, item 1 :: without m (#k victim)),
                        SOME (pair victim), dead)
                   | [] => (mk (m, clock, [item 1]), NONE, dead))
      end

  fun mGet (m : model) now k =
    let
      val (m, _) = purge m now
      val clock = #clock m + 1
    in
      case find m k of
          NONE => (NONE, mk (m, clock, #items m))
        | SOME it =>
            let
              val stamp =
                if #sliding m andalso isSome now andalso isSome (#stamp it)
                then now else #stamp it
              val it' = {k = k, v = #v it, freq = bump (#freq it), last = clock,
                         stamp = stamp, life = #life it}
            in
              (SOME (#v it), mk (m, clock, it' :: without m k))
            end
    end

  fun newModel ({kind, cap, lfu, ttl, sliding} : config) : model =
    {cap = cap, lfu = lfu, ttl = ttl, sliding = sliding andalso kind > 1,
     clock = 0, items = []}

  val numCodes = 14

  (* One operation on both. The bool says whether every result agreed. *)
  fun apply ((code, k, v, now) : operation, c, m : model) =
    case code of
        0 => (C.put c k v, #1 (mPut m NONE NONE k v), true)
      | 1 =>
          let val (r, c) = C.get c k
              val (mr, m) = mGet m NONE k
          in (c, m, r = mr) end
      | 2 => (C.putAt c now k v, #1 (mPut m (SOME now) NONE k v), true)
      | 3 =>
          let val (r, c) = C.getAt c now k
              val (mr, m) = mGet m (SOME now) k
          in (c, m, r = mr) end
      | 4 => (C.remove c k, mk (m, #clock m, without m k), true)
      | 5 =>
          (case putAtTtl of
               SOME f =>
                 let val life = v mod 7
                 in (f c now life k v, #1 (mPut m (SOME now) (SOME life) k v), true)
                 end
             | NONE => (C.putAt c now k v, #1 (mPut m (SOME now) NONE k v), true))
      | 6 =>
          let val (c, n) = C.purgeExpired c now
              val (m, dead) = purge m (SOME now)
          in (c, m, n = List.length dead) end
      | 7 =>
          let
            val it = find m k
            val live = List.filter (alive m now) (ordered m)
            val left =
              case it of
                  NONE => NONE
                | SOME it =>
                    (case (#stamp it, governing m it) of
                         (SOME w, SOME t) =>
                           if alive m now it then SOME (w + t - now) else NONE
                       | _ => NONE)
            val all = List.map pair (ordered m)
          in
            (c, m,
             C.peek c k = Option.map #v it
             andalso C.peekAt c now k
                     = (case it of
                            SOME it => if alive m now it then SOME (#v it) else NONE
                          | NONE => NONE)
             andalso C.contains c k = isSome it
             andalso C.ttlRemaining c now k = left
             andalso C.sizeAt c now = List.length live
             andalso C.toListAt c now = List.map pair live
             andalso C.victim c = (case all of [] => NONE | x :: _ => SOME x)
             andalso C.keys c = List.map #1 all
             andalso C.fold (fn (k, v, acc) => (k, v) :: acc) [] c = List.rev all
             andalso C.capacity c = #cap m
             andalso C.isEmpty c = List.null all)
          end
      | 8 =>
          let val (c, ev) = C.putEvict c k v
              val (m, mev, _) = mPut m NONE NONE k v
          in (c, m, ev = mev) end
      | 9 =>
          let val (c, {evicted, expired}) = C.putAtEvict c now k v
              val (m, mev, dead) = mPut m (SOME now) NONE k v
          in (c, m, evicted = mev andalso expired = List.map pair dead) end
      | 10 =>
          (case (C.popVictim c, ordered m) of
               (NONE, []) => (c, m, true)
             | (SOME (kv, c), it :: _) =>
                 (c, mk (m, #clock m, without m (#k it)), kv = pair it)
             | _ => (c, m, false))
      | 11 =>
          let
            val n = v mod 6
            val sorted = ordered m
            val extra = List.length sorted - n
            val kept = if extra > 0 then List.drop (sorted, extra) else sorted
            val {lfu, ttl, sliding, clock, ...} = m
          in
            (C.resize c n,
             {cap = n, lfu = lfu, ttl = ttl, sliding = sliding, clock = clock,
              items = kept},
             true)
          end
      | 12 =>
          if v mod 2 = 0 then
            let val (r, c) = C.getOrCompute c k (fn k' => v + k')
                val (mr, m) = mGet m NONE k
            in
              case mr of
                  SOME x => (c, m, r = x)
                | NONE => (c, #1 (mPut m NONE NONE k (v + k)), r = v + k)
            end
          else
            let val (r, c) = C.getOrComputeAt c now k (fn k' => v + k')
                val (mr, m) = mGet m (SOME now) k
            in
              case mr of
                  SOME x => (c, m, r = x)
                | NONE => (c, #1 (mPut m (SOME now) NONE k (v + k)), r = v + k)
            end
      | _ =>
          if v mod 40 = 0 then (C.clear c, mk (m, #clock m, []), true)
          else
            let val (r, c) = C.get c k
                val (mr, m) = mGet m NONE k
            in (c, m, r = mr) end

  fun showOp ((code, k, v, now) : operation) =
    "(" ^ Int.toString code ^ "," ^ Int.toString k ^ "," ^ Int.toString v
    ^ "," ^ Int.toString now ^ ")"

  fun showConfig ({kind, cap, lfu, ttl, sliding} : config) =
    "kind=" ^ Int.toString kind ^ " cap=" ^ Int.toString cap
    ^ (if lfu then " LFU" else " LRU")
    ^ " ttl=" ^ (case ttl of NONE => "none" | SOME t => Int.toString t)
    ^ (if sliding then " sliding" else "")

  (* NONE if the cache followed the model throughout, else where it left. *)
  fun run (cfg : config) (ops : operation list) : string option =
    let
      val {kind, cap, lfu, ttl, sliding} = cfg
      val start =
        newCache {kind = kind, capacity = cap,
                  policy = if lfu then C.LFU else C.LRU,
                  ttl = ttl, sliding = sliding}
      fun go ([], _, _, _) = NONE
        | go (oper :: rest, i, c, m) =
            let
              val (c, m, ok) = apply (oper, c, m)
              val same =
                ok andalso C.size c = List.length (#items m)
                andalso C.toList c = List.map pair (ordered m)
            in
              if same then go (rest, i + 1, c, m)
              else SOME (showConfig cfg ^ ": operation " ^ Int.toString i ^ " "
                         ^ showOp oper ^ " disagrees with the model")
            end
    in
      go (ops, 0, start, newModel cfg)
    end

  (* A deterministic operation sequence from a 32-bit linear congruential
     generator (multiplier and increment from Numerical Recipes). With
     `monotone` the ticks never go back; otherwise they jump around.
     `onlyOld` restricts it to the eight original operations. *)
  fun randomOps {seed, count, keys, monotone, onlyOld} : operation list =
    let
      val state = ref (Word32.fromInt seed)
      fun next n =
        ( state := !state * 0w1664525 + 0w1013904223
        ; Word32.toInt (Word32.>> (!state, 0w16)) mod n )
      fun go (0, _, acc) = List.rev acc
        | go (i, now, acc) =
            let
              val code = if onlyOld then next 4 else next numCodes
              val k = next keys
              val v = next 1000
              val now = if monotone then now + next 4 else next 30 - 5
            in
              go (i - 1, now, (code, k, v, now) :: acc)
            end
    in
      go (count, 0, [])
    end
end
