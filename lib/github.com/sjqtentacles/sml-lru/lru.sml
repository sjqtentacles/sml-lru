(* lru.sml

   A purely functional bounded cache. Entries are kept in a plain list; each
   carries:
     - seq:   a monotonically increasing logical sequence number, bumped on
              every operation and re-stamped whenever the entry is written or
              read. Recency order is therefore total and deterministic.
     - freq:  number of accesses (writes and reads), used by the LFU policy.
     - stamp: SOME of the `now` tick of the entry's last write, used for TTL
              expiry, or NONE for an entry written by plain `put`, which never
              expires.

   Because every operation assigns a fresh `seq` (drawn from the cache's
   internal tick counter, which only ever increases until it reaches the
   largest Int and the live entries are renumbered), no two live entries ever
   share a `seq`; we use that to identify an entry for removal. The internal
   tick is independent of the caller-supplied `now`, so recency ordering stays
   well-defined even when many operations share a single logical time. *)

(* A stable merge sort; `lt (a, b)` is "a sorts strictly before b". The merge
   is tail recursive and the recursion depth is logarithmic. *)
structure LruUtil =
struct
  fun sort lt xs =
    let
      fun merge ([], ys, acc) = List.revAppend (acc, ys)
        | merge (xs, [], acc) = List.revAppend (acc, xs)
        | merge (x :: xs, y :: ys, acc) =
            if lt (y, x) then merge (x :: xs, ys, y :: acc)
            else merge (xs, y :: ys, x :: acc)
      fun go (xs, n) =
        if n <= 1 then xs
        else
          let val h = n div 2
          in merge (go (List.take (xs, h), h),
                    go (List.drop (xs, h), n - h), [])
          end
    in
      go (xs, List.length xs)
    end

  (* Ticks left from `now` until `written + ttl`, or NONE when that is past.
     The sum can overflow Int, so it is taken in LargeInt. The answer stops at
     2^31 - 1 whatever the size of Int, to be the same on every compiler. *)
  fun ticksLeft (written, ttl, now) =
    let
      val left = LargeInt.fromInt written + LargeInt.fromInt ttl
                 - LargeInt.fromInt now
    in
      if left < 0 then NONE
      else SOME (LargeInt.toInt (LargeInt.min (left, 2147483647)))
    end
end

(* `maxCount` is the largest value the internal counters may reach, or NONE for
   no limit. It has no visible effect except on LFU counts, which stop there;
   it is a parameter only so that the tests can use a small one. *)
functor LruFn (val maxCount : int option) :> LRU =
struct
  datatype policy = LRU | LFU

  type ('k, 'v) entry =
    {key : 'k, value : 'v, seq : int, freq : int, stamp : int option}

  type ('k, 'v) cache =
    {capacity : int,
     policy   : policy,
     eq       : 'k * 'k -> bool,
     ttl      : int option,
     tick     : int,
     entries  : ('k, 'v) entry list}

  fun mk (capacity, policy, eq, ttl, tick, entries) : ('k, 'v) cache =
    {capacity = capacity, policy = policy, eq = eq,
     ttl = ttl, tick = tick, entries = entries}

  fun make {capacity, policy, eq} =
    if capacity < 0 then raise Domain
    else mk (capacity, policy, eq, NONE, 0, [])

  fun makeTtl {capacity, policy, ttl, eq} =
    if capacity < 0 orelse ttl < 0 then raise Domain
    else mk (capacity, policy, eq, SOME ttl, 0, [])

  fun size (c : ('k, 'v) cache) = List.length (#entries c)

  (* An entry is alive at `now` when its age does not exceed the ttl. With no
     ttl, no stamp or no `now` every entry is alive. The age is computed in
     LargeInt because the difference of two ticks can overflow Int. *)
  fun alive (SOME t) (SOME now) ({stamp = SOME w, ...} : ('k, 'v) entry) =
        LargeInt.fromInt now - LargeInt.fromInt w <= LargeInt.fromInt t
    | alive _ _ _ = true

  fun purge ttl now entries = List.filter (alive ttl now) entries

  fun atMax n = case maxCount of NONE => false | SOME m => n >= m

  fun bumpFreq freq = if atMax freq then freq else freq + 1

  (* The next tick, with the entries to use it with. At the limit the entries
     are renumbered 1..n; the list is always most recent first. *)
  fun nextTick (tick, entries : ('k, 'v) entry list) =
    if not (atMax tick) then (tick + 1, entries)
    else
      let
        fun renumber (_, []) = []
          | renumber (i, {key, value, seq = _, freq, stamp} :: es) =
              {key = key, value = value, seq = i, freq = freq, stamp = stamp}
              :: renumber (i - 1, es)
        val n = List.length entries
      in
        (n + 1, renumber (n, entries))
      end

  (* Is `a` more evictable than `b` under the given policy?  More evictable
     entries sort earlier in `toList` and are removed first. *)
  fun moreEvictable policy (a : ('k, 'v) entry, b : ('k, 'v) entry) =
    case policy of
        LRU => #seq a < #seq b
      | LFU => if #freq a <> #freq b then #freq a < #freq b
               else #seq a < #seq b

  (* The single most-evictable entry, or NONE for an empty list. *)
  fun victim policy entries =
    case entries of
        [] => NONE
      | e :: es =>
          SOME (List.foldl
                  (fn (x, best) => if moreEvictable policy (x, best) then x else best)
                  e es)

  (* Drop the most-evictable entries until at most `capacity` remain. *)
  fun trimTo (capacity, policy) entries =
    if List.length entries <= capacity then entries
    else
      case victim policy entries of
          NONE => entries
        | SOME v =>
            trimTo (capacity, policy)
              (List.filter (fn e => #seq e <> #seq v) entries)

  fun partitionKey eq k entries =
    List.partition (fn e => eq (#key e, k)) entries

  (* `now` is NONE for the plain operations, SOME tick for the *At ones. *)
  fun putWith (c : ('k, 'v) cache) now k v =
    let
      val {capacity, policy, eq, ttl, tick, entries} = c
      val (tick', live) = nextTick (tick, purge ttl now entries)
      val (matches, rest) = partitionKey eq k live
      val freq' =
        case matches of
            existing :: _ => bumpFreq (#freq existing)
          | [] => 1
      (* For a brand-new key at capacity, make room among existing entries
         first; an overwrite keeps the count unchanged. *)
      val rest' =
        case matches of
            _ :: _ => rest
          | [] => trimTo (capacity - 1, policy) rest
      val entry = {key = k, value = v, seq = tick', freq = freq', stamp = now}
    in
      if capacity = 0 then c
      else mk (capacity, policy, eq, ttl, tick', entry :: rest')
    end

  fun getWith (c : ('k, 'v) cache) now k =
    let
      val {capacity, policy, eq, ttl, tick, entries} = c
      val (tick', live) = nextTick (tick, purge ttl now entries)
      val (matches, rest) = partitionKey eq k live
    in
      case matches of
          existing :: _ =>
            let
              val touched =
                {key = #key existing, value = #value existing,
                 seq = tick', freq = bumpFreq (#freq existing), stamp = #stamp existing}
            in
              (SOME (#value existing),
               mk (capacity, policy, eq, ttl, tick', touched :: rest))
            end
        | [] =>
            (NONE, mk (capacity, policy, eq, ttl, tick', live))
    end

  fun putAt c now k v = putWith c (SOME now) k v
  fun getAt c now k = getWith c (SOME now) k

  (* Plain put/get: no `now`, so nothing expires and the entry is unstamped. *)
  fun put c k v = putWith c NONE k v
  fun get c k = getWith c NONE k

  fun toList (c : ('k, 'v) cache) =
    let
      val {policy, entries, ...} = c
      (* insertion sort by evictability: most-evictable first *)
      fun insert (x, []) = [x]
        | insert (x, y :: ys) =
            if moreEvictable policy (x, y) then x :: y :: ys
            else y :: insert (x, ys)
      val sorted = List.foldr insert [] entries
    in
      List.map (fn e => (#key e, #value e)) sorted
    end

  (* ------------------------------------------------------------------
     Operations added later. They work on the representation above, and the
     code of the original ones is unchanged. The entry list is always most
     recent first. Keys are matched as `put` and `get` match them: `remove`
     drops every entry that `eq` matches. *)

  fun capacity (c : ('k, 'v) cache) = #capacity c
  fun isEmpty (c : ('k, 'v) cache) = List.null (#entries c)

  fun withEntries ({capacity, policy, eq, ttl, tick, entries = _}
                   : ('k, 'v) cache, entries) =
    mk (capacity, policy, eq, ttl, tick, entries)

  fun pair (e : ('k, 'v) entry) = (#key e, #value e)

  (* `alive` at a known tick. A copy, because a second user of `alive` itself
     would stop MLton inlining it into `purge` and slow every `put` and `get`
     of the program down. *)
  fun liveAt (ttl, now) (e : ('k, 'v) entry) =
    case (ttl, #stamp e) of
        (SOME t, SOME w) =>
          LargeInt.fromInt now - LargeInt.fromInt w <= LargeInt.fromInt t
      | _ => true

  fun find (c : ('k, 'v) cache) k =
    let val eq = #eq c
    in List.find (fn e => eq (#key e, k)) (#entries c) end

  fun peek c k = Option.map #value (find c k)

  fun peekAt c now k =
    case find c k of
        SOME e => if liveAt (#ttl c, now) e then SOME (#value e) else NONE
      | NONE => NONE

  fun contains c k = Option.isSome (find c k)

  (* Entries in eviction order, most evictable first. *)
  fun ordered (c : ('k, 'v) cache) =
    case #policy c of
        LRU => List.rev (#entries c)
      | LFU => LruUtil.sort (moreEvictable LFU) (#entries c)

  fun keys c = List.map #key (ordered c)

  fun fold f b c =
    List.foldl (fn (e, acc) => f (#key e, #value e, acc)) b (ordered c)

  fun toListAt c now =
    List.map pair (List.filter (liveAt (#ttl c, now)) (ordered c))

  fun sizeAt (c : ('k, 'v) cache) now =
    let val live = liveAt (#ttl c, now)
    in List.foldl (fn (e, n) => if live e then n + 1 else n) 0 (#entries c) end

  fun ttlRemaining c now k =
    case (find c k, #ttl c) of
        (SOME {stamp = SOME w, ...}, SOME t) => LruUtil.ticksLeft (w, t, now)
      | _ => NONE

  fun remove (c : ('k, 'v) cache) k =
    case partitionKey (#eq c) k (#entries c) of
        ([], _) => c
      | (_, rest) => withEntries (c, rest)

  fun clear c = withEntries (c, [])

  fun purgeExpired (c : ('k, 'v) cache) now =
    case List.partition (liveAt (#ttl c, now)) (#entries c) of
        (_, []) => (c, 0)
      | (live, dead) => (withEntries (c, live), List.length dead)

  fun resize (c : ('k, 'v) cache) n =
    if n < 0 then raise Domain
    else
      let
        val {capacity = _, policy, eq, ttl, tick, entries} = c
        val extra = List.length entries - n
        val kept =
          if extra <= 0 then entries
          else
            case policy of
                LRU => List.take (entries, n)
              | LFU =>
                  let val last = List.nth (ordered c, extra - 1)
                  in List.filter (fn e => moreEvictable LFU (last, e)) entries
                  end
      in
        mk (n, policy, eq, ttl, tick, kept)
      end

  (* `putWith`, also giving the entry evicted to make room and the entries
     that had expired. The newer operations that store something use
     this and not `put` and `putAt`: with more calls of those in a program
     MLton stops inlining them, and then every call allocates more. *)
  fun putNoting (c : ('k, 'v) cache) now k v =
    let
      val {capacity, policy, eq, ttl, tick, entries} = c
    in
      if capacity = 0 then
        (c, NONE, [])   (* and so nothing stored to expire *)
      else
        let
          val (live, dead) =
            case now of
                NONE => (entries, [])
              | SOME t => List.partition (liveAt (ttl, t)) entries
          val (tick', live) = nextTick (tick, live)
          val (freq', rest, evicted) =
            case partitionKey eq k live of
                (existing :: _, rest) => (bumpFreq (#freq existing), rest, NONE)
              | ([], rest) =>
                  if List.length rest < capacity then (1, rest, NONE)
                  else
                    (case victim policy rest of
                         NONE => (1, rest, NONE)
                       | SOME v =>
                           (1, List.filter (fn e => #seq e <> #seq v) rest,
                            SOME v))
          val entry = {key = k, value = v, seq = tick', freq = freq', stamp = now}
        in
          (mk (capacity, policy, eq, ttl, tick', entry :: rest), evicted,
           List.rev dead)
        end
    end

  fun putEvict c k v =
    let val (c', evicted, _) = putNoting c NONE k v
    in (c', Option.map pair evicted) end

  fun putAtEvict c now k v =
    let val (c', evicted, expired) = putNoting c (SOME now) k v
    in
      (c', {evicted = Option.map pair evicted, expired = List.map pair expired})
    end

  fun popVictim (c : ('k, 'v) cache) =
    case victim (#policy c) (#entries c) of
        NONE => NONE
      | SOME v =>
          SOME (pair v,
                withEntries
                  (c, List.filter (fn e => #seq e <> #seq v) (#entries c)))

  fun computeWith c now k f =
    case getWith c now k of
        (SOME v, c') => (v, c')
      | (NONE, c') => let val v = f k in (v, #1 (putNoting c' now k v)) end

  fun getOrCompute c k f = computeWith c NONE k f
  fun getOrComputeAt c now k f = computeWith c (SOME now) k f

  (* Last, because it hides the helper of the same name. *)
  val victim = fn (c : ('k, 'v) cache) =>
    Option.map pair (victim (#policy c) (#entries c))
end

structure Lru = LruFn (val maxCount = Int.maxInt)

(* ------------------------------------------------------------------ *)
(* The extended cache: the same operations over a representation of its own,
   with sliding expiration, per-entry ttls and, for ordered keys, balanced
   trees. It shares no cache code with `LruFn`, only the policy type and LruUtil.

   An entry adds `life` to the fields described at the top: SOME of a
   per-entry ttl that overrides the cache-wide one (written by `putAtTtl`), or
   NONE. `maxCount` is as for `LruFn`. *)
functor LruExtFn (structure Base : LRU
                  val maxCount : int option)
  :> LRU_EXT where type policy = Base.policy =
struct
  datatype policy = datatype Base.policy

  type ('k, 'v) ent =
    {key : 'k, value : 'v, seq : int, freq : int,
     stamp : int option, life : int option}

  fun atMax n = case maxCount of NONE => false | SOME m => n >= m
  fun bumpFreq freq = if atMax freq then freq else freq + 1

  fun kv (e : ('k, 'v) ent) = (#key e, #value e)

  fun setSeq ({key, value, seq = _, freq, stamp, life} : ('k, 'v) ent, i)
      : ('k, 'v) ent =
    {key = key, value = value, seq = i, freq = freq, stamp = stamp, life = life}

  (* The ttl that governs an entry: its own, else the cache's. *)
  fun effTtl (ttl : int option) (e : ('k, 'v) ent) =
    case #life e of SOME l => SOME l | NONE => ttl

  (* Alive at `now`: the age does not exceed the governing ttl. An entry
     without a stamp or without a governing ttl never expires. LargeInt,
     because the difference of two ticks can overflow Int. *)
  fun aliveAt ttl now (e : ('k, 'v) ent) =
    case (#stamp e, effTtl ttl e) of
        (SOME w, SOME t) =>
          LargeInt.fromInt now - LargeInt.fromInt w <= LargeInt.fromInt t
      | _ => true

  (* The last tick at which an entry is still alive, or NONE when it never
     expires. A sum beyond the largest Int cannot be reached by any `now`, so
     it also counts as "never". *)
  fun expiry ttl (e : ('k, 'v) ent) : int option =
    case (#stamp e, effTtl ttl e) of
        (SOME w, SOME t) => (SOME (w + t) handle Overflow => NONE)
      | _ => NONE

  fun cmp2 ((a, b) : int * int, (c, d) : int * int) =
    case Int.compare (a, c) of EQUAL => Int.compare (b, d) | ord => ord

  (* Eviction rank: smaller is evicted sooner. `seq` is unique among the live
     entries, so ranks are too. *)
  fun rankKey policy (e : ('k, 'v) ent) =
    case policy of LRU => (0, #seq e) | LFU => (#freq e, #seq e)

  fun evictsBefore policy (a, b) =
    cmp2 (rankKey policy a, rankKey policy b) = LESS

  (* ---- a small AVL map (Adelson-Velsky and Landis, 1962), with the key
     order passed to each operation ---- *)

  datatype ('a, 'b) tree =
      E
    | N of ('a, 'b) tree * 'a * 'b * ('a, 'b) tree * int   (* int: height *)

  fun height E = 0
    | height (N (_, _, _, _, h)) = h

  fun node (l, k, v, r) = N (l, k, v, r, 1 + Int.max (height l, height r))

  (* Rebuild a node whose subtrees' heights differ by at most 2. *)
  fun balance (l, k, v, r) =
    let
      val hl = height l and hr = height r
    in
      if hl > hr + 1 then
        (case l of
             N (ll, lk, lv, lr, _) =>
               if height ll >= height lr
               then node (ll, lk, lv, node (lr, k, v, r))
               else
                 (case lr of
                      N (lrl, lrk, lrv, lrr, _) =>
                        node (node (ll, lk, lv, lrl), lrk, lrv,
                              node (lrr, k, v, r))
                    | E => node (l, k, v, r))
           | E => node (l, k, v, r))
      else if hr > hl + 1 then
        (case r of
             N (rl, rk, rv, rr, _) =>
               if height rr >= height rl
               then node (node (l, k, v, rl), rk, rv, rr)
               else
                 (case rl of
                      N (rll, rlk, rlv, rlr, _) =>
                        node (node (l, k, v, rll), rlk, rlv,
                              node (rlr, rk, rv, rr))
                    | E => node (l, k, v, r))
           | E => node (l, k, v, r))
      else node (l, k, v, r)
    end

  fun tInsert cmp (t, k, v) =
    let
      fun ins E = N (E, k, v, E, 1)
        | ins (N (l, k', v', r, h)) =
            (case cmp (k, k') of
                 LESS => balance (ins l, k', v', r)
               | GREATER => balance (l, k', v', ins r)
               | EQUAL => N (l, k, v, r, h))
    in
      ins t
    end

  fun tFind cmp (t, k) =
    let
      fun look E = NONE
        | look (N (l, k', v', r, _)) =
            (case cmp (k, k') of
                 LESS => look l
               | GREATER => look r
               | EQUAL => SOME v')
    in
      look t
    end

  fun tMin E = NONE
    | tMin (N (E, _, v, _, _)) = SOME v
    | tMin (N (l, _, _, _, _)) = tMin l

  fun tPopMin E = NONE
    | tPopMin (N (E, k, v, r, _)) = SOME (k, v, r)
    | tPopMin (N (l, k, v, r, _)) =
        (case tPopMin l of
             SOME (mk, mv, l') => SOME (mk, mv, balance (l', k, v, r))
           | NONE => NONE)

  fun tDelete cmp (t, k) =
    let
      fun del E = E
        | del (N (l, k', v', r, _)) =
            (case cmp (k, k') of
                 LESS => balance (del l, k', v', r)
               | GREATER => balance (l, k', v', del r)
               | EQUAL =>
                   (case tPopMin r of
                        NONE => l
                      | SOME (mk, mv, r') => balance (l, mk, mv, r')))
    in
      del t
    end

  (* Fold over the values in ascending key order. *)
  fun tFold f acc E = acc
    | tFold f acc (N (l, _, v, r, _)) = tFold f (f (v, tFold f acc l)) r

  (* Values in ascending key order. *)
  fun tValues t =
    let
      fun go (E, acc) = acc
        | go (N (l, _, v, r, _), acc) = go (l, v :: go (r, acc))
    in
      go (t, [])
    end

  (* Values whose key satisfies `below`, ascending; `below` must hold for a
     prefix of the keys. Visits only that prefix and one path. *)
  fun tPrefix below t =
    let
      fun go (E, acc) = acc
        | go (N (l, k, v, r, _), acc) =
            if below k then go (l, v :: go (r, acc)) else go (l, acc)
    in
      go (t, [])
    end

  (* ---- the two stores ----
     XS: entries in a list, most recent (largest seq) first, with their count;
         keys compared by `eq`; every operation is one or a few linear passes.
     TS: three AVL maps over the same entries: by key, by eviction rank and,
         for the entries that can expire, by (expiry, seq). Operations are
         logarithmic. *)
  datatype ('k, 'v) store =
      XS of ('k * 'k -> bool) * int * ('k, 'v) ent list
    | TS of {cmp    : 'k * 'k -> order,
             n      : int,
             byKey  : ('k, ('k, 'v) ent) tree,
             byRank : (int * int, ('k, 'v) ent) tree,
             byExp  : (int * int, ('k, 'v) ent) tree}

  fun sSize (XS (_, n, _)) = n
    | sSize (TS {n, ...}) = n

  fun sEmpty (XS (eq, _, _)) = XS (eq, 0, [])
    | sEmpty (TS {cmp, ...}) =
        TS {cmp = cmp, n = 0, byKey = E, byRank = E, byExp = E}

  fun sFind (XS (eq, _, es)) k = List.find (fn e => eq (#key e, k)) es
    | sFind (TS {cmp, byKey, ...}) k = tFind cmp (byKey, k)

  (* Add an entry whose key is absent and whose seq is the largest so far. *)
  fun sInsert (_, _) (XS (eq, n, es)) e = XS (eq, n + 1, e :: es)
    | sInsert (policy, ttl) (TS {cmp, n, byKey, byRank, byExp}) e =
        TS {cmp = cmp, n = n + 1,
            byKey = tInsert cmp (byKey, #key e, e),
            byRank = tInsert cmp2 (byRank, rankKey policy e, e),
            byExp = (case expiry ttl e of
                         SOME x => tInsert cmp2 (byExp, (x, #seq e), e)
                       | NONE => byExp)}

  (* Remove an entry that is present. *)
  fun sDelete (_, _) (XS (eq, n, es)) (e : ('k, 'v) ent) =
        let
          val s = #seq e
          fun go ([], _) = XS (eq, n, es)
            | go ((x : ('k, 'v) ent) :: xs, acc) =
                if #seq x = s then XS (eq, n - 1, List.revAppend (acc, xs))
                else go (xs, x :: acc)
        in
          go (es, [])
        end
    | sDelete (policy, ttl) (TS {cmp, n, byKey, byRank, byExp}) e =
        TS {cmp = cmp, n = n - 1,
            byKey = tDelete cmp (byKey, #key e),
            byRank = tDelete cmp2 (byRank, rankKey policy e),
            byExp = (case expiry ttl e of
                         SOME x => tDelete cmp2 (byExp, (x, #seq e))
                       | NONE => byExp)}

  (* The entry the policy would evict next. *)
  fun sVictim policy (XS (_, _, es)) =
        (case es of
             [] => NONE
           | e :: rest =>
               (case policy of
                    LRU => SOME (List.last es)
                  | LFU =>
                      SOME (List.foldl
                              (fn (x, best) =>
                                 if evictsBefore LFU (x, best) then x else best)
                              e rest)))
    | sVictim _ (TS {byRank, ...}) = tMin byRank

  (* Entries in eviction order, most evictable first. *)
  fun sOrdered policy (XS (_, _, es)) =
        (case policy of
             LRU => List.rev es
           | LFU => LruUtil.sort (evictsBefore LFU) es)
    | sOrdered _ (TS {byRank, ...}) = tValues byRank

  fun bySeq (a : ('k, 'v) ent, b : ('k, 'v) ent) = #seq a < #seq b

  (* Entries from least to most recently used. *)
  fun sRecency _ (XS (_, _, es)) = List.rev es
    | sRecency policy (TS {byRank, ...}) =
        (case policy of
             LRU => tValues byRank
           | LFU => LruUtil.sort bySeq (tValues byRank))

  (* Drop the entries that are expired at `now`. They are returned from least
     to most recently used. *)
  fun sPurge (_, ttl) (s as XS (eq, n, es)) now =
        if List.all (aliveAt ttl now) es then ([], s)
        else
          let val (live, dead) = List.partition (aliveAt ttl now) es
          in (List.rev dead, XS (eq, n - List.length dead, live)) end
    | sPurge (cfg as (_, _)) (s as TS {byExp, ...}) now =
        (case tPrefix (fn (x, _) => x < now) byExp of
             [] => ([], s)
           | dead =>
               (LruUtil.sort bySeq dead,
                List.foldl (fn (e, s) => sDelete cfg s e) s dead))

  (* Drop the `k` most evictable entries, 0 < k <= size. *)
  fun sDrop (policy, _) (s as XS (eq, n, es)) k =
        (case List.drop (sOrdered policy s, k - 1) of
             last :: _ =>
               XS (eq, n - k,
                   List.filter (fn x => evictsBefore policy (last, x)) es)
           | [] => s)
    | sDrop (cfg as (policy, _)) s k =
        let
          fun go (s, 0) = s
            | go (s, i) =
                (case sVictim policy s of
                     SOME v => go (sDelete cfg s v, i - 1)
                   | NONE => s)
        in
          go (s, k)
        end

  type ('k, 'v) cache =
    {capacity : int,
     policy   : policy,
     ttl      : int option,
     sliding  : bool,
     tick     : int,
     store    : ('k, 'v) store}

  fun mk (capacity, policy, ttl, sliding, tick, store) : ('k, 'v) cache =
    {capacity = capacity, policy = policy, ttl = ttl, sliding = sliding,
     tick = tick, store = store}

  fun withStore ({capacity, policy, ttl, sliding, tick, store = _}
                 : ('k, 'v) cache, store) =
    mk (capacity, policy, ttl, sliding, tick, store)

  (* The next tick, with the store to use it with. At the limit the entries
     are renumbered 1..n from least to most recently used. *)
  fun nextTick (cfg as (policy, _)) (tick, s) =
    if not (atMax tick) then (tick + 1, s)
    else
      let
        fun renum (_, [], acc) = acc
          | renum (i, e :: es, acc) = renum (i + 1, es, sInsert cfg acc (setSeq (e, i)))
      in
        (sSize s + 1, renum (1, sRecency policy s, sEmpty s))
      end

  (* `now` is NONE for the plain operations. Returns the new cache, the entry
     evicted to make room (if any) and the entries that had expired. *)
  fun putWith (c : ('k, 'v) cache) now life k v =
    let
      val {capacity, policy, ttl, sliding, tick, store} = c
      val cfg = (policy, ttl)
    in
      if capacity = 0 then (c, NONE, [])
      else
        let
          val (expired, s) =
            case now of
                NONE => ([], store)
              | SOME t => sPurge cfg store t
          val (tick', s) = nextTick cfg (tick, s)
          val (freq', s, evicted) =
            case sFind s k of
                SOME e => (bumpFreq (#freq e), sDelete cfg s e, NONE)
              | NONE =>
                  if sSize s < capacity then (1, s, NONE)
                  else
                    (case sVictim policy s of
                         SOME v => (1, sDelete cfg s v, SOME v)
                       | NONE => (1, s, NONE))
          val e = {key = k, value = v, seq = tick', freq = freq',
                   stamp = now, life = life}
        in
          (mk (capacity, policy, ttl, sliding, tick', sInsert cfg s e),
           evicted, expired)
        end
    end

  fun getWith (c : ('k, 'v) cache) now k =
    let
      val {capacity, policy, ttl, sliding, tick, store} = c
      val cfg = (policy, ttl)
      val s =
        case now of
            NONE => store
          | SOME t => #2 (sPurge cfg store t)
      val (tick', s) = nextTick cfg (tick, s)
    in
      case sFind s k of
          SOME e =>
            let
              (* sliding expiration: a timed hit on a stamped entry restarts
                 its window *)
              val stamp' =
                case (sliding, now, #stamp e) of
                    (true, SOME _, SOME _) => now
                  | _ => #stamp e
              val touched =
                {key = #key e, value = #value e, seq = tick',
                 freq = bumpFreq (#freq e), stamp = stamp', life = #life e}
            in
              (SOME (#value e),
               mk (capacity, policy, ttl, sliding, tick',
                    sInsert cfg (sDelete cfg s e) touched))
            end
        | NONE => (NONE, mk (capacity, policy, ttl, sliding, tick', s))
    end

  (* ---- constructors ---- *)

  fun new (capacity, policy, ttl, sliding, store) =
    if capacity < 0 orelse (case ttl of SOME t => t < 0 | NONE => false)
    then raise Domain
    else mk (capacity, policy, ttl, sliding, 0, store)

  fun makeWith {capacity, policy, ttl, sliding, eq} =
    new (capacity, policy, ttl, sliding, XS (eq, 0, []))

  fun makeOrdWith {capacity, policy, ttl, sliding, compare} =
    new (capacity, policy, ttl, sliding,
         TS {cmp = compare, n = 0, byKey = E, byRank = E, byExp = E})

  fun make {capacity, policy, eq} =
    new (capacity, policy, NONE, false, XS (eq, 0, []))

  fun makeTtl {capacity, policy, ttl, eq} =
    new (capacity, policy, SOME ttl, false, XS (eq, 0, []))

  fun makeOrd {capacity, policy, ttl, compare} =
    makeOrdWith {capacity = capacity, policy = policy, ttl = ttl,
                 sliding = false, compare = compare}

  (* ---- put and get ---- *)

  fun put c k v = #1 (putWith c NONE NONE k v)
  fun get c k = getWith c NONE k
  fun putAt c now k v = #1 (putWith c (SOME now) NONE k v)
  fun getAt c now k = getWith c (SOME now) k

  fun putAtTtl c now ttl k v =
    if ttl < 0 then raise Domain
    else #1 (putWith c (SOME now) (SOME ttl) k v)

  fun putEvict c k v =
    let val (c', evicted, _) = putWith c NONE NONE k v
    in (c', Option.map kv evicted) end

  fun putAtEvict c now k v =
    let val (c', evicted, expired) = putWith c (SOME now) NONE k v
    in (c', {evicted = Option.map kv evicted, expired = List.map kv expired})
    end

  fun getOrCompute c k f =
    case get c k of
        (SOME v, c') => (v, c')
      | (NONE, c') => let val v = f k in (v, put c' k v) end

  fun getOrComputeAt c now k f =
    case getAt c now k of
        (SOME v, c') => (v, c')
      | (NONE, c') => let val v = f k in (v, putAt c' now k v) end

  (* ---- inspection ---- *)

  fun capacity (c : ('k, 'v) cache) = #capacity c
  fun size (c : ('k, 'v) cache) = sSize (#store c)
  fun isEmpty c = size c = 0

  fun find (c : ('k, 'v) cache) k = sFind (#store c) k

  fun peek c k = Option.map #value (find c k)

  fun peekAt c now k =
    case find c k of
        SOME e => if aliveAt (#ttl c) now e then SOME (#value e) else NONE
      | NONE => NONE

  fun contains c k = Option.isSome (find c k)

  fun ordered (c : ('k, 'v) cache) = sOrdered (#policy c) (#store c)

  fun toList c = List.map kv (ordered c)
  fun keys c = List.map #key (ordered c)

  fun fold f b ({policy, store, ...} : ('k, 'v) cache) =
    let fun step (e : ('k, 'v) ent, acc) = f (#key e, #value e, acc)
    in
      case store of
          TS {byRank, ...} => tFold step b byRank
        | XS _ => List.foldl step b (sOrdered policy store)
    end

  fun victim (c : ('k, 'v) cache) =
    Option.map kv (sVictim (#policy c) (#store c))

  fun toListAt c now =
    List.map kv (List.filter (aliveAt (#ttl c) now) (ordered c))

  fun sizeAt ({ttl, store, ...} : ('k, 'v) cache) now =
    case store of
        XS (_, _, es) =>
          List.foldl (fn (e, n) => if aliveAt ttl now e then n + 1 else n) 0 es
      | TS {n, byExp, ...} =>
          n - List.length (tPrefix (fn (x, _) => x < now) byExp)

  fun ttlRemaining c now k =
    case find c k of
        NONE => NONE
      | SOME e =>
          (case (#stamp e, effTtl (#ttl c) e) of
               (SOME w, SOME t) => LruUtil.ticksLeft (w, t, now)
             | _ => NONE)

  (* ---- removal ---- *)

  fun delete (c : ('k, 'v) cache, e) =
    withStore (c, sDelete (#policy c, #ttl c) (#store c) e)

  fun remove c k =
    case find c k of SOME e => delete (c, e) | NONE => c

  fun clear (c : ('k, 'v) cache) = withStore (c, sEmpty (#store c))

  fun popVictim (c : ('k, 'v) cache) =
    case sVictim (#policy c) (#store c) of
        NONE => NONE
      | SOME e => SOME (kv e, delete (c, e))

  fun purgeExpired (c : ('k, 'v) cache) now =
    case sPurge (#policy c, #ttl c) (#store c) now of
        ([], _) => (c, 0)
      | (dead, s) => (withStore (c, s), List.length dead)

  fun resize ({capacity = _, policy, ttl, sliding, tick, store}
              : ('k, 'v) cache) n =
    if n < 0 then raise Domain
    else
      let val extra = sSize store - n
      in
        mk (n, policy, ttl, sliding, tick,
            if extra > 0 then sDrop (policy, ttl) store extra else store)
      end
end

structure LruExt = LruExtFn (structure Base = Lru val maxCount = Int.maxInt)
