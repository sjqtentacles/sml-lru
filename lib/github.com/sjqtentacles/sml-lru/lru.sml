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
end

structure Lru = LruFn (val maxCount = Int.maxInt)
