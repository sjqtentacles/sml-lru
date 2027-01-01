(* lru.sig

   Bounded caches with a pluggable eviction policy (LRU or LFU) and an
   optional time-to-live. Everything is pure: a cache is an immutable value,
   and the mutating operations (put, get, and their *At variants) return a new
   cache. `get` updates recency/frequency bookkeeping, so it too returns a new
   cache alongside the looked-up value.

   There is no wall clock. Time is a logical "tick" supplied by the caller via
   the *At operations; a TTL cache expires an entry once `now - lastWrite`
   exceeds its ttl. The plain put/get operations behave as a cache with no
   expiry. *)

signature LRU =
sig
  (* Eviction policy:
       LRU - evict the least-recently-used entry
       LFU - evict the least-frequently-used entry (ties broken least-recently
             used). *)
  datatype policy = LRU | LFU

  type ('k, 'v) cache

  (* A cache holding at most `capacity` entries, using `policy` for eviction
     and `eq` to compare keys. No TTL: entries never expire. A cache of
     capacity 0 stores nothing; a negative capacity raises Domain. *)
  val make : {capacity : int, policy : policy, eq : 'k * 'k -> bool}
             -> ('k, 'v) cache

  (* Like `make`, but entries expire `ttl` ticks after their last write. A
     negative ttl raises Domain. *)
  val makeTtl : {capacity : int, policy : policy, ttl : int,
                 eq : 'k * 'k -> bool}
                -> ('k, 'v) cache

  (* Insert or overwrite key->value, returning the updated cache. If the cache
     is at capacity and the key is new, one existing entry is evicted first
     (per the policy). A write counts as an access for LFU. On a TTL cache an
     entry written by `put` never expires (use `putAt` to give it a tick), and
     neither `put` nor `get` purges anything. *)
  val put : ('k, 'v) cache -> 'k -> 'v -> ('k, 'v) cache

  (* Look up a key. Returns the value (if present and not expired) together
     with a new cache reflecting the access (updated recency/frequency). *)
  val get : ('k, 'v) cache -> 'k -> 'v option * ('k, 'v) cache

  (* TTL-aware variants. `now` is the current logical tick. `putAt` stamps the
     entry's last-write time as `now`; `getAt` first drops every entry whose
     age (`now - lastWrite`) exceeds the cache's ttl, then performs the lookup.
     `putAt` also drops the expired entries first, so an expired entry is
     never counted against the capacity and a key rewritten after it expired
     starts again at frequency 1. For a cache with no ttl these behave exactly
     like put/get: `now` is ignored. *)
  val putAt : ('k, 'v) cache -> int -> 'k -> 'v -> ('k, 'v) cache
  val getAt : ('k, 'v) cache -> int -> 'k -> 'v option * ('k, 'v) cache

  (* Number of entries currently stored. *)
  val size : ('k, 'v) cache -> int

  (* Entries in eviction order, most-evictable first: for LRU that is
     least-recently-used first; for LFU it is lowest-frequency first, ties
     broken least-recently-used. TTL is not consulted here (no `now` is
     supplied), so entries are listed as currently stored. *)
  val toList : ('k, 'v) cache -> ('k * 'v) list

  (* ------------------------------------------------------------------
     Added after the first release. Everything above keeps its meaning.

     Entries are kept in a list and keys compared with `eq`, so every
     operation is linear in the number of entries, except that `toList` is
     quadratic and, under LFU, `keys`, `fold`, `toListAt` and `resize` sort
     (n log n). For large caches see `LRU_EXT` below.

     `size`, `toList`, `keys`, `fold`, `contains`, `peek`, `victim` and
     `isEmpty` take no `now`, so they see expired entries that no operation
     has purged yet; the *At forms do not.
     ------------------------------------------------------------------ *)

  (* The capacity the cache was built with (or last resized to). *)
  val capacity : ('k, 'v) cache -> int

  val isEmpty : ('k, 'v) cache -> bool

  (* Look without touching: no recency or frequency update, nothing purged.
     `peek` ignores expiry; `peekAt` gives NONE for an entry expired at `now`. *)
  val peek   : ('k, 'v) cache -> 'k -> 'v option
  val peekAt : ('k, 'v) cache -> int -> 'k -> 'v option

  (* Is the key stored (expired or not)? Same as isSome o peek. *)
  val contains : ('k, 'v) cache -> 'k -> bool

  (* Drop one key; the cache is returned unchanged if it is absent. The other
     entries keep their recency and frequency. *)
  val remove : ('k, 'v) cache -> 'k -> ('k, 'v) cache

  (* Drop every entry; capacity, policy and ttl stay. *)
  val clear : ('k, 'v) cache -> ('k, 'v) cache

  (* Change the capacity, evicting the most evictable entries (as `toList`
     orders them) until the rest fit. Raises Domain on a negative capacity. *)
  val resize : ('k, 'v) cache -> int -> ('k, 'v) cache

  (* `put`, also reporting the entry evicted to make room, if any. Overwriting
     a key evicts nothing, and the overwritten value is not reported. On a
     cache of capacity 0 nothing is stored and nothing reported. *)
  val putEvict : ('k, 'v) cache -> 'k -> 'v
                 -> ('k, 'v) cache * ('k * 'v) option

  (* `putAt`, also reporting the entry evicted to make room and the entries
     dropped because they had expired at `now`, least recently used first. *)
  val putAtEvict : ('k, 'v) cache -> int -> 'k -> 'v
                   -> ('k, 'v) cache
                      * {evicted : ('k * 'v) option, expired : ('k * 'v) list}

  (* The entry the policy would evict next (the head of `toList`), and the
     same with that entry removed. NONE for an empty cache. *)
  val victim    : ('k, 'v) cache -> ('k * 'v) option
  val popVictim : ('k, 'v) cache -> (('k * 'v) * ('k, 'v) cache) option

  (* Keys, and a fold over (key, value, accumulator), both in `toList` order. *)
  val keys : ('k, 'v) cache -> 'k list
  val fold : ('k * 'v * 'b -> 'b) -> 'b -> ('k, 'v) cache -> 'b

  (* `get`; on a miss, compute the value with the function, store it with
     `put` and return it. The *At form uses `getAt` and `putAt`. If the
     function raises, the exception passes through and no cache is returned. *)
  val getOrCompute   : ('k, 'v) cache -> 'k -> ('k -> 'v)
                       -> 'v * ('k, 'v) cache
  val getOrComputeAt : ('k, 'v) cache -> int -> 'k -> ('k -> 'v)
                       -> 'v * ('k, 'v) cache

  (* Drop the entries expired at `now`; also gives how many were dropped.
     Recency and frequency of the rest are untouched. *)
  val purgeExpired : ('k, 'v) cache -> int -> ('k, 'v) cache * int

  (* Ticks left before the entry expires: SOME 0 on its last live tick. NONE
     if the key is absent, already expired at `now`, or never expires. The
     answer stops at 2147483647 (2^31 - 1), on every compiler. *)
  val ttlRemaining : ('k, 'v) cache -> int -> 'k -> int option

  (* `size` and `toList` counting only the entries alive at `now`. Nothing is
     purged. *)
  val sizeAt   : ('k, 'v) cache -> int -> int
  val toListAt : ('k, 'v) cache -> int -> ('k * 'v) list
end

(* The extended cache. It has every operation of LRU, with the same results,
   over a type of its own, and adds sliding expiration, per-entry ttls and
   trees for keys with an order; the additions need state that the cache of
   LRU does not carry. The two cache types are different, but `Lru` and
   `LruExt` share the type `policy`.

   Cost. A cache built by `make`, `makeTtl` or `makeWith` keeps its entries in
   a list, as in LRU: operations are linear, except that `size` is O(1) and,
   under LFU, `toList`, `keys`, `fold`, `toListAt` and `resize` sort
   (n log n). A cache built by `makeOrd` or `makeOrdWith` keeps them in
   balanced trees: put, get, peek, remove, victim and popVictim are O(log n),
   size is O(1), toList, keys and fold are O(n), and purging costs O(log n)
   per expired entry. *)
signature LRU_EXT =
sig
  include LRU

  (* The general constructor for keys with only an equality. `ttl = NONE`
     means no cache-wide ttl. With `sliding = true` a `getAt` hit on an entry
     that carries a write tick moves that tick to `now`, so the entry expires
     `ttl` ticks after its last timed access rather than its last write
     (entries written by plain `put` stay permanent, and plain `get` moves
     nothing). The tick moves to `now` even when `now` is the earlier of the
     two: a `getAt` with a tick that went back shortens the entry's life.
     `makeWith {ttl = NONE, sliding = false, ...}` behaves as `make`
     and `{ttl = SOME t, sliding = false, ...}` as `makeTtl`. Raises Domain on
     a negative capacity or ttl. *)
  val makeWith : {capacity : int, policy : policy, ttl : int option,
                  sliding : bool, eq : 'k * 'k -> bool}
                 -> ('k, 'v) cache

  (* The same cache for keys with a total order: logarithmic operations (see
     "Cost" above). Two keys are the same key when `compare` says EQUAL.
     `makeOrd` has no sliding expiration; `makeOrdWith` lets you choose. Both
     raise Domain on a negative capacity or ttl. *)
  val makeOrd : {capacity : int, policy : policy, ttl : int option,
                 compare : 'k * 'k -> order}
                -> ('k, 'v) cache
  val makeOrdWith : {capacity : int, policy : policy, ttl : int option,
                     sliding : bool, compare : 'k * 'k -> order}
                    -> ('k, 'v) cache

  (* `putAtTtl c now ttl k v` is `putAt c now k v` with this entry's own ttl,
     which replaces the cache-wide one for this entry until the key is written
     again (a later `putAt` goes back to the cache-wide ttl, a later `put`
     makes the entry permanent). It also works on a cache with no ttl: only
     the entries written this way expire. Raises Domain on a negative ttl. *)
  val putAtTtl : ('k, 'v) cache -> int -> int -> 'k -> 'v -> ('k, 'v) cache
end
