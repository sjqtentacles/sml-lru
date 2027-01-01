# sml-lru

[![CI](https://github.com/sjqtentacles/sml-lru/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-lru/actions/workflows/ci.yml)

Bounded caches for Standard ML with pluggable eviction policies (**LRU** and
**LFU**) and an optional **time-to-live**.

`sml-lru` is pure and functional: a cache is an immutable value, and every
operation returns a new cache. There is no wall clock — time is a logical
*tick* supplied by the caller, so behaviour is fully deterministic and
reproducible. No FFI, no threads, no mutation. Just the Basis library.

Verified to produce byte-for-byte identical output on **MLton** and
**Poly/ML**.

## At a glance

```sml
val c = Lru.make {capacity = 2, policy = Lru.LRU, eq = (op =)}
val c = Lru.put c "a" 1
val c = Lru.put c "b" 2
val (v, c) = Lru.get c "a"     (* SOME 1; "a" is now most-recently-used *)
val c = Lru.put c "c" 3        (* over capacity -> evicts "b" (LRU) *)
val keys = List.map #1 (Lru.toList c)   (* ["a", "c"] in eviction order *)
```

## API

```sml
structure Lru : sig
  datatype policy = LRU | LFU

  type ('k, 'v) cache

  val make    : {capacity : int, policy : policy, eq : 'k * 'k -> bool}
                -> ('k, 'v) cache
  val makeTtl : {capacity : int, policy : policy, ttl : int,
                 eq : 'k * 'k -> bool}
                -> ('k, 'v) cache

  val put : ('k, 'v) cache -> 'k -> 'v -> ('k, 'v) cache
  val get : ('k, 'v) cache -> 'k -> 'v option * ('k, 'v) cache

  val putAt : ('k, 'v) cache -> int -> 'k -> 'v -> ('k, 'v) cache
  val getAt : ('k, 'v) cache -> int -> 'k -> 'v option * ('k, 'v) cache

  val size   : ('k, 'v) cache -> int
  val toList : ('k, 'v) cache -> ('k * 'v) list   (* most-evictable first *)

  (* looking without touching *)
  val capacity : ('k, 'v) cache -> int
  val isEmpty  : ('k, 'v) cache -> bool
  val peek     : ('k, 'v) cache -> 'k -> 'v option
  val peekAt   : ('k, 'v) cache -> int -> 'k -> 'v option
  val contains : ('k, 'v) cache -> 'k -> bool
  val victim   : ('k, 'v) cache -> ('k * 'v) option
  val keys     : ('k, 'v) cache -> 'k list
  val fold     : ('k * 'v * 'b -> 'b) -> 'b -> ('k, 'v) cache -> 'b

  (* removing and resizing *)
  val remove    : ('k, 'v) cache -> 'k -> ('k, 'v) cache
  val clear     : ('k, 'v) cache -> ('k, 'v) cache
  val resize    : ('k, 'v) cache -> int -> ('k, 'v) cache
  val popVictim : ('k, 'v) cache -> (('k * 'v) * ('k, 'v) cache) option

  (* puts that say what they dropped *)
  val putEvict   : ('k, 'v) cache -> 'k -> 'v
                   -> ('k, 'v) cache * ('k * 'v) option
  val putAtEvict : ('k, 'v) cache -> int -> 'k -> 'v
                   -> ('k, 'v) cache
                      * {evicted : ('k * 'v) option, expired : ('k * 'v) list}

  val getOrCompute   : ('k, 'v) cache -> 'k -> ('k -> 'v) -> 'v * ('k, 'v) cache
  val getOrComputeAt : ('k, 'v) cache -> int -> 'k -> ('k -> 'v)
                       -> 'v * ('k, 'v) cache

  (* more TTL *)
  val purgeExpired : ('k, 'v) cache -> int -> ('k, 'v) cache * int
  val ttlRemaining : ('k, 'v) cache -> int -> 'k -> int option
  val sizeAt       : ('k, 'v) cache -> int -> int
  val toListAt     : ('k, 'v) cache -> int -> ('k * 'v) list
end
```

structure LruExt : sig
  (* every item of Lru, by the same name, over a cache type of its own
     (the type `policy` is the one of Lru), and *)
  val makeWith    : {capacity : int, policy : policy, ttl : int option,
                     sliding : bool, eq : 'k * 'k -> bool} -> ('k, 'v) cache
  val makeOrd     : {capacity : int, policy : policy, ttl : int option,
                     compare : 'k * 'k -> order} -> ('k, 'v) cache
  val makeOrdWith : {capacity : int, policy : policy, ttl : int option,
                     sliding : bool, compare : 'k * 'k -> order}
                    -> ('k, 'v) cache
  val putAtTtl    : ('k, 'v) cache -> int -> int -> 'k -> 'v -> ('k, 'v) cache
end
```

`lru.sig` documents each one (signatures `LRU` and `LRU_EXT`). The structures
are `LruFn` and `LruExtFn` applied to `maxCount = Int.maxInt`; that functor
parameter only limits the internal counters and exists for the tests.

### Semantics

- **`get` returns a new cache.** A lookup updates recency (for LRU) and
  frequency (for LFU), so it threads an updated cache back to the caller
  alongside the `'v option` result.
- **Eviction happens on insert.** When `put` adds a *new* key to a full cache,
  one existing entry is evicted first, chosen by the policy:
  - `LRU` evicts the least-recently-used entry.
  - `LFU` evicts the least-frequently-used entry, breaking ties by least
    recently used.
  Overwriting an existing key never evicts.
- **`toList` is in eviction order, most-evictable first** — least-recently-used
  first for LRU, lowest-frequency first (ties least-recently-used) for LFU.
- **TTL is logical.** `putAt c now k v` stamps the entry's last-write time as
  `now`. `getAt c now k` drops every entry whose age (`now - lastWrite`)
  exceeds the cache's `ttl` before looking up, so an expired entry reads as a
  miss and is purged. Reads do not extend the window; a fresh write resets it.
  `put`/`get` are simply the no-TTL case: an entry written by `put` never
  expires, and `get` expires nothing.
- **Limits.** A cache of capacity 0 stores nothing. `make`/`makeTtl` raise
  `Domain` on a negative capacity or ttl.
- **`putAt` purges too.** Like `getAt` it first drops the entries expired at
  `now`, so an expired entry never costs a live one its place, and a key
  rewritten after it expired starts again at frequency 1.
- **What has no `now` cannot see expiry.** `size`, `toList`, `keys`, `fold`,
  `peek`, `contains`, `victim` and `isEmpty` count expired entries that no
  operation has purged yet. `sizeAt`, `toListAt` and `peekAt` take a tick and
  leave them out; `purgeExpired` drops them and says how many.
- **Looking does not touch.** `peek`, `peekAt`, `contains`, `victim`, `keys`
  and `fold` change neither recency nor frequency.
- **Per-entry ttl.** `putAtTtl c now ttl k v` gives one entry its own ttl, on
  any `LruExt` cache (with or without a cache-wide ttl). The next `putAt` of that key
  goes back to the cache-wide ttl; a `put` makes it permanent.
- **Sliding expiration.** With `sliding = true` (`LruExt.makeWith`,
  `LruExt.makeOrdWith`) a `getAt` hit moves the entry's write tick to `now`, so
  it expires `ttl` ticks after its last timed access. The tick moves to `now`
  even if `now` is earlier than the write, which shortens the entry's life. The
  other constructors do not slide.
- **LFU has no aging.** A key that was once used often is never evicted
  while less-used keys are present, and new keys compete for the remaining
  slots.
- **Ticks are `int`.** Ticks further apart than `int` can express are
  compared correctly. `ttlRemaining` stops at 2147483647 (2^31 - 1) on every
  compiler, whatever the size of its `int`.

### `Lru` or `LruExt`

`Lru` needs only an equality on keys and keeps the entries in a list: every
operation is linear in the number of entries (`toList` is quadratic, and under
LFU `keys`, `fold`, `toListAt` and `resize` are n log n). That suits small
caches.

`LruExt` has the same operations, gives the same results, and adds what needs
more state per cache: sliding expiration, per-entry ttls and, for keys with an
order, balanced (AVL) trees. With `makeOrd` and `makeOrdWith`, `put`, `get`,
`peek`, `remove`, `victim` and `popVictim` are O(log n), `size` is O(1),
`toList`, `keys` and `fold` are O(n), and purging costs O(log n) per expired
entry. Use them for large caches. `LruExt.make`, `makeTtl` and `makeWith` take
an `eq` and keep a list, with O(1) `size` and a `toList` that is linear (LRU)
or n log n (LFU).

The two cache types are different, so a program picks one structure per cache;
changing `Lru` to `LruExt` in a program that builds its caches with `make` or
`makeTtl` changes no result. The test suite runs both against one reference
model.

```sml
val c = LruExt.makeOrd {capacity = 50000, policy = Lru.LRU, ttl = SOME 300,
                        compare = String.compare}
val c = LruExt.putAt c 0 "a.example" 1
val c = LruExt.putAtTtl c 0 30 "b.example" 2   (* this entry: ttl 30 *)
val r = LruExt.ttlRemaining c 10 "b.example"   (* SOME 20 *)
val (c, n) = LruExt.purgeExpired c 100         (* n = 1: "b.example" *)
val (c, ev) = LruExt.putEvict c "c.example" 3  (* ev = NONE: there was room *)
```

On MLton the cost of `put` and `get` on very small caches depends on the whole
program: with more calls of them in the source MLton inlines less, and a cache
of one to four entries can take 10 to 20% more time and allocate up to 30%
more. That was so in the first release too. The newer operations of `Lru` keep
away from the code of `put` and `putAt`, so that using them does not raise what
those allocate; the time can still move by about as much as with a few more
calls of `get`.

### TTL example

```sml
val c = Lru.makeTtl {capacity = 4, policy = Lru.LRU, ttl = 10, eq = (op =)}
val c = Lru.putAt c 0 "x" 42
val (a, c) = Lru.getAt c 5  "x"   (* SOME 42 — age 5 <= 10 *)
val (b, c) = Lru.getAt c 20 "x"   (* NONE    — age 20 > 10, expired + purged *)
```

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both
make example     # build + run the demo
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-lru
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-lru/lru.mlb` from your own `.mlb`
(MLton / MLKit), or feed `sources.mlb` to `tools/polybuild` (Poly/ML).

## Layout

```
sml.pkg                                       smlpkg manifest
Makefile                                      MLton + Poly/ML targets
.github/workflows/ci.yml                      CI: MLton + Poly/ML
lib/github.com/sjqtentacles/sml-lru/
  lru.sig/.sml   Lru: bounded LRU/LFU cache (+ TTL); LruExt: the same, extended
  sources.mlb    ordered source list
  lru.mlb        public basis
examples/
  demo.sml       LRU + LFU + TTL eviction demo, then the newer operations
  sources.mlb
test/
  harness.sml    shared assertion harness
  test.sml       eviction + TTL suite (40 checks)
  model.sml      reference model of the whole API + side-by-side driver
  test_more.sml  newer operations, model properties, large caches (451 checks)
  entry.sml / main.sml
tools/polybuild  Poly/ML build wrapper
```

## Tests

491 deterministic checks. The first 40 cover LRU eviction order, LFU eviction
by frequency, the capacity invariant across a sequence of operations, `toList`
ordering, and TTL expiry. The rest cover every newer operation on `Lru` and on
each kind of `LruExt` cache, and compare the library with a reference model
(an unordered list scanned and sorted for every answer) over random operation
sequences: LRU and LFU, capacities 0 to 9, with and without ttl and sliding
expiration, ticks that never go back and ticks that jump, and the internal
counters limited to 8 so that renumbering happens constantly. The tree form is
also run at 100,000 entries, with a bound on key comparisons per `put`. Run
`make all-tests` to verify identical output under both compilers.

## License

MIT. See [LICENSE](LICENSE).
