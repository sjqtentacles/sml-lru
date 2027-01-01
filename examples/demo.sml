(* sml-lru demo: shows LRU eviction, LFU eviction, and TTL expiry, threading
   the immutable cache through each step and printing the result. Keys are
   strings; values are ints. *)

val intEq : string * string -> bool = (op =)

fun showOpt NONE = "miss"
  | showOpt (SOME v) = "hit " ^ Int.toString v

fun showCache c =
  "{" ^ String.concatWith ", "
          (List.map (fn (k, v) => k ^ "=" ^ Int.toString v) (Lru.toList c)) ^ "}"

fun line s = print (s ^ "\n")

(* ---- LRU: least-recently-used is evicted first ---- *)
val () = line "== LRU (capacity 2) =="
val c = Lru.make {capacity = 2, policy = Lru.LRU, eq = intEq}
val c = Lru.put c "a" 1
val c = Lru.put c "b" 2
val () = line ("put a, put b              -> " ^ showCache c)
val (_, c) = Lru.get c "a"
val () = line ("get a (a now most-recent) -> " ^ showCache c)
val c = Lru.put c "c" 3
val () = line ("put c (evicts b)          -> " ^ showCache c)
val (b, _) = Lru.get c "b"
val () = line ("lookup b                  -> " ^ showOpt b)

(* ---- LFU: least-frequently-used is evicted first ---- *)
val () = line "\n== LFU (capacity 2) =="
val c = Lru.make {capacity = 2, policy = Lru.LFU, eq = intEq}
val c = Lru.put c "a" 1
val c = Lru.put c "b" 2
val (_, c) = Lru.get c "a"
val (_, c) = Lru.get c "a"
val (_, c) = Lru.get c "b"
val () = line ("put a,b; get a x2, get b  -> " ^ showCache c)
val c = Lru.put c "c" 3
val () = line ("put c (evicts b, low freq)-> " ^ showCache c)
val (b, _) = Lru.get c "b"
val () = line ("lookup b                  -> " ^ showOpt b)

(* ---- TTL: entries expire ttl ticks after their last write ---- *)
val () = line "\n== TTL (ttl 10, logical ticks) =="
val c = Lru.makeTtl {capacity = 4, policy = Lru.LRU, ttl = 10, eq = intEq}
val c = Lru.putAt c 0 "x" 42
val () = line "putAt tick 0: x=42"
val (v5, c) = Lru.getAt c 5 "x"
val () = line ("getAt tick 5              -> " ^ showOpt v5)
val (v20, c) = Lru.getAt c 20 "x"
val () = line ("getAt tick 20 (expired)   -> " ^ showOpt v20)
val () = line ("size after expiry         -> " ^ Int.toString (Lru.size c))

(* ---- the newer operations ---- *)
fun showPair (k, v) = k ^ "=" ^ Int.toString v
fun showPairOpt NONE = "none"
  | showPairOpt (SOME kv) = showPair kv
fun showIntOpt NONE = "none"
  | showIntOpt (SOME n) = Int.toString n

val () = line "\n== peek, remove, putEvict, resize (LRU, capacity 3) =="
val c = Lru.make {capacity = 3, policy = Lru.LRU, eq = intEq}
val c = Lru.put (Lru.put (Lru.put c "a" 1) "b" 2) "c" 3
val () = line ("peek a (order untouched)  -> " ^ showOpt (Lru.peek c "a")
               ^ ", victim " ^ showPairOpt (Lru.victim c))
val (c, ev) = Lru.putEvict c "d" 4
val () = line ("putEvict d                -> evicted " ^ showPairOpt ev
               ^ ", now " ^ showCache c)
val c = Lru.remove c "c"
val () = line ("remove c                  -> " ^ showCache c)
val c = Lru.resize c 1
val () = line ("resize to 1               -> " ^ showCache c
               ^ ", capacity " ^ Int.toString (Lru.capacity c))
val (v, c) = Lru.getOrCompute c "e" (fn k => String.size k + 40)
val () = line ("getOrCompute e            -> " ^ Int.toString v ^ ", now " ^ showCache c)

val () = line "\n== ordered keys, per-entry ttl, sliding (LruExt, ttl 10) =="
fun showExt c =
  "{" ^ String.concatWith ", " (List.map showPair (LruExt.toList c)) ^ "}"
val c = LruExt.makeOrdWith {capacity = 4, policy = Lru.LRU, ttl = SOME 10,
                            sliding = true, compare = String.compare}
val c = LruExt.putAt c 0 "x" 1
val c = LruExt.putAtTtl c 0 3 "y" 2
val () = line ("tick 2: ttlRemaining x, y -> " ^ showIntOpt (LruExt.ttlRemaining c 2 "x")
               ^ ", " ^ showIntOpt (LruExt.ttlRemaining c 2 "y"))
val (_, c) = LruExt.getAt c 8 "x"
val () = line ("getAt x at tick 8 slides  -> ttlRemaining x at 8 = "
               ^ showIntOpt (LruExt.ttlRemaining c 8 "x"))
val c = LruExt.putAt c 9 "z" 3
val () = line ("putAt z at 9 (y expired)  -> " ^ showExt c)
val () = line ("sizeAt 18, 19, 20         -> "
               ^ String.concatWith ", " (List.map (Int.toString o LruExt.sizeAt c) [18, 19, 20]))
val (c, {evicted, expired}) = LruExt.putAtEvict c 19 "w" 4
val () = line ("putAtEvict w at 19        -> expired ["
               ^ String.concatWith ", " (List.map showPair expired)
               ^ "], evicted " ^ showPairOpt evicted)
val (c, n) = LruExt.purgeExpired c 40
val () = line ("purgeExpired at 40        -> dropped " ^ Int.toString n
               ^ ", size " ^ Int.toString (LruExt.size c))
