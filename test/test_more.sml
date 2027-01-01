(* Tests for the operations added after the first release, and for behaviour
   of the original eight that the first suite left uncovered.

   The groups in LruOpsTests run on every kind of cache: `Lru`, and `LruExt`
   built by make/makeTtl, by makeWith (list, keys with equality) and by
   makeOrdWith (balanced trees, ordered keys). LruExtTests has the groups for
   what only `LruExt` offers. *)

functor LruOpsTests (structure C : LRU
                     val name : string
                     val mk : {capacity : int, policy : C.policy,
                               ttl : int option, sliding : bool}
                              -> (int, int) C.cache) =
struct
  open Harness
  structure Lru = C

  fun putAll c ks = List.foldl (fn (k, c) => Lru.put c k (k * 10)) c ks
  fun getAll c ks = List.foldl (fn (k, c) => #2 (Lru.get c k)) c ks
  fun keys c = List.map #1 (Lru.toList c)
  fun domain f = (ignore (f ()); false) handle Domain => true | _ => false

  (* One group per new operation. *)
  fun api () =
    let
      val () = section ("new operations (" ^ name ^ ")")
      fun lru n = mk {capacity = n, policy = Lru.LRU, ttl = NONE, sliding = false}
      fun lfu n = mk {capacity = n, policy = Lru.LFU, ttl = NONE, sliding = false}
      fun ttl (n, t) = mk {capacity = n, policy = Lru.LRU, ttl = SOME t, sliding = false}

      (* capacity, isEmpty *)
      val c = lru 3
      val () = checkInt "capacity" (3, Lru.capacity c)
      val () = checkBool "isEmpty on a new cache" (true, Lru.isEmpty c)
      val c = putAll c [1, 2, 3]
      val () = checkBool "isEmpty after puts" (false, Lru.isEmpty c)

      (* remove *)
      val r = Lru.remove c 2
      val () = checkIntList "remove drops the key" ([1, 3], keys r)
      val () = checkInt "remove lowers the size" (2, Lru.size r)
      val () = checkIntList "remove of an absent key changes nothing"
                 ([1, 2, 3], keys (Lru.remove c 9))
      val () = checkIntList "remove frees a slot, order kept"
                 ([3, 4, 5], keys (putAll r [4, 5]))
      val () = checkBool "removed key misses" (true, #1 (Lru.get r 2) = NONE)

      (* peek, contains *)
      val c = putAll (lru 2) [1, 2]
      val () = checkBool "peek finds the value" (true, Lru.peek c 1 = SOME 10)
      val () = checkBool "peek of an absent key" (true, Lru.peek c 7 = NONE)
      val () = checkIntList "peek does not refresh recency"
                 ([2, 3], keys (Lru.put c 3 30))
      val () = checkIntList "get does (contrast)"
                 ([1, 3], keys (Lru.put (#2 (Lru.get c 1)) 3 30))
      val c = putAll (lfu 2) [1, 2]
      val () = checkIntList "peek does not raise the frequency"
                 ([2, 3],
                  keys (Lru.put (ignore (Lru.peek c 1); ignore (Lru.peek c 1); c) 3 30))
      val () = checkBool "contains" (true, Lru.contains c 2 andalso not (Lru.contains c 3))

      (* peekAt *)
      val c = Lru.putAt (ttl (4, 10)) 0 1 10
      val () = checkBool "peekAt on the last live tick" (true, Lru.peekAt c 10 1 = SOME 10)
      val () = checkBool "peekAt one tick later" (true, Lru.peekAt c 11 1 = NONE)
      val () = checkBool "peek ignores expiry" (true, Lru.peek c 1 = SOME 10)
      val () = checkInt "peekAt purges nothing" (1, Lru.size c)

      (* clear *)
      val c = Lru.clear (Lru.putAt (Lru.putAt (ttl (2, 10)) 0 1 10) 0 2 20)
      val () = checkInt "clear empties" (0, Lru.size c)
      val () = checkInt "clear keeps the capacity" (2, Lru.capacity c)
      val c = Lru.putAt (Lru.putAt (Lru.putAt c 0 1 10) 0 2 20) 0 3 30
      val () = checkIntList "cleared cache still evicts at capacity" ([2, 3], keys c)
      val () = checkBool "cleared cache keeps its ttl" (true, #1 (Lru.getAt c 11 3) = NONE)

      (* resize *)
      val c = #2 (Lru.get (putAll (lru 5) [1, 2, 3, 4, 5]) 1)
      val s = Lru.resize c 2
      val () = checkIntList "resize down keeps the least evictable" ([5, 1], keys s)
      val () = checkInt "resize sets the capacity" (2, Lru.capacity s)
      val () = checkIntList "resized cache evicts at the new capacity"
                 ([1, 6], keys (Lru.put s 6 60))
      val () = checkIntList "resize up keeps everything and makes room"
                 ([2, 3, 4, 5, 1, 6, 7], keys (putAll (Lru.resize c 7) [6, 7]))
      val () = checkIntList "and evicts again once the new capacity is reached"
                 ([3, 4, 5, 1, 6, 7, 8], keys (putAll (Lru.resize c 7) [6, 7, 8]))
      val z = Lru.resize c 0
      val () = checkInt "resize to 0 empties" (0, Lru.size z)
      val () = checkInt "capacity 0 after resize stores nothing" (0, Lru.size (Lru.put z 1 1))
      val () = check "resize to a negative capacity raises Domain"
                 (domain (fn () => Lru.resize c ~1))
      val c = getAll (putAll (lfu 4) [1, 2, 3, 4]) [2, 2, 4, 1, 1]
      (* frequencies: 1 -> 3, 2 -> 3, 3 -> 1, 4 -> 2 *)
      val () = checkIntList "resize under LFU drops the lowest frequencies"
                 ([2, 1], keys (Lru.resize c 2))

      (* putEvict *)
      val c = putAll (lru 2) [1]
      val (c, e) = Lru.putEvict c 2 20
      val () = checkBool "putEvict with room reports nothing" (true, e = NONE)
      val (c1, e) = Lru.putEvict c 1 11
      val () = checkBool "putEvict overwrite reports nothing" (true, e = NONE)
      val () = checkBool "putEvict overwrite stores the value" (true, Lru.peek c1 1 = SOME 11)
      val (c, e) = Lru.putEvict c 3 30
      val () = checkBool "putEvict reports the evicted entry" (true, e = SOME (1, 10))
      val () = checkIntList "putEvict stores like put" ([2, 3], keys c)
      val (z, e) = Lru.putEvict (lru 0) 1 10
      val () = checkBool "putEvict at capacity 0" (true, e = NONE andalso Lru.size z = 0)

      (* putAtEvict *)
      val c = Lru.putAt (Lru.putAt (Lru.putAt (ttl (3, 10)) 0 1 10) 2 2 20) 5 3 30
      val c = #2 (Lru.get c 1)   (* 1 is now the most recently used *)
      val (c, r) = Lru.putAtEvict c 13 4 40
      val () = checkBool "putAtEvict lists the expired, least recent first"
                 (true, #expired r = [(2, 20), (1, 10)])
      val () = checkBool "putAtEvict: purging made room, nothing evicted"
                 (true, #evicted r = NONE)
      val () = checkIntList "putAtEvict result" ([3, 4], keys c)
      val (c, r) = Lru.putAtEvict c 14 5 50
      val (c, r') = Lru.putAtEvict c 14 6 60
      val () = checkBool "putAtEvict evicts a live entry when full"
                 (true, #evicted r = NONE andalso #evicted r' = SOME (3, 30)
                        andalso List.null (#expired r'))
      val () = checkIntList "putAtEvict result when full" ([4, 5, 6], keys c)

      (* victim, popVictim *)
      val c = #2 (Lru.get (putAll (lru 3) [1, 2, 3]) 1)
      val () = checkBool "victim is the head of toList" (true, Lru.victim c = SOME (2, 20))
      val () = checkBool "victim of an empty cache" (true, Lru.victim (lru 3) = NONE)
      fun drain (c, acc) =
        case Lru.popVictim c of
            NONE => List.rev acc
          | SOME ((k, _), c) => drain (c, k :: acc)
      val () = checkIntList "popVictim drains in eviction order" ([2, 3, 1], drain (c, []))
      val c' = getAll (putAll (lfu 3) [1, 2, 3]) [1, 3, 3]
      val () = checkIntList "popVictim under LFU" ([2, 1, 3], drain (c', []))
      val () = checkBool "popVictim of an empty cache" (true, not (isSome (Lru.popVictim (lru 3))))

      (* keys, fold *)
      val () = checkIntList "keys in eviction order" ([2, 3, 1], Lru.keys c)
      val () = checkIntList "fold visits in eviction order"
                 ([2, 20, 3, 30, 1, 10],
                  List.rev (Lru.fold (fn (k, v, acc) => v :: k :: acc) [] c))
      val () = checkInt "fold of an empty cache" (7, Lru.fold (fn (_, _, n) => n + 1) 7 (lru 3))

      (* getOrCompute *)
      val calls = ref 0
      fun f k = (calls := !calls + 1; k * 100)
      val (v, c) = Lru.getOrCompute (lru 2) 4 f
      val () = checkBool "getOrCompute computes on a miss" (true, v = 400 andalso !calls = 1)
      val (v, c) = Lru.getOrCompute c 4 f
      val () = checkBool "getOrCompute does not compute on a hit" (true, v = 400 andalso !calls = 1)
      val () = checkBool "getOrCompute stored the value" (true, Lru.peek c 4 = SOME 400)
      val (_, c) = Lru.getOrComputeAt (ttl (2, 10)) 0 4 f
      val (v, c) = Lru.getOrComputeAt c 10 4 f
      val () = checkBool "getOrComputeAt hits while alive" (true, v = 400 andalso !calls = 2)
      val (v, c) = Lru.getOrComputeAt c 11 4 (fn _ => 5)
      val () = checkBool "getOrComputeAt recomputes once expired" (true, v = 5)
      val () = checkBool "getOrComputeAt stamped the new value"
                 (true, Lru.peekAt c 21 4 = SOME 5 andalso Lru.peekAt c 22 4 = NONE)

      (* purgeExpired *)
      val c = Lru.putAt (Lru.putAt (Lru.putAt (ttl (4, 10)) 0 1 10) 4 2 20) 8 3 30
      val (p, n) = Lru.purgeExpired c 15
      val () = checkBool "purgeExpired counts what it drops" (true, n = 2)
      val () = checkIntList "purgeExpired keeps the live entries" ([3], keys p)
      val (p, n) = Lru.purgeExpired c 10
      val () = checkBool "purgeExpired with nothing expired" (true, n = 0 andalso keys p = [1, 2, 3])
      val (p, _) = Lru.purgeExpired (#2 (Lru.get c 1)) 11
      val () = checkIntList "purgeExpired keeps the order of the rest" ([2, 3], keys p)
      val () = checkBool "purgeExpired on a cache without ttl"
                 (true, #2 (Lru.purgeExpired (putAll (lru 3) [1, 2]) 1000) = 0)

      (* ttlRemaining *)
      val c = Lru.put (Lru.putAt (ttl (4, 10)) 100 1 10) 3 30
      val () = checkBool "ttlRemaining at the write tick" (true, Lru.ttlRemaining c 100 1 = SOME 10)
      val () = checkBool "ttlRemaining on the last live tick" (true, Lru.ttlRemaining c 110 1 = SOME 0)
      val () = checkBool "ttlRemaining once expired" (true, Lru.ttlRemaining c 111 1 = NONE)
      val () = checkBool "ttlRemaining of a permanent entry" (true, Lru.ttlRemaining c 101 3 = NONE)
      val () = checkBool "ttlRemaining of an absent key" (true, Lru.ttlRemaining c 101 9 = NONE)
      val () = checkBool "ttlRemaining before the write tick" (true, Lru.ttlRemaining c 90 1 = SOME 20)

      (* sizeAt, toListAt *)
      val c = Lru.put (Lru.putAt (Lru.putAt (ttl (4, 10)) 0 1 10) 5 2 20) 3 30
      val () = checkIntList "sizeAt counts the live entries"
                 ([3, 3, 2, 1], List.map (Lru.sizeAt c) [0, 10, 11, 16])
      val () = checkIntList "toListAt lists the live entries in order"
                 ([2, 3], List.map #1 (Lru.toListAt c 11))
      val () = checkInt "sizeAt and toListAt purge nothing" (3, Lru.size c)

      (* hostile ticks: nothing may raise, and every compiler gives the same
         answer; 2000000000 is read through a ref *)
      val big = ref 2000000000
      val low = ~ (!big)
      val c = Lru.putAt (Lru.putAt (ttl (4, !big)) (!big) 2 20) low 1 10
      (* 2 was written at 2*10^9 and 1 at -2*10^9, both with ttl 2*10^9; the
         second putAt purges nothing, its tick being the earlier *)
      fun quiet f = (f (); true) handle _ => false
      val () = check "extreme ticks: no exception"
                 (quiet (fn () =>
                    List.app
                      (fn now =>
                         ( ignore (Lru.ttlRemaining c now 1)
                         ; ignore (Lru.ttlRemaining c now 2)
                         ; ignore (Lru.peekAt c now 1)
                         ; ignore (Lru.sizeAt c now)
                         ; ignore (Lru.toListAt c now)
                         ; ignore (Lru.purgeExpired c now)
                         ; ignore (Lru.putAtEvict c now 3 30)
                         ; ignore (Lru.getAt c now 2) ))
                      [low, ~1, 0, 1, !big]))
      fun left (now, k) =
        case Lru.ttlRemaining c now k of NONE => "none" | SOME n => Int.toString n
      val () = checkString "ttlRemaining stops at 2^31 - 1 (true answer 6*10^9)"
                 ("2147483647", left (low, 2))
      val () = checkString "ttlRemaining stops at 2^31 - 1 (true answer 4*10^9)"
                 ("2147483647", left (0, 2))
      val () = checkString "ttlRemaining of exactly 2^31 - 1" ("2147483647", left (!big - 147483647, 2))
      val () = checkString "ttlRemaining of 2^31 - 2" ("2147483646", left (!big - 147483646, 2))
      val () = checkString "ttlRemaining, extreme but small enough" ("2000000000", left (!big, 2))
      val () = checkString "ttlRemaining, extreme last live tick" ("0", left (0, 1))
      val () = checkString "ttlRemaining, extreme and expired" ("none", left (1, 1))
      val () = checkIntList "extreme ticks: expiry is still decided correctly"
                 ([2, 2, 1, 1], List.map (Lru.sizeAt c) [low, 0, 1, !big])

      (* a tick that goes back *)
      val c = #2 (Lru.getAt (Lru.putAt (ttl (4, 10)) 10 1 10) 5 1)
      val () = checkBool "an earlier getAt leaves the write tick alone"
                 (true, Lru.ttlRemaining c 5 1 = SOME 15)
    in
      ()
    end

  (* Behaviour of the original eight that had no test. *)
  fun original () =
    let
      val () = section ("original operations, more cases (" ^ name ^ ")")
      fun cache (n, p, t) = mk {capacity = n, policy = p, ttl = t, sliding = false}

      val c = Lru.putAt (cache (4, Lru.LRU, SOME 10)) 7 1 10
      val () = checkBool "age equal to the ttl hits" (true, #1 (Lru.getAt c 17 1) = SOME 10)
      val () = checkBool "age ttl + 1 misses" (true, #1 (Lru.getAt c 18 1) = NONE)
      val () = checkBool "a tick before the write is alive" (true, #1 (Lru.getAt c ~50 1) = SOME 10)

      val c = putAll (cache (3, Lru.LFU, NONE)) [1, 2, 3]
      val c = getAll c [2, 1, 3]         (* all at frequency 2; 2 is the oldest *)
      val () = checkIntList "LFU tie is broken by recency" ([2, 1, 3], keys c)
      val () = checkIntList "LFU tie: the least recent is evicted"
                 ([4, 1, 3], keys (Lru.put c 4 40))
      val () = checkIntList "LFU: a new key is the next victim"
                 ([5, 1, 3], keys (putAll c [4, 5]))

      (* persistence: operations on a cache leave that cache value as it was *)
      val c = putAll (cache (3, Lru.LRU, SOME 10)) [1, 2, 3]
      val was = Lru.toList c
      val _ = Lru.put c 4 40
      val _ = Lru.get c 1
      val _ = Lru.putAt c 100 5 50
      val _ = Lru.getAt c 100 2
      val _ = Lru.remove c 1
      val _ = Lru.resize c 1
      val _ = Lru.popVictim c
      val _ = Lru.clear c
      val _ = Lru.purgeExpired c 100
      val () = checkBool "the old cache value is unchanged" (true, Lru.toList c = was)
      val () = checkBool "and still answers as before"
                 (true, #1 (Lru.get c 1) = SOME 10 andalso Lru.size c = 3)

      (* putAt drops an expired entry rather than evicting a live one *)
      val c = Lru.putAt (Lru.putAt (cache (2, Lru.LRU, SOME 10)) 0 1 10) 8 2 20
      val c = #2 (Lru.get c 1)           (* 1 is the most recent, and older *)
      val () = checkIntList "putAt purges the expired instead of evicting"
                 ([2, 3], keys (Lru.putAt c 12 3 30))
      val () = checkIntList "put, with no tick, evicts by policy instead"
                 ([1, 3], keys (Lru.put c 3 30))

      (* a key rewritten after it expired starts again at frequency 1 *)
      val c = Lru.putAt (cache (2, Lru.LFU, SOME 10)) 0 1 10
      val c = getAll c [1, 1, 1]
      val c = Lru.putAt c 100 1 11
      val c = Lru.putAt c 100 2 20
      val c = #2 (Lru.getAt c 100 2)
      val () = checkIntList "a rewrite after expiry restarts the frequency"
                 ([3, 2], keys (Lru.putAt c 100 3 30))
      val c = Lru.putAt (getAll (Lru.putAt (cache (2, Lru.LFU, SOME 10)) 0 1 10) [1, 1, 1]) 5 1 11
      val c = #2 (Lru.getAt (Lru.putAt c 5 2 20) 5 2)
      val () = checkIntList "a rewrite while alive keeps it (contrast)"
                 ([3, 1], keys (Lru.putAt c 5 3 30))

      (* on a cache without ttl the tick is ignored *)
      val c = Lru.putAt (Lru.putAt (cache (2, Lru.LRU, NONE)) 0 1 10) 1000000 2 20
      val () = checkBool "no ttl: getAt ignores the tick"
                 (true, #1 (Lru.getAt c 2000000 1) = SOME 10
                        andalso #1 (Lru.getAt c ~2000000 2) = SOME 20)
      val () = checkIntList "no ttl: putAt evicts like put"
                 ([2, 3], keys (Lru.putAt c 5 3 30))
    in
      ()
    end

  fun run () = (api (); original ())
end

functor LruExtTests (structure C : LRU_EXT
                     val name : string
                     val mk : {capacity : int, policy : C.policy,
                               ttl : int option, sliding : bool}
                              -> (int, int) C.cache) =
struct
  open Harness
  structure Lru = C

  fun keys c = List.map #1 (Lru.toList c)
  fun domain f = (ignore (f ()); false) handle Domain => true | _ => false

  (* per-entry ttl *)
  fun entryTtl () =
    let
      val () = section ("per-entry ttl (" ^ name ^ ")")
      fun lru n = mk {capacity = n, policy = Lru.LRU, ttl = NONE, sliding = false}
      fun ttl (n, t) = mk {capacity = n, policy = Lru.LRU, ttl = SOME t, sliding = false}

      (* putAtTtl *)
      val c = Lru.putAt (Lru.putAtTtl (ttl (4, 10)) 0 3 1 10) 0 2 20
      val () = checkBool "putAtTtl: alive up to its own ttl"
                 (true, Lru.peekAt c 3 1 = SOME 10 andalso Lru.peekAt c 4 1 = NONE)
      val () = checkIntList "putAtTtl: expires before a cache-ttl entry"
                 ([2], keys (#2 (Lru.getAt c 4 9)))
      val c = Lru.putAtTtl c 0 30 2 21
      val () = checkBool "putAtTtl can outlive the cache ttl"
                 (true, #1 (Lru.getAt c 30 2) = SOME 21 andalso #1 (Lru.getAt c 31 2) = NONE)
      val () = checkBool "putAt after putAtTtl goes back to the cache ttl"
                 (true, Lru.peekAt (Lru.putAt c 0 2 22) 11 2 = NONE)
      val () = checkBool "put after putAtTtl makes the entry permanent"
                 (true, Lru.peekAt (Lru.put c 2 23) 1000 2 = SOME 23)
      val c = Lru.put (Lru.putAtTtl (lru 4) 5 2 1 10) 2 20
      val () = checkIntList "putAtTtl on a cache without ttl: only that entry expires"
                 ([2], keys (#2 (Lru.getAt c 8 2)))
      val () = checkBool "putAtTtl 0 lives for its own tick only"
                 (true, let val c = Lru.putAtTtl (lru 4) 5 0 1 10
                        in Lru.peekAt c 5 1 = SOME 10 andalso Lru.peekAt c 6 1 = NONE end)
      val () = check "putAtTtl with a negative ttl raises Domain"
                 (domain (fn () => Lru.putAtTtl (lru 4) 0 ~1 1 10))

      val c = Lru.putAtTtl (Lru.putAt (ttl (4, 10)) 100 1 10) 100 3 2 20
      val () = checkBool "ttlRemaining uses the entry's own ttl" (true, Lru.ttlRemaining c 101 2 = SOME 2)
      val big = ref 2000000000
      val c = Lru.putAtTtl (lru 2) (!big) (!big) 2 20
      val () = checkBool "putAtTtl: ttlRemaining stops at 2^31 - 1"
                 (true, Option.map Int.toString (Lru.ttlRemaining c 0 2) = SOME "2147483647")
    in
      ()
    end

  (* sliding expiration: only LruExt has it *)
  fun sliding () =
    let
      val () = section ("sliding expiration (" ^ name ^ ")")
      fun cache s = mk {capacity = 4, policy = Lru.LRU, ttl = SOME 10, sliding = s}
      val c = Lru.putAt (cache true) 0 1 10
      val (a, c) = Lru.getAt c 8 1
      val (b, c) = Lru.getAt c 16 1
      val () = checkBool "a timed hit restarts the window" (true, a = SOME 10 andalso b = SOME 10)
      val () = checkBool "the window is ttl ticks from the last hit"
                 (true, Lru.peekAt c 26 1 = SOME 10 andalso Lru.peekAt c 27 1 = NONE)
      val c = Lru.putAt (cache false) 0 1 10
      val (_, c) = Lru.getAt c 8 1
      val () = checkBool "without sliding the hit does not extend it"
                 (true, #1 (Lru.getAt c 16 1) = NONE)
      val c = #2 (Lru.get (Lru.putAt (cache true) 0 1 10) 1)
      val () = checkBool "plain get slides nothing" (true, Lru.peekAt c 11 1 = NONE)
      val c = #2 (Lru.getAt (Lru.put (cache true) 1 10) 5 1)
      val () = checkBool "a put entry stays permanent under sliding"
                 (true, Lru.peekAt c 1000 1 = SOME 10)
      val c = #2 (Lru.getAt (Lru.putAtTtl (cache true) 0 3 1 10) 2 1)
      val () = checkBool "sliding keeps an entry's own ttl"
                 (true, Lru.peekAt c 5 1 = SOME 10 andalso Lru.peekAt c 6 1 = NONE)
      val () = check "peekAt does not slide"
                 (let val c = Lru.putAt (cache true) 0 1 10
                  in ignore (Lru.peekAt c 8 1); Lru.peekAt c 11 1 = NONE end)
      val c = #2 (Lru.getAt (Lru.putAt (cache true) 10 1 10) 5 1)
      val () = checkBool "sliding to an earlier tick shortens the life"
                 (true, Lru.ttlRemaining c 5 1 = SOME 10
                        andalso Lru.peekAt c 15 1 = SOME 10 andalso Lru.peekAt c 16 1 = NONE)
    in
      ()
    end

  fun run () = (entryTtl (); sliding ())
end

(* The constructors by number, for one counter limit. *)
functor LruKinds (val maxCount : int option) =
struct
  structure L = LruFn (val maxCount = maxCount)
  structure X = LruExtFn (structure Base = L val maxCount = maxCount)

  val intEq : int * int -> bool = (op =)

  fun mkLru {capacity, policy, ttl, sliding = _} : (int, int) L.cache =
    case ttl of
        NONE => L.make {capacity = capacity, policy = policy, eq = intEq}
      | SOME t =>
          L.makeTtl {capacity = capacity, policy = policy, ttl = t, eq = intEq}

  fun mkPlain {capacity, policy, ttl, sliding = _} : (int, int) X.cache =
    case ttl of
        NONE => X.make {capacity = capacity, policy = policy, eq = intEq}
      | SOME t =>
          X.makeTtl {capacity = capacity, policy = policy, ttl = t, eq = intEq}

  fun mkEq {capacity, policy, ttl, sliding} : (int, int) X.cache =
    X.makeWith {capacity = capacity, policy = policy, ttl = ttl,
                sliding = sliding, eq = intEq}

  fun mkOrd {capacity, policy, ttl, sliding} : (int, int) X.cache =
    X.makeOrdWith {capacity = capacity, policy = policy, ttl = ttl,
                   sliding = sliding, compare = Int.compare}

  structure ML = LruModel
    (structure C = L
     fun newCache {kind = _, capacity, policy, ttl, sliding} =
       mkLru {capacity = capacity, policy = policy, ttl = ttl, sliding = sliding}
     val putAtTtl = NONE
     val maxFreq = maxCount)

  structure MX = LruModel
    (structure C = X
     fun newCache {kind, capacity, policy, ttl, sliding} =
       (case kind of 1 => mkPlain | 2 => mkEq | _ => mkOrd)
         {capacity = capacity, policy = policy, ttl = ttl, sliding = sliding}
     val putAtTtl = SOME X.putAtTtl
     val maxFreq = maxCount)

  (* kind 0: Lru; LruExt: 1 make/makeTtl, 2 makeWith, 3 makeOrdWith *)
  val kinds = [0, 1, 2, 3]
  fun run (cfg : ML.config) ops =
    if #kind cfg = 0 then ML.run cfg ops else MX.run cfg ops
end

structure LruMoreTests =
struct
  open Harness

  structure Full = LruKinds (val maxCount = Int.maxInt)
  structure Small = LruKinds (val maxCount = SOME 8)
  structure M = Full.ML       (* for its generators and printers *)
  structure X = LruExt

  val intEq : int * int -> bool = (op =)

  fun mkLru {capacity, policy, ttl, sliding = _} : (int, int) Lru.cache =
    case ttl of
        NONE => Lru.make {capacity = capacity, policy = policy, eq = intEq}
      | SOME t =>
          Lru.makeTtl {capacity = capacity, policy = policy, ttl = t, eq = intEq}

  fun mkPlain {capacity, policy, ttl, sliding = _} : (int, int) X.cache =
    case ttl of
        NONE => X.make {capacity = capacity, policy = policy, eq = intEq}
      | SOME t =>
          X.makeTtl {capacity = capacity, policy = policy, ttl = t, eq = intEq}

  fun mkEq {capacity, policy, ttl, sliding} : (int, int) X.cache =
    X.makeWith {capacity = capacity, policy = policy, ttl = ttl,
                sliding = sliding, eq = intEq}

  fun mkOrd {capacity, policy, ttl, sliding} : (int, int) X.cache =
    X.makeOrdWith {capacity = capacity, policy = policy, ttl = ttl,
                   sliding = sliding, compare = Int.compare}

  structure OpsLru = LruOpsTests
    (structure C = Lru val name = "Lru" val mk = mkLru)
  structure OpsPlain = LruOpsTests
    (structure C = X val name = "LruExt.make" val mk = mkPlain)
  structure OpsEq = LruOpsTests
    (structure C = X val name = "LruExt.makeWith" val mk = mkEq)
  structure OpsOrd = LruOpsTests
    (structure C = X val name = "LruExt.makeOrd" val mk = mkOrd)
  structure ExtEq = LruExtTests
    (structure C = X val name = "LruExt.makeWith" val mk = mkEq)
  structure ExtOrd = LruExtTests
    (structure C = X val name = "LruExt.makeOrd" val mk = mkOrd)

  fun domain f = (ignore (f ()); false) handle Domain => true | _ => false

  (* ---- model properties ---- *)

  fun report name res =
    case res of
        Check.Passed _ => check name true
      | Check.Failed {counterexample, ...} =>
          ( print ("  counterexample: " ^ counterexample ^ "\n")
          ; check name false )

  val seed : Check.seed = 0wx2

  val genOps =
    Check.map
      (fn steps =>
         List.rev
           (#2 (List.foldl
                  (fn ((code, k, v, dt), (now, acc)) =>
                     (now + dt, (code, k, v, now + dt) :: acc))
                  (0, []) steps)))
      (Check.listOf
         (Check.tuple4 (Check.choose (0, M.numCodes - 1), Check.choose (0, 5),
                        Check.choose (0, 999), Check.choose (0, 4))))

  fun genCase (codes, lfu, withTtl) =
    Check.map
      (fn (kind, cap, t, s, ops) =>
         ({kind = kind, cap = cap, lfu = lfu,
           ttl = if withTtl then SOME t else NONE, sliding = s = 1},
          List.map (fn (code, k, v, now) => (code mod codes, k, v, now)) ops))
      (Check.tuple5 (Check.choose (0, 3), Check.choose (1, 5), Check.choose (0, 6),
                     Check.choose (0, 1), genOps))

  fun showCase (cfg, ops) =
    M.showConfig cfg ^ " ops=" ^ String.concatWith "" (List.map M.showOp ops)

  fun modelProp name gen =
    report name
      (Check.check {seed = seed, numTests = 300}
         (Check.forAll gen showCase (fn (cfg, ops) => not (isSome (Full.run cfg ops)))))

  (* Long deterministic runs, every configuration. *)
  fun longRuns (run, onlyOld, count) =
    let
      fun one (kind, cap, lfu, ttl, sliding, monotone, seed) =
        run {kind = kind, cap = cap, lfu = lfu, ttl = ttl, sliding = sliding}
            (M.randomOps {seed = seed, count = count, keys = cap + 3,
                          monotone = monotone, onlyOld = onlyOld})
      fun all (kind, failures) =
        List.foldl
          (fn (cap, fs) =>
             List.foldl
               (fn (variant, fs) =>
                  let
                    val lfu = variant mod 2 = 1
                    val ttl = if variant div 2 mod 2 = 1 then SOME (variant mod 5) else NONE
                    val sliding = variant div 4 mod 2 = 1
                    val monotone = variant div 8 = 0
                  in
                    case one (kind, cap, lfu, ttl, sliding, monotone,
                              1000 * kind + 100 * cap + variant) of
                        NONE => fs
                      | SOME why => why :: fs
                  end)
               fs (List.tabulate (16, fn i => i)))
          failures [0, 1, 2, 3, 4, 5, 9]
      val failures = List.foldl all [] Full.kinds
    in
      List.app (fn why => print ("  " ^ why ^ "\n")) (List.rev failures);
      List.null failures
    end

  fun models () =
    let
      val () = section "model properties (sml-check, seed 0wx2)"
      val () = modelProp "prop: LRU put/get/putAt/getAt follow the model, capacities 1-5"
                 (genCase (4, false, false))
      val () = modelProp "prop: LFU put/get/putAt/getAt follow the (freq, last use) model"
                 (genCase (4, true, false))
      val () = modelProp "prop: LRU with ttl follows the model, ticks never going back"
                 (genCase (4, false, true))
      val () = modelProp "prop: LFU with ttl follows the model"
                 (genCase (4, true, true))
      val () = modelProp "prop: every operation, LRU, follows the model"
                 (genCase (M.numCodes, false, true))
      val () = modelProp "prop: every operation, LFU, follows the model"
                 (genCase (M.numCodes, true, true))

      val () = section "model, long runs"
      val () = check "original eight: 448 runs of 400 operations follow the model"
                 (longRuns (Full.run, true, 400))
      val () = check "every operation: 448 runs of 400 operations follow the model"
                 (longRuns (Full.run, false, 400))
      val () = check "the same with the counters limited to 8 (renumbering)"
                 (longRuns (Small.run, false, 400))
    in
      ()
    end

  (* ---- size ---- *)

  fun scale () =
    let
      val () = section "large caches"
      val n = 100000
      fun upto (i, f, acc) = if i >= n then acc else upto (i + 1, f, f (i, acc))
      (* keys in a scattered order: 7919 is coprime to n *)
      fun key i = (i * 7919) mod n

      val c = mkOrd {capacity = n div 2, policy = Lru.LRU, ttl = NONE, sliding = false}
      val c = upto (0, fn (i, c) => X.put c (key i) i, c)
      val () = checkInt "ordered LRU: 100000 puts into capacity 50000" (50000, X.size c)
      val () = checkBool "ordered LRU: the victim is the oldest survivor"
                 (true, X.victim c = SOME (key 50000, 50000))
      val () = checkBool "ordered LRU: toList is the last 50000 puts in order"
                 (true, X.toList c = List.tabulate (50000, fn j => (key (j + 50000), j + 50000)))
      val () = checkInt "ordered LRU: keys" (50000, List.length (X.keys c))
      val () = checkInt "ordered LRU: fold" (50000, X.fold (fn (_, _, a) => a + 1) 0 c)
      val (hits, c) =
        upto (0, fn (i, (h, c)) =>
                   case X.get c (key i) of
                       (SOME _, c) => (h + 1, c)
                     | (NONE, c) => (h, c), (0, c))
      val () = checkInt "ordered LRU: 100000 gets, half of them hits" (50000, hits)
      val c = upto (0, fn (i, c) => if i mod 2 = 0 then X.remove c (key i) else c, c)
      val () = checkInt "ordered LRU: remove every other key" (25000, X.size c)
      val c = X.resize c 10
      val () = checkIntList "ordered LRU: resize to 10 keeps the most recent"
                 (List.tabulate (10, fn j => key (99981 + 2 * j)), X.keys c)

      val c = mkOrd {capacity = n, policy = Lru.LFU, ttl = NONE, sliding = false}
      val c = upto (0, fn (i, c) => X.put c (key i) i, c)
      val c = upto (0, fn (i, c) => if i mod 10 = 0 then #2 (X.get c (key i)) else c, c)
      val () = checkBool "ordered LFU: 100000 entries, once-used first"
                 (true, List.take (X.keys c, 3) = [key 1, key 2, key 3]
                        andalso List.nth (X.keys c, 90000) = key 0)
      val c = X.resize c 10000
      val () = checkBool "ordered LFU: resize drops the once-used"
                 (true, X.size c = 10000 andalso X.victim c = SOME (key 0, 0))

      val c = mkOrd {capacity = n, policy = Lru.LRU, ttl = SOME 1000, sliding = false}
      val c = upto (0, fn (i, c) => X.putAt c 0 (key i) i, c)
      val () = checkInt "ordered ttl: sizeAt with everything expired" (0, X.sizeAt c 1001)
      val () = checkInt "ordered ttl: toListAt with everything alive"
                 (n, List.length (X.toListAt c 1000))
      val (c', {expired, evicted}) = X.putAtEvict c 1001 7 7
      val () = checkBool "ordered ttl: 100000 entries expire in one putAtEvict"
                 (true, List.length expired = n andalso not (isSome evicted)
                        andalso X.toList c' = [(7, 7)]
                        andalso List.take (expired, 2) = [(key 0, 0), (key 1, 1)])
      val c = upto (0, fn (i, c) => X.putAtTtl c i (i mod 50) (key i) i, c)
      (* entry i was written at tick i with ttl i mod 50, so at tick n only
         i = n - 25 .. n - 1 are left *)
      val () = checkIntList "ordered ttl: per-entry ttls, purgeExpired"
                 (List.tabulate (25, fn j => key (n - 25 + j)),
                  X.keys (#1 (X.purgeExpired c n)))

      (* the trees stay balanced: ascending keys are the worst case for an
         unbalanced search tree. An AVL tree of 100000 keys is at most 24
         deep, and a put of a new key searches once and inserts once. *)
      val count = ref 0
      fun counting (a, b) = (count := !count + 1; Int.compare (a, b))
      fun worstPut keyOf =
        let
          val worst = ref 0
          val c = X.makeOrd {capacity = n, policy = Lru.LRU, ttl = NONE,
                               compare = counting}
          val c = upto (0, fn (i, c) =>
                             let val () = count := 0
                                 val c = X.put c (keyOf i) i
                             in (if !count > !worst then worst := !count else ()); c end, c)
        in
          (!worst, c)
        end
      val (up, c) = worstPut (fn i => i)
      val (down, _) = worstPut (fn i => n - i)
      val () = check "ordered: at most 48 key comparisons per put, ascending keys"
                 (up <= 48 andalso X.size c = n)
      val () = check "ordered: at most 48 key comparisons per put, descending keys"
                 (down <= 48)
      val () = count := 0
      val _ = X.get c (n - 1)
      val () = check "ordered: at most 72 key comparisons per get" (!count <= 72)

      (* the lists are linear per operation by design, so they are filled to a
         smaller size *)
      val m = 4000
      val r = {capacity = m, policy = Lru.LFU, ttl = NONE, sliding = false}
      fun fill (c, i) = if i >= m then c else fill (Lru.put c i i, i + 1)
      fun fillX (c, i) = if i >= m then c else fillX (X.put c i i, i + 1)
      val a = #2 (Lru.get (fill (mkLru r, 0)) 0)
      val b = #2 (X.get (fillX (mkEq r, 0)) 0)
      val expect = List.tabulate (m - 1, fn j => j + 1) @ [0]
      val () = checkBool "list LFU, 4000 entries: keys and fold"
                 (true, Lru.keys a = expect andalso X.keys b = expect
                        andalso Lru.fold (fn (k, _, s) => s + k) 0 a = (m * (m - 1)) div 2
                        andalso X.fold (fn (k, _, s) => s + k) 0 b = (m * (m - 1)) div 2)
      val () = checkBool "list LFU, 4000 entries: resize and popVictim"
                 (true, Lru.keys (Lru.resize a 3) = [m - 2, m - 1, 0]
                        andalso X.keys (X.resize b 3) = [m - 2, m - 1, 0]
                        andalso Option.map #1 (Lru.popVictim a) = SOME (1, 1)
                        andalso Option.map #1 (X.popVictim b) = SOME (1, 1))
      val () = checkBool "list, 4000 entries: both toList agree"
                 (true, Lru.toList a = X.toList b)

    in
      ()
    end

  structure SX = Small.X

  (* With the counters limited to 8 the entries are renumbered every few
     operations; recency must survive that under LFU too, where the eviction
     order is not the recency order. *)
  fun renumbering () =
    let
      val () = section "renumbering keeps recency"
      fun scenario kind =
        let
          val c : (int, int) SX.cache =
            if kind = 1
            then SX.makeWith {capacity = 4, policy = SX.LFU, ttl = SOME 5,
                              sliding = false, eq = intEq}
            else SX.makeOrd {capacity = 4, policy = SX.LFU, ttl = SOME 5,
                             compare = Int.compare}
          val c = SX.putAt c 0 1 10
          val c = #2 (SX.getAt c 0 1)      (* 1: frequency 2, older *)
          val c = SX.putAt c 0 2 20        (* 2: frequency 1, newer *)
          (* twenty misses push the counter past its limit several times *)
          val c = List.foldl (fn (_, c) => #2 (SX.get c 99)) c
                    (List.tabulate (20, fn i => i))
          val (_, {expired, ...}) = SX.putAtEvict c 10 3 30
        in
          expired = [(1, 10), (2, 20)]
        end
      val () = check "expired order after renumbering (makeWith, LFU)" (scenario 1)
      val () = check "expired order after renumbering (makeOrd, LFU)" (scenario 2)
    in
      ()
    end

  (* Keys matched by an `eq` that is not an equivalence: key 0 matches every
     entry. `put` and `get` replace all the entries they match by one, and the
     later operations of `Lru` must treat the same entries as matching. *)
  fun looseEq () =
    let
      val () = section "an eq that matches several entries (Lru)"
      val c = Lru.make {capacity = 3, policy = Lru.LRU,
                        eq = fn (a, b) => a = b orelse b = 0}
      val c = List.foldl (fn (k, c) => Lru.put c k (k * 10)) c [1, 2, 3]
      val () = checkInt "put replaces every match" (1, Lru.size (Lru.put c 0 5))
      val () = checkInt "remove drops every match" (0, Lru.size (Lru.remove c 0))
      val (c', e) = Lru.putEvict c 0 5
      val () = checkBool "putEvict does as put, and evicts nothing"
                 (true, e = NONE andalso Lru.toList c' = Lru.toList (Lru.put c 0 5))
    in
      ()
    end

  fun run () =
    ( OpsLru.run ()
    ; OpsPlain.run ()
    ; OpsEq.run ()
    ; OpsOrd.run ()
    ; ExtEq.run ()
    ; ExtOrd.run ()
    ; looseEq ()
    ; section "constructors"
    ; check "makeWith: negative capacity or ttl raises Domain"
        (domain (fn () => mkEq {capacity = ~1, policy = Lru.LRU, ttl = NONE, sliding = false})
         andalso domain (fn () => mkEq {capacity = 1, policy = Lru.LRU, ttl = SOME ~1, sliding = false}))
    ; check "LruExt.make, makeTtl: negative capacity or ttl raises Domain"
        (domain (fn () => mkPlain {capacity = ~1, policy = Lru.LRU, ttl = NONE, sliding = false})
         andalso domain (fn () => mkPlain {capacity = ~1, policy = Lru.LRU, ttl = SOME 1, sliding = false})
         andalso domain (fn () => mkPlain {capacity = 1, policy = Lru.LRU, ttl = SOME ~1, sliding = false}))
    ; check "makeOrd: negative capacity or ttl raises Domain"
        (domain (fn () => X.makeOrd {capacity = ~1, policy = Lru.LRU, ttl = NONE,
                                       compare = Int.compare})
         andalso domain (fn () => X.makeOrd {capacity = 1, policy = Lru.LFU, ttl = SOME ~1,
                                               compare = Int.compare}))
    ; check "makeOrd: keys are identified by compare"
        (let
           (* compare modulo 10: 3 and 13 are the same key *)
           val c = X.makeOrd {capacity = 4, policy = Lru.LRU, ttl = NONE,
                                compare = fn (a, b) => Int.compare (a mod 10, b mod 10)}
           val c = X.put (X.put c 3 "three") 13 "thirteen"
         in
           X.toList c = [(13, "thirteen")] andalso X.peek c 23 = SOME "thirteen"
         end)
    ; check "makeOrd: string keys"
        (let
           val c = X.makeOrd {capacity = 2, policy = Lru.LRU, ttl = SOME 5,
                                compare = String.compare}
           val c = X.putAt (X.putAt (X.putAt c 0 "b" 2) 1 "a" 1) 2 "c" 3
         in
           X.toList c = [("a", 1), ("c", 3)] andalso X.sizeAt c 7 = 1
         end)
    ; models ()
    ; renumbering ()
    ; scale () )
end
