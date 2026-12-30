(* prng.sml

   Three byte-identical PRNGs behind RANDOM: SplitMix64, Xoshiro256**, Pcg32.

   The derived helpers (real01, bool, intRange, words, shuffle) are identical
   across all three generators, so they are produced once, by the
   PrngHelpers functor. RandomCore applies it to a generator whose `next` yields 64 uniform
   bits; Pcg32, whose `next` yields 32, applies it directly. *)

structure W = Word64

(* Core: a generator just needs a state type, a seeder, and a stepper whose
   output word is uniform over all 64 bits. *)
signature RANDOM_CORE =
sig
  type state
  val seed : Word64.word -> state
  val next : state -> Word64.word * state
end

(* A generator whose `next` yields `bits` (32 or 64) uniform low bits, and a
   `next64` that always yields 64. *)
signature PRNG_HELPERS_CORE =
sig
  include RANDOM_CORE
  val bits : int
  val next64 : state -> Word64.word * state
end

functor PrngHelpers (Core : PRNG_HELPERS_CORE) : RANDOM =
struct
  type state = Core.state
  type word = Word64.word

  val seed = Core.seed
  val next = Core.next

  (* The largest output of `next`, and the position of its top bit. *)
  val maxOut = W.>> (W.notb 0w0, Word.fromInt (64 - Core.bits))
  val topBit = Word.fromInt (Core.bits - 1)

  (* Top 53 bits -> a real in [0,1). 2^53 = 9007199254740992. *)
  fun real01 s =
    let
      val (w, s') = Core.next64 s
      val top53 = W.>> (w, 0w11)
      val r = Real.fromLargeInt (W.toLargeInt top53) / 9007199254740992.0
    in
      (r, s')
    end

  fun bool s =
    let val (w, s') = next s
    in (W.andb (W.>> (w, topBit), 0w1) = 0w1, s') end

  (* Unbiased [lo, hi] via rejection sampling on a power-of-two-free range. *)
  fun intRange (lo, hi) s =
    if lo > hi then raise Domain
    else if lo = hi then (lo, s)
    else
      let
        (* span = hi - lo + 1, computed in IntInf (arbitrary precision, never
           overflows) and then widened to Word64. Two platform traps to
           avoid here: (1) computing `hi - lo` in native SML int first
           overflows on MLton (~31/32-bit default int) for wide ranges
           (e.g. ~2000000000 to 2000000000) while Poly/ML's ~63-bit default
           int accepts the same call -- a cross-compiler divergence. (2)
           Widening a *negative* int straight to Word64 via `Word64.fromInt`
           is fine on MLton and Poly/ML 5.9+, but Poly/ML 5.7.1 (the apt
           package used by some CI images) has a genuine bug there: it
           drops the sign/top bit, e.g. `Word64.fromInt ~1` yields
           `0x7FFF...FFFF` instead of all-Fs. Routing the subtraction
           through IntInf sidesteps both: IntInf arithmetic never overflows,
           and `span` (= hi - lo + 1) is always non-negative once computed,
           so the only Word64 conversion is `fromLargeInt` of a
           non-negative value, which is safe everywhere. *)
        val span = W.fromLargeInt (IntInf.fromInt hi - IntInf.fromInt lo + 1)
        (* A span of 0w0 means exactly 2^64 (possible only when `int` has 64
           bits or more): every word is then a valid offset, and `mod span`
           would raise Div. *)
        val full = span = 0w0
        (* One output of `next` covers a span of up to 2^bits; a wider one
           needs `next64`. *)
        val narrow = not full andalso W.<= (W.- (span, 0w1), maxOut)
        val draw = if narrow then next else Core.next64
        val top = if narrow then maxOut else W.notb 0w0
        (* Reject the draws above the largest multiple of span that fits:
           `(top + 1) mod span` of them, written so as not to wrap. *)
        val last =
          if full then top
          else W.- (top, W.mod (W.+ (W.mod (top, span), 0w1), span))
        fun loop s =
          let val (w, s') = draw s
          in if W.> (w, last)
             then loop s'
             (* result = lo + offset, offset in [0, span-1] = [0, hi-lo].
                For a range wider than the native int (span > maxInt, e.g.
                ~2000000000..2000000000 where each endpoint fits in a 32-bit
                int but their difference does not), the offset alone exceeds
                MLton's 32-bit maxInt, so `W.toInt (W.mod ...)` would raise
                Overflow even though the final lo+offset lands back in
                [lo,hi] and fits. Add in IntInf and convert the final
                (in-range) result once: never overflows, byte-identical to
                the old `lo + W.toInt ...` for every range that worked. *)
             else (IntInf.toInt (IntInf.fromInt lo
                                 + W.toLargeInt (if full then w
                                                 else W.mod (w, span))), s')
          end
      in
        loop s
      end

  fun words n s =
    let
      fun loop (0, acc, s) = (List.rev acc, s)
        | loop (k, acc, s) =
            let val (w, s') = next s in loop (k - 1, w :: acc, s') end
    in
      if n < 0 then raise Domain else loop (n, [], s)
    end

  fun shuffle xs s =
    let
      val arr = Array.fromList xs
      val n = Array.length arr
      fun swap (i, j) =
        let val tmp = Array.sub (arr, i)
        in Array.update (arr, i, Array.sub (arr, j));
           Array.update (arr, j, tmp) end
      fun loop (i, s) =
        if i <= 0 then s
        else
          let
            val (j, s') = intRange (0, i) s
          in
            swap (i, j); loop (i - 1, s')
          end
      val s' = loop (n - 1, s)
    in
      (Array.foldr (op ::) [] arr, s')
    end
end

functor RandomCore (Core : RANDOM_CORE) : RANDOM =
  PrngHelpers (struct open Core  val bits = 64  val next64 = next end)

(* ---- SplitMix64 ----
   Reference: Steele/Lea/Flood. Golden gamma 0x9E3779B97F4A7C15. *)
structure SplitMix64 :> RANDOM =
  RandomCore (
    struct
      type state = Word64.word
      fun seed w = w
      fun next z0 =
        let
          val z1 = W.+ (z0, 0wx9E3779B97F4A7C15)
          val z2 = W.* (W.xorb (z1, W.>> (z1, 0w30)), 0wxBF58476D1CE4E5B9)
          val z3 = W.* (W.xorb (z2, W.>> (z2, 0w27)), 0wx94D049BB133111EB)
          val z4 = W.xorb (z3, W.>> (z3, 0w31))
        in
          (z4, z1)
        end
    end)

(* ---- xoshiro256** ----
   Reference: Blackman & Vigna. State is four words, seeded via SplitMix64
   (the canonical seeding procedure). *)
structure Xoshiro256ss :> RANDOM =
  RandomCore (
    struct
      type state = Word64.word * Word64.word * Word64.word * Word64.word
      fun rotl (x, k) = W.orb (W.<< (x, k), W.>> (x, Word.- (0w64, k)))
      fun seed w =
        let
          (* fill four words from a SplitMix64 stream *)
          fun sm z =
            let
              val z1 = W.+ (z, 0wx9E3779B97F4A7C15)
              val a = W.* (W.xorb (z1, W.>> (z1, 0w30)), 0wxBF58476D1CE4E5B9)
              val b = W.* (W.xorb (a, W.>> (a, 0w27)), 0wx94D049BB133111EB)
              val c = W.xorb (b, W.>> (b, 0w31))
            in (c, z1) end
          val (s0, z1) = sm w
          val (s1, z2) = sm z1
          val (s2, z3) = sm z2
          val (s3, _)  = sm z3
        in (s0, s1, s2, s3) end
      fun next (s0, s1, s2, s3) =
        let
          val result = W.* (rotl (W.* (s1, 0w5), 0w7), 0w9)
          val t = W.<< (s1, 0w17)
          val s2' = W.xorb (s2, s0)
          val s3' = W.xorb (s3, s1)
          val s1' = W.xorb (s1, s2')
          val s0' = W.xorb (s0, s3')
          val s2'' = W.xorb (s2', t)
          val s3'' = rotl (s3', 0w45)
        in
          (result, (s0', s1', s2'', s3''))
        end
    end)

(* ---- pcg32 ----
   Reference: O'Neill, PCG XSH-RR 64/32. Output is 32-bit, zero-extended into
   a Word64 word so it shares the RANDOM interface. The helpers take one output
   per draw where 32 bits are enough; `next64` joins two consecutive outputs
   (the first is the high half) for real01 and for ranges wider than 2^32. *)
structure Pcg32 :> RANDOM =
  PrngHelpers (
    struct
      (* state = (state, inc); inc must be odd *)
      type state = Word64.word * Word64.word
      val mult = 0wx5851F42D4C957F2D : Word64.word
      (* Canonical reference stream selector seq = 54 -> inc = (54<<1)|1. *)
      val defaultSeq = 0w54 : Word64.word
      fun incOf seq = W.orb (W.<< (seq, 0w1), 0w1)

      fun step (st, inc) = (W.+ (W.* (st, mult), inc), inc)

      fun seedSeq (seedw, seq) =
        let
          val inc = incOf seq
          (* canonical pcg32_srandom_r: state=0; step; state+=seed; step *)
          val (s1, _) = step (0w0, inc)
          val s2 = W.+ (s1, seedw)
          val (s3, _) = step (s2, inc)
        in (s3, inc) end

      fun seed seedw = seedSeq (seedw, defaultSeq)

      fun output st =
        let
          val xorshifted =
            W.andb (W.>> (W.xorb (W.>> (st, 0w18), st), 0w27), 0wxFFFFFFFF)
          val rot = W.toInt (W.>> (st, 0w59))
          val rotw = Word.fromInt rot
          val r32 =
            W.andb
              (W.orb (W.>> (xorshifted, rotw),
                      W.<< (xorshifted, Word.andb (Word.- (0w32, rotw), 0w31))),
               0wxFFFFFFFF)
        in r32 end

      fun next (st, inc) =
        let
          val out = output st
          val (st', _) = step (st, inc)
        in (out, (st', inc)) end

      val bits = 32
      fun next64 s =
        let
          val (hi, s1) = next s
          val (lo, s2) = next s1
        in (W.orb (W.<< (hi, 0w32), lo), s2) end
    end)

structure Prng =
struct
  structure SplitMix64 = SplitMix64
  structure Xoshiro256ss = Xoshiro256ss
  structure Pcg32 = Pcg32
end
