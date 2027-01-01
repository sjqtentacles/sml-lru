(* prng.sml

   Byte-identical PRNGs behind RANDOM: SplitMix64, the xoshiro256 family
   (Xoshiro256ss, Xoshiro256pp, Xoshiro256p), Xoroshiro128pp and Pcg32.

   The derived helpers (real01, bool, intRange, words, shuffle and the
   RANDOM_EXT additions) are identical across the generators, so they are
   produced once, by the PrngDraw functor. RandomCore applies it to a
   generator whose `next` yields 64 uniform bits; PrngHelpers to one that
   yields 32 or 64; Xoshiro256p, whose low output bits are weak, applies
   PrngDraw directly so that every helper reads its high bits.

   Adding a generator: write a structure matching RANDOM_CORE (a state type,
   `seed`, and a `next` whose output is uniform over all 64 bits) and apply
   `RandomCore` to it; the result has every RANDOM_EXT helper. *)

(* Exported since the first release, so it stays; new code should not rely
   on this abbreviation being in scope. *)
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

(* The most general form, internal to this file's generators: `next` is the
   raw output; `draw` yields `bits` (32 to 64) uniform low bits and is what
   `bool`, `word32` and a narrow `intRange`/`wordBelow` consume; `next64`
   yields 64 uniform bits; `next53` yields 53, for the reals. *)
signature PRNG_DRAW_CORE =
sig
  include PRNG_HELPERS_CORE
  val draw : state -> Word64.word * state
  val next53 : state -> Word64.word * state
end

functor PrngDraw (Core : PRNG_DRAW_CORE) : RANDOM_EXT =
struct
  type state = Core.state
  type word = Word64.word

  val seed = Core.seed
  val next = Core.next

  (* The largest output of `draw`, and the position of its top bit. *)
  val maxOut = W.>> (W.notb 0w0, Word.fromInt (64 - Core.bits))
  val topBit = Word.fromInt (Core.bits - 1)

  (* Top 53 bits -> a real in [0,1). 2^53 = 9007199254740992. *)
  fun real01 s =
    let
      val (top53, s') = Core.next53 s
      val r = Real.fromLargeInt (W.toLargeInt top53) / 9007199254740992.0
    in
      (r, s')
    end

  fun bool s =
    let val (w, s') = Core.draw s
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
        (* One `draw` covers a span of up to 2^bits; a wider one needs
           `next64`. *)
        val narrow = not full andalso W.<= (W.- (span, 0w1), maxOut)
        val draw = if narrow then Core.draw else Core.next64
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

  (* ---- RANDOM_EXT ---- *)

  (* The high 32 bits of one `draw`; a generator narrower than 32 bits (a
     client's, via PrngHelpers) takes the high half of `next64` instead. *)
  fun word32 s =
    let
      val (w, s') = if Core.bits >= 32 then Core.draw s else Core.next64 s
      val width = if Core.bits >= 32 then Core.bits else 64
    in (Word32.fromLarge
          (W.toLarge (W.>> (w, Word.fromInt (width - 32)))), s')
    end

  (* The rule of intRange on a span of n: take `w mod n` of the first draw w
     that is not above the largest multiple of n that fits. *)
  fun wordBelow n s =
    if n = 0w0 then raise Domain
    else if n = 0w1 then (0w0, s)
    else
      let
        val narrow = W.<= (W.- (n, 0w1), maxOut)
        val draw = if narrow then Core.draw else Core.next64
        val top = if narrow then maxOut else W.notb 0w0
        val last = W.- (top, W.mod (W.+ (W.mod (top, n), 0w1), n))
        fun loop s =
          let val (w, s') = draw s
          in if W.> (w, last) then loop s' else (W.mod (w, n), s') end
      in
        loop s
      end

  fun bytes n s =
    if n < 0 then raise Domain
    else
      let
        val arr = Word8Array.array (n, 0w0)
        (* A 32-bit generator gives four bytes per output, so that the bytes
           are its output stream serialised little-endian, in the order
           drawn, and no whole output is ever discarded. Every other
           generator gives eight bytes per 64-bit draw. *)
        val narrow = Core.bits = 32
        val unit = if narrow then 4 else 8
        val drawUnit = if narrow then Core.draw else Core.next64
        (* store up to `unit` bytes of w, low byte first, from index i *)
        fun put (i, k, w) =
          if k = unit orelse i >= n then i
          else
            ( Word8Array.update
                (arr, i, Word8.fromInt (W.toInt (W.andb (w, 0wxFF))))
            ; put (i + 1, k + 1, W.>> (w, 0w8)) )
        fun fill (i, s) =
          if i >= n then s
          else let val (w, s') = drawUnit s in fill (put (i, 0, w), s') end
        val s' = fill (0, s)
      in
        (Word8Array.vector arr, s')
      end

  fun realRange (lo, hi) s =
    if not (Real.isFinite lo andalso Real.isFinite hi andalso lo <= hi)
    then raise Domain
    else if Real.== (lo, hi) then (lo, s)
    else
      let
        val (u, s') = real01 s
        val d = hi - lo
        (* hi - lo overflows for e.g. (~1E308, 1E308); the second form does
           not, and is used only then. *)
        val r = if Real.isFinite d then lo + d * u
                else lo * (1.0 - u) + hi * u
      in
        (if r > hi then hi else if r < lo then lo else r, s')
      end

  (* (2k + 1) / 2^53 with k the top 52 of the 53 bits: odd numerator, so
     exactly representable and strictly between 0 and 1. *)
  fun real01Open s =
    let
      val (top53, s') = Core.next53 s
      val odd = W.orb (top53, 0w1)
    in
      (Real.fromLargeInt (W.toLargeInt odd) / 9007199254740992.0, s')
    end

  fun choose v s =
    let val n = Vector.length v
    in
      if n = 0 then raise Empty
      else let val (i, s') = intRange (0, n - 1) s
           in (Vector.sub (v, i), s') end
    end

  fun swapIn arr (i, j) =
    let val tmp = Array.sub (arr, i)
    in Array.update (arr, i, Array.sub (arr, j));
       Array.update (arr, j, tmp) end

  fun sample k v s =
    let val n = Vector.length v
    in
      if k < 0 orelse k > n then raise Domain
      else
        let
          val arr = Array.tabulate (n, fn i => Vector.sub (v, i))
          fun loop (i, s) =
            if i >= k then s
            else
              let val (j, s') = intRange (i, n - 1) s
              in swapIn arr (i, j); loop (i + 1, s') end
          val s' = loop (0, s)
        in
          (Vector.tabulate (k, fn i => Array.sub (arr, i)), s')
        end
    end

  (* The same draws, in the same order, as `shuffle`. *)
  fun shuffleVector v s =
    let
      val n = Vector.length v
      val arr = Array.tabulate (n, fn i => Vector.sub (v, i))
      fun loop (i, s) =
        if i <= 0 then s
        else
          let val (j, s') = intRange (0, i) s
          in swapIn arr (i, j); loop (i - 1, s') end
      val s' = loop (n - 1, s)
    in
      (Array.vector arr, s')
    end

  fun permutation n s =
    if n < 0 then raise Domain
    else shuffleVector (Vector.tabulate (n, fn i => i)) s
end

functor PrngHelpers (Core : PRNG_HELPERS_CORE) : RANDOM_EXT =
  PrngDraw (
    struct
      open Core
      val draw = next
      fun next53 s =
        let val (w, s') = next64 s in (W.>> (w, 0w11), s') end
    end)

functor RandomCore (Core : RANDOM_CORE) : RANDOM_EXT =
  PrngHelpers (struct open Core  val bits = 64  val next64 = next end)

(* ---- SplitMix64 ----
   Reference: Steele/Lea/Flood. Golden gamma 0x9E3779B97F4A7C15. *)
local
  structure H =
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
in
  structure SplitMix64 :> RANDOM_GEN =
  struct
    open H
    fun toWords (s : Word64.word) = [s]
    fun fromWords [w] = SOME (w : Word64.word)
      | fromWords _ = NONE
  end
end

(* ---- xoshiro256 family and xoroshiro128++ ----
   Reference: Blackman & Vigna (xoshiro256starstar.c, xoshiro256plusplus.c,
   xoshiro256plus.c, xoroshiro128plusplus.c). The three xoshiro256
   generators share one state of four words, one transition and one pair of
   jump polynomials; they differ only in the output function. States are
   seeded via SplitMix64 (the canonical seeding procedure). *)
local
  fun rotl (x, k) = W.orb (W.<< (x, k), W.>> (x, Word.- (0w64, k)))

  (* one SplitMix64 output and its successor state *)
  fun sm z =
    let
      val z1 = W.+ (z, 0wx9E3779B97F4A7C15)
      val a = W.* (W.xorb (z1, W.>> (z1, 0w30)), 0wxBF58476D1CE4E5B9)
      val b = W.* (W.xorb (a, W.>> (a, 0w27)), 0wx94D049BB133111EB)
      val c = W.xorb (b, W.>> (b, 0w31))
    in (c, z1) end

  structure Engine =
  struct
    type state = Word64.word * Word64.word * Word64.word * Word64.word
    fun seed w =
      let
        (* fill four words from a SplitMix64 stream *)
        val (s0, z1) = sm w
        val (s1, z2) = sm z1
        val (s2, z3) = sm z2
        val (s3, _)  = sm z3
      in (s0, s1, s2, s3) end
    fun step ((s0, s1, s2, s3) : state) : state =
      let
        val t = W.<< (s1, 0w17)
        val s2' = W.xorb (s2, s0)
        val s3' = W.xorb (s3, s1)
        val s1' = W.xorb (s1, s2')
        val s0' = W.xorb (s0, s3')
        val s2'' = W.xorb (s2', t)
        val s3'' = rotl (s3', 0w45)
      in
        (s0', s1', s2'', s3'')
      end
    (* The reference jump(): XOR together the states reached at the set bits
       of the jump polynomial, stepping once per bit. *)
    fun jumpBy (poly : Word64.word list) (s : state) : state =
      let
        fun bits (c, b, acc as (a0, a1, a2, a3), s as (s0, s1, s2, s3)) =
          if b = 0w64 then (acc, s)
          else
            bits (c, Word.+ (b, 0w1),
                  if W.andb (W.>> (c, b), 0w1) = 0w1
                  then (W.xorb (a0, s0), W.xorb (a1, s1),
                        W.xorb (a2, s2), W.xorb (a3, s3))
                  else acc,
                  step s)
        val (acc, _) =
          List.foldl (fn (c, (acc, s)) => bits (c, 0w0, acc, s))
                     ((0w0, 0w0, 0w0, 0w0), s) poly
      in
        acc
      end
    val jump =
      jumpBy [0wx180EC6D33CFD0ABA, 0wxD5A61266F0C9392C,
              0wxA9582618E03FC9AA, 0wx39ABDC4529B1661C]
    val longJump =
      jumpBy [0wx76E15D3EFEFDCBBF, 0wxC5004E441C522FB3,
              0wx77710069854EE241, 0wx39109BB02ACBE635]
    fun toWords ((s0, s1, s2, s3) : state) = [s0, s1, s2, s3]
    fun fromWords [s0, s1, s2, s3] =
          if s0 = 0w0 andalso s1 = 0w0 andalso s2 = 0w0 andalso s3 = 0w0
          then NONE
          else SOME ((s0, s1, s2, s3) : state)
      | fromWords _ = NONE
  end

  structure Hss =
    RandomCore (
      struct
        open Engine
        fun next (s as (_, s1, _, _) : state) =
          (W.* (rotl (W.* (s1, 0w5), 0w7), 0w9), step s)
      end)

  structure Hpp =
    RandomCore (
      struct
        open Engine
        fun next (s as (s0, _, _, s3) : state) =
          (W.+ (rotl (W.+ (s0, s3), 0w23), s0), step s)
      end)

  (* xoshiro256+: the lowest output bits are weak (they fail linearity
     tests), so every helper reads the high bits: one `draw` is the top 53
     bits of an output, which is also exactly what the reference recommends
     for reals. `next` and `words` still return the raw 64-bit outputs. *)
  structure Hp =
    PrngDraw (
      struct
        open Engine
        fun next (s as (s0, _, _, s3) : state) = (W.+ (s0, s3), step s)
        val bits = 53
        fun draw s = let val (w, s') = next s in (W.>> (w, 0w11), s') end
        val next53 = draw
        (* 53 high bits of one output above 11 high bits of the next *)
        fun next64 s =
          let
            val (hi, s1) = draw s
            val (lo, s2) = next s1
          in (W.orb (W.<< (hi, 0w11), W.>> (lo, 0w53)), s2) end
      end)

  structure H128 =
    RandomCore (
      struct
        type state = Word64.word * Word64.word
        fun seed w =
          let
            val (s0, z1) = sm w
            val (s1, _)  = sm z1
          in (s0, s1) end
        fun next ((s0, s1) : state) =
          let
            val result = W.+ (rotl (W.+ (s0, s1), 0w17), s0)
            val x = W.xorb (s1, s0)
          in
            (result,
             (W.xorb (W.xorb (rotl (s0, 0w49), x), W.<< (x, 0w21)),
              rotl (x, 0w28)))
          end
      end)
in
  (* xoshiro256**: the all-purpose member. *)
  structure Xoshiro256ss :> XOSHIRO256 =
  struct
    open Hss
    val jump = Engine.jump
    val longJump = Engine.longJump
    val toWords = Engine.toWords
    val fromWords = Engine.fromWords
  end

  (* xoshiro256++: same quality class as **, output by add-rotate-add. *)
  structure Xoshiro256pp :> XOSHIRO256 =
  struct
    open Hpp
    val jump = Engine.jump
    val longJump = Engine.longJump
    val toWords = Engine.toWords
    val fromWords = Engine.fromWords
  end

  (* xoshiro256+: the fastest; meant for generating reals. *)
  structure Xoshiro256p :> XOSHIRO256 =
  struct
    open Hp
    val jump = Engine.jump
    val longJump = Engine.longJump
    val toWords = Engine.toWords
    val fromWords = Engine.fromWords
  end

  (* xoroshiro128++: two-word state, period 2^128 - 1. *)
  structure Xoroshiro128pp :> RANDOM_GEN =
  struct
    open H128
    fun toWords ((s0, s1) : state) = [s0, s1]
    fun fromWords [s0, s1] =
          if s0 = 0w0 andalso s1 = 0w0 then NONE
          else SOME ((s0, s1) : state)
      | fromWords _ = NONE
  end
end

(* ---- pcg32 ----
   Reference: O'Neill, PCG XSH-RR 64/32. Output is 32-bit, zero-extended into
   a Word64 word so it shares the RANDOM interface. The helpers take one output
   per draw where 32 bits are enough; `next64` joins two consecutive outputs
   (the first is the high half) for real01 and for ranges wider than 2^32. *)
local
  structure Core =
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

      (* Skip-ahead of the underlying LCG in O(log delta) (Brown, "Random
         number generation with arbitrary strides"; pcg_advance_lcg_64):
         compose the affine map x -> mult * x + inc with itself by repeated
         squaring. *)
      fun advance delta ((st, inc) : state) : state =
        let
          fun loop (d, accM, accP, curM, curP) =
            if d = 0w0 then (accM, accP)
            else
              let
                val (accM', accP') =
                  if W.andb (d, 0w1) = 0w1
                  then (W.* (accM, curM), W.+ (W.* (accP, curM), curP))
                  else (accM, accP)
              in
                loop (W.>> (d, 0w1), accM', accP',
                      W.* (curM, curM), W.* (W.+ (curM, 0w1), curP))
              end
          val (m, p) = loop (delta, 0w1, 0w0, mult, inc)
        in
          (W.+ (W.* (m, st), p), inc)
        end
    end

  structure H = PrngHelpers (Core)
in
  structure Pcg32 :> PCG32 =
  struct
    open H
    fun seedStream {seed, stream} = Core.seedSeq (seed, stream)
    val advance = Core.advance
    fun toWords ((st, inc) : state) = [st, inc]
    fun fromWords [st, inc] =
          if W.andb (inc, 0w1) = 0w1 then SOME ((st, inc) : state) else NONE
      | fromWords _ = NONE
  end
end

structure Prng =
struct
  structure SplitMix64 = SplitMix64
  structure Xoshiro256ss = Xoshiro256ss
  structure Xoshiro256pp = Xoshiro256pp
  structure Xoshiro256p = Xoshiro256p
  structure Xoroshiro128pp = Xoroshiro128pp
  structure Pcg32 = Pcg32
end
