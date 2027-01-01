(* prng.sig

   Seedable, deterministic, byte-identical pseudo-random number generators.

   All generators are pure: `next` maps a state to an output word and the
   successor state, so streams are reproducible and referentially transparent.
   All arithmetic is on `Word64.word` (masked), giving identical streams on
   MLton and Poly/ML.

   `splitmix64`, `xoshiro256**`, and `pcg32` reproduce their published
   reference output vectors exactly.

   Signatures, from least to most:
     RANDOM      the original seven-value interface (unchanged);
     RANDOM_EXT  RANDOM plus further uniform draws and selection; what the
                 RandomCore functor gives any generator;
     RANDOM_GEN  RANDOM_EXT plus state export/import; every built-in
                 generator has it;
     XOSHIRO256  RANDOM_GEN plus jumps (the three xoshiro256 generators);
     PCG32       RANDOM_GEN plus stream selection and skip-ahead.

   None of these generators is cryptographically secure: an observer of a few
   outputs can reconstruct the state. Do not use them for keys, tokens or
   anything an adversary must not predict. *)

signature RANDOM =
sig
  type state
  type word = Word64.word

  (* Seed a generator from a single 64-bit value. *)
  val seed : Word64.word -> state

  (* Core step: an output word and the next state. Pcg32 outputs 32 bits,
     zero-extended; its real01, and its intRange over more than 2^32 values,
     join two outputs per draw into 64 bits, the first as the high half.
     Xoshiro256p also takes two outputs where it needs more than 53 bits
     (intRange/wordBelow over more than 2^53 values, and bytes): the high 53
     bits of the first above the high 11 of the second. *)
  val next : state -> word * state

  (* Derived helpers (all pure: thread the returned state). *)

  (* A real in [0, 1): 53 uniform bits divided by 2^53. A 64-bit generator
     gives the top 53 bits of one output; Pcg32 gives the top 53 bits of two
     joined outputs. *)
  val real01 : state -> real * state

  (* A boolean: the top bit of one output (bit 63 of a 64-bit output, bit 31
     of a Pcg32 output). *)
  val bool : state -> bool * state

  (* An int uniformly in [lo, hi] (inclusive). Requires lo <= hi (raises
     Domain otherwise). Uses rejection sampling so the distribution is
     unbiased. `intRange (x, x)` is x and draws nothing. *)
  val intRange : int * int -> state -> int * state

  (* The first n output words as a list (and the resulting state).
     Raises Domain if n < 0. *)
  val words : int -> state -> word list * state

  (* Fisher-Yates shuffle of a list; a permutation of the input. *)
  val shuffle : 'a list -> state -> 'a list * state
end

(* RANDOM plus further uniform draws and uniform selection. Everything here is
   derived from the generator's outputs alone, so `RandomCore` provides it for
   any generator. All functions are pure. *)
signature RANDOM_EXT =
sig
  include RANDOM

  (* 32 uniform bits: the high half of one 64-bit output; the raw output of
     Pcg32. (For a client generator built with PrngHelpers and fewer than 32
     bits per output: the high half of its `next64`.) *)
  val word32 : state -> Word32.word * state

  (* A word uniformly in [0, n), unbiased (rejection sampling). Raises Domain
     if n = 0w0. `wordBelow 0w1` is 0w0 and draws nothing. For every k >= 1,
     `intRange (0, k - 1)` and `wordBelow (Word64.fromInt k)` return the same
     number and the same state. *)
  val wordBelow : Word64.word -> state -> Word64.word * state

  (* n uniform bytes: the generator's outputs serialised little-endian, in
     the order drawn. Exactly how many outputs `bytes n` consumes:
       64-bit generators   eight bytes per output:  ceil (n / 8) outputs;
       Pcg32               four bytes per output:   ceil (n / 4) outputs
                           (the same bytes as pcg32_random_r results written
                           little-endian one after another);
       Xoshiro256p         eight bytes per 64-bit draw of two outputs (see
                           `next`):                 2 * ceil (n / 8) outputs.
     When n is not a multiple of the group size, the last group keeps its low
     bytes and the rest of that one draw is dropped; `bytes 0` draws nothing.
     So `bytes (a + b)` equals `bytes a` followed by `bytes b` only when a is
     a multiple of the group size. Raises Domain if n < 0. *)
  val bytes : int -> state -> Word8Vector.vector * state

  (* A real uniformly in [lo, hi], as lo + (hi - lo) * u with u from `real01`.
     hi itself can occur only through rounding. When hi - lo overflows (for
     example (~maxFinite, maxFinite)) the result is lo * (1 - u) + hi * u
     instead, which cannot overflow. `realRange (x, x)` is x and draws
     nothing. Raises Domain unless lo <= hi and both are finite. *)
  val realRange : real * real -> state -> real * state

  (* A real in the open interval (0, 1): (2k + 1) / 2^53 for a uniform 52-bit
     k, so never 0.0 and never 1.0; safe to pass to Math.ln. Consumes the same
     outputs as `real01`. *)
  val real01Open : state -> real * state

  (* A uniformly chosen element. Raises Empty on a zero-length vector. A
     one-element vector draws nothing. *)
  val choose : 'a vector -> state -> 'a * state

  (* `sample k v`: k elements of v at k distinct positions, drawn without
     replacement (partial Fisher-Yates), in draw order; every ordered
     selection is equally likely. Raises Domain if k < 0 or k > length v. *)
  val sample : int -> 'a vector -> state -> 'a vector * state

  (* A uniform permutation of 0 .. n-1. Raises Domain if n < 0. *)
  val permutation : int -> state -> int vector * state

  (* Fisher-Yates shuffle of a vector. Draws exactly as `shuffle` does, so on
     the same state it yields the same order and the same final state. *)
  val shuffleVector : 'a vector -> state -> 'a vector * state
end

(* RANDOM_EXT plus export and import of the generator state, for
   checkpointing a run and for starting from an explicit reference state. *)
signature RANDOM_GEN =
sig
  include RANDOM_EXT

  (* The state as words: SplitMix64 [s]; the xoshiro256 generators
     [s0, s1, s2, s3]; Xoroshiro128pp [s0, s1]; Pcg32 [state, increment]. *)
  val toWords : state -> Word64.word list

  (* The inverse of `toWords`: `fromWords (toWords s)` is `SOME s'` where s'
     continues exactly as s. NONE for a list of the wrong length and for a
     state the generator cannot be in: all words zero (xoshiro, xoroshiro),
     an even increment (Pcg32). The words are used as given, not mixed, so
     prefer `seed` unless you are restoring a state. *)
  val fromWords : Word64.word list -> state option
end

(* The xoshiro256 family (Blackman & Vigna): one state transition, three
   output functions. The jumps give non-overlapping substreams. *)
signature XOSHIRO256 =
sig
  include RANDOM_GEN

  (* The state 2^128 steps ahead: as if `next` were called 2^128 times. *)
  val jump : state -> state

  (* The state 2^192 steps ahead. *)
  val longJump : state -> state
end

(* PCG XSH-RR 64/32 (O'Neill) with selectable stream and O(log n) skip. *)
signature PCG32 =
sig
  include RANDOM_GEN

  (* Seed on a chosen stream, as pcg32_srandom_r (initstate, initseq).
     `seed w` is `seedStream {seed = w, stream = 0w54}`. Different streams
     give different sequences; the top bit of `stream` is ignored (the
     increment is stream * 2 + 1 modulo 2^64). *)
  val seedStream : {seed : Word64.word, stream : Word64.word} -> state

  (* `advance n s` is s after n calls of `next`, computed in O(log n). The
     period is 2^64, so `advance (0w0 - k)` steps back k outputs. *)
  val advance : Word64.word -> state -> state
end
