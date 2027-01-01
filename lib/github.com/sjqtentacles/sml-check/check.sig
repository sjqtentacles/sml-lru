(* check.sig

   sml-check: QuickCheck-/Hedgehog-style property-based testing for the
   sjqtentacles Standard ML libraries.

   This library is a deliberate *delta* over `sml-test`'s built-in `Prop`
   substructure rather than a duplicate of it. `Test.Prop` carries shrinking
   as a separate `shrink : 'a -> 'a list` function bolted onto each
   generator, so its `map`/`bind`/`oneof`/`choose` necessarily DISCARD
   shrinking (`shrink = fn _ => []`) and lose the value printer. sml-check
   instead uses INTEGRATED, LAZY ROSE-TREE shrinking (the Hedgehog model):
   every generated value carries its own lazily-unfolded tree of strictly
   smaller candidates, so `map`/`bind`/`filter`/`suchThat` preserve shrinking
   for free and the real counterexample is always rendered.

   On top of integrated shrinking it adds the combinators `Prop` lacks
   (`frequency`/`sized`/`resize`/`suchThat`/`elements`/`vectorOf`/`option`/
   `tuple3`), `forAllShrink` with a user-supplied shrinker, and
   classify/label/collect coverage statistics -- all driven by the shared
   `sml-prng` SplitMix64 so seeds line up with the rest of the ecosystem, and
   with a `toTest` bridge so properties live in ordinary `sml-test` suites.

   Everything is pure and reproducible: a property is a function of an
   explicit `Word64.word` seed, so a given seed always yields the same cases,
   the same minimal counterexample, and byte-identical output on MLton and
   Poly/ML. *)

signature CHECK =
sig
  (* A 64-bit seed for the underlying sml-prng SplitMix64 stream. *)
  type seed = Word64.word

  (* ---- Lazy rose tree of shrink candidates --------------------------- *)

  (* A value paired with a LAZILY computed forest of strictly-smaller
     candidate values. This is the heart of integrated shrinking: every
     generated value carries its own shrink tree, so structure-preserving
     combinators keep shrinking automatically. Children are produced behind
     a thunk so only the branches actually explored during minimisation are
     ever forced. *)
  datatype 'a rose = Rose of 'a * (unit -> 'a rose list)

  val root     : 'a rose -> 'a
  val children : 'a rose -> 'a rose list
  val roseMap  : ('a -> 'b) -> 'a rose -> 'b rose

  (* A user-supplied shrinker: smaller candidates for a value. *)
  type 'a shrink = 'a -> 'a list

  (* The tree a shrinker unfolds to: x at the root, `shr x` below it, and so
     on. A shrinker may offer a value again (`fn n => [n div 2]` maps ~1 to
     ~1), so nothing is unfolded below depth 10000 and the tree is finite on
     every path. *)
  val roseUnfold : 'a shrink -> 'a -> 'a rose

  (* Monadic bind: the tree of `k x`, with first the outer shrinks (k re-run
     on each) and then the inner ones. An outer shrink on which k raises
     GenFailure is dropped. *)
  val roseBind : 'a rose -> ('a -> 'b rose) -> 'b rose

  (* ---- Generators ---------------------------------------------------- *)

  (* A size-parameterised, seeded generator of 'a values-with-shrink-trees.
     Pure: the same (size, seed) always produces the same tree. *)
  type 'a gen

  (* Raised when a generator cannot produce a value (see `filter`). `check`
     reports it as a Failed result; `generate` and `sampleN` let it escape. *)
  exception GenFailure of string

  (* Run a generator at an explicit size and seed, exposing the integrated
     shrink tree and the next seed. *)
  val generate : 'a gen -> int -> seed -> 'a rose * seed

  (* Draw `count` sample values (roots only) for demos/sanity checks. *)
  val sampleN : int -> seed -> 'a gen -> 'a list

  (* Functor / monad combinators -- all PRESERVE integrated shrinking. *)
  val map  : ('a -> 'b) -> 'a gen -> 'b gen
  val map2 : ('a -> 'b -> 'c) -> 'a gen -> 'b gen -> 'c gen
  val bind : 'a gen -> ('a -> 'b gen) -> 'b gen
  val pure : 'a -> 'a gen

  (* Strip a value's shrink tree (stop shrinking this component). *)
  val noShrink : 'a gen -> 'a gen

  (* Keep only values satisfying the predicate, by bounded resampling; the
     surviving value's shrink tree is pruned to satisfying candidates too.
     The size grows slowly from the requested one while values are rejected.
     Raises GenFailure when 1000 tries in a row are rejected. *)
  val filter   : ('a -> bool) -> 'a gen -> 'a gen
  val suchThat : 'a gen -> ('a -> bool) -> 'a gen   (* flip of filter *)

  (* ---- Writing a generator with its own shrink tree ------------------ *)

  (* A generator from a function of the size and a seed. The seed is derived
     from the generator's place in the stream, so it differs from the one
     passed to `generate`; the same case always gets the same seed. The tree
     should be finite: the shrink-step limit applies under `checkWith` only. *)
  val fromRose : (int -> seed -> 'a rose) -> 'a gen

  (* Keep the generated values, replace the shrink tree by `roseUnfold shr`. *)
  val shrinkWith : 'a shrink -> 'a gen -> 'a gen

  (* ---- Size control -------------------------------------------------- *)
  val sized   : (int -> 'a gen) -> 'a gen
  val resize  : int -> 'a gen -> 'a gen
  val getSize : int gen

  (* Run a generator at size `f size` (at 0 if that is negative). *)
  val scale : (int -> int) -> 'a gen -> 'a gen

  (* Build the generator only when it runs. Recursive generators need this:
     `fun tree () = ... delay tree ...` terminates, `... tree () ...` does not. *)
  val delay : (unit -> 'a gen) -> 'a gen

  (* ---- Primitive generators (with integrated shrinking) -------------- *)
  val bool      : bool gen                 (* shrinks true -> false *)
  val int       : int gen                  (* size-bounded, shrinks toward 0 *)
  val choose    : int * int -> int gen     (* uniform [lo,hi], shrinks toward 0/lo *)
  val intRange  : int * int -> int gen     (* alias of choose *)
  val real      : real gen                 (* in [0,1), shrinks toward 0.0 *)
  val realRange : real * real -> real gen
  val char      : char gen                 (* printable ASCII, shrinks toward 'a' *)
  val charRange : char * char -> char gen
  val string    : string gen
  val stringOf  : char gen -> string gen

  (* The same values as `choose (lo, hi)`, shrinking toward `origin`.
     Raises Domain unless lo <= origin <= hi. *)
  val chooseFrom : { lo : int, hi : int, origin : int } -> int gen

  (* The same values as `realRange (lo, hi)`, with a deeper shrink tree: the
     origin, the integer part, then points halving the distance to the
     origin. Raises Domain unless the bounds and hi - lo are finite and
     lo <= origin <= hi. *)
  val realFrom : { lo : real, hi : real, origin : real } -> real gen

  (* Words shrink toward 0w0 (word64Range toward lo). word64Range raises
     Domain if lo > hi. *)
  val word8       : Word8.word gen
  val word32      : Word32.word gen
  val word64      : Word64.word gen      (* one raw draw *)
  val word64Range : Word64.word * Word64.word -> Word64.word gen

  (* Uniform in [lo, hi] however wide; shrinks toward 0, or toward the bound
     nearest 0 when the range excludes it. Raises Domain if lo > hi. *)
  val intInfRange : IntInf.int * IntInf.int -> IntInf.int gen

  (* Character classes. digit, lower, upper, alpha and alphaNum shrink toward
     the first character of their class (#"0", #"a", #"A", #"a", #"a");
     ascii (0-127) and byteChar (0-255) shrink toward #"a". *)
  val digit    : char gen
  val lower    : char gen
  val upper    : char gen
  val alpha    : char gen
  val alphaNum : char gen
  val ascii    : char gen
  val byteChar : char gen

  (* A Unicode scalar value (0-0x10FFFF, never a surrogate): one of the four
     UTF-8 length classes with equal chance, then uniform in it. Shrinks
     numerically toward #"a" (97), stepping over the surrogates. *)
  val codePoint : int gen

  (* Well-formed UTF-8: 0..size code points from `codePoint`. *)
  val utf8String : string gen

  (* 0..size bytes, or exactly n (n < 0 counts as 0). *)
  val bytes      : Word8Vector.vector gen
  val bytesOfLen : int -> Word8Vector.vector gen

  (* ---- Combinators --------------------------------------------------- *)
  val elements       : 'a list -> 'a gen        (* uniform pick, shrinks toward first *)
  val oneof          : 'a gen list -> 'a gen
  val frequency      : (int * 'a gen) list -> 'a gen
  val option         : 'a gen -> 'a option gen  (* shrinks SOME x -> NONE *)
  val listOf         : 'a gen -> 'a list gen    (* length 0..size *)
  val listOfLen      : int -> 'a gen -> 'a list gen
  val vectorOf       : int -> 'a gen -> 'a list gen  (* alias of listOfLen *)
  val nonEmptyListOf : 'a gen -> 'a list gen
  val tuple2         : 'a gen * 'b gen -> ('a * 'b) gen
  val tuple3         : 'a gen * 'b gen * 'c gen -> ('a * 'b * 'c) gen
  val tuple4 : 'a gen * 'b gen * 'c gen * 'd gen -> ('a * 'b * 'c * 'd) gen
  val tuple5 : 'a gen * 'b gen * 'c gen * 'd gen * 'e gen
               -> ('a * 'b * 'c * 'd * 'e) gen
  val tuple6 : 'a gen * 'b gen * 'c gen * 'd gen * 'e gen * 'f gen
               -> ('a * 'b * 'c * 'd * 'e * 'f) gen

  (* The same values as `oneof` / `frequency` for the same seed, but the
     choice shrinks as well: a value from a later alternative also shrinks to
     what an earlier one makes of the same state (`oneof` and `frequency`
     never leave the alternative drawn). `weighted` never shrinks to an
     alternative of weight 0, and raises Domain on an empty list, a negative
     weight, or a total of 0. *)
  val choice   : 'a gen list -> 'a gen
  val weighted : (int * 'a gen) list -> 'a gen

  datatype ('a, 'b) either = Left of 'a | Right of 'b

  (* Left or Right with equal chance; a Right also shrinks to a Left. *)
  val either : 'a gen * 'b gen -> ('a, 'b) either gen

  (* recursive leaves nodes: one of `leaves` at size <= 1; otherwise one of
     `leaves @ nodes`, the nodes run at half the size, so nesting ends.
     Shrinks toward the leaves. Refer to the generator being defined through
     `delay`. Raises Domain if `leaves` is empty. *)
  val recursive : 'a gen list -> 'a gen list -> 'a gen

  (* ---- Collections --------------------------------------------------- *)

  (* The generators below shrink a list by removing all of it, then each
     aligned run of half, a quarter, ... of it, then single elements, and
     only then shrink the elements (`listOf` removes single elements only,
     and keeps doing so, so that its results do not change). *)

  (* Length uniform in [lo, hi], whatever the size; never shrinks below lo.
     Raises Domain if lo < 0 or lo > hi. *)
  val listOfRange : int * int -> 'a gen -> 'a list gen

  (* A subsequence: each element kept with chance 1/2. Shrinks by dropping. *)
  val sublist : 'a list -> 'a list gen

  (* A uniformly random reordering; shrinks toward the order given. *)
  val shuffle : 'a list -> 'a list gen

  (* A reordering of [0, ..., n-1]; shrinks toward that list. Raises Domain
     if n < 0. *)
  val permutation : int -> int list gen

  (* 0..size draws with repeats (under the given equality) removed, so often
     shorter than `listOf`; no shrink candidate has a repeat either. *)
  val uniqueListOf : ('a * 'a -> bool) -> 'a gen -> 'a list gen

  (* Key-value pairs with distinct keys. *)
  val assocList : ''k gen * 'v gen -> (''k * 'v) list gen

  (* 0..size elements. An array is built once per candidate: a property that
     updates it changes what the counterexample shows, so generate a vector
     and copy it when the code under test mutates. *)
  val vector : 'a gen -> 'a vector gen
  val array  : 'a gen -> 'a array gen

  (* ---- Properties ---------------------------------------------------- *)

  (* The testable outcome of one case, carrying classification labels. *)
  type prop
  val tt       : prop              (* passes, no labels *)
  val ff       : prop              (* fails, no labels *)
  val bool'    : bool -> prop      (* prop from a boolean *)
  val classify : bool -> string -> prop -> prop   (* tag the case if cond holds *)
  val label    : string -> prop -> prop           (* always tag the case;
                                                     a repeated tag counts once *)
  val collect  : string -> prop -> prop           (* tally a rendered value *)
  val collectWith : ('a -> string) -> 'a -> prop -> prop   (* render, then tally *)

  (* A case that does not count: it is neither a pass nor a failure, and is
     replaced by another one. Every ten discards of a run raise the size by
     one (up to the maximum), so a precondition that no small value meets,
     such as `length xs >= 3`, does not use the run up. `implies c p` is p when c holds, `discard`
     otherwise. Its argument is evaluated either way; use impliesLazy when
     the body must not run on a rejected value. *)
  val discard     : prop
  val implies     : bool -> prop -> prop
  val impliesLazy : bool -> (unit -> prop) -> prop

  (* Add a line printed under the counterexample if the case fails. *)
  val counterexample : string -> prop -> prop

  (* Equality that reports both sides ("left:  ..." and "right: ...") when
     it fails. *)
  val eq : (''a -> string) -> ''a * ''a -> prop

  (* cover pct cond name p: tag the case with `name` if cond holds, and
     require at least pct percent of the cases to be tagged; if fewer are,
     the run ends as InsufficientCoverage. pct is taken to one decimal, half
     a tenth rounding up (12.25 is 12.3), and held to 0..100. *)
  val cover : real -> bool -> string -> prop -> prop

  (* tabulate table values p: count each value in the named table; `report`
     prints one table per name, with each value's share of the table. *)
  val tabulate : string -> string list -> prop -> prop

  type property

  (* forAll gen show pred: holds iff `pred` holds for every generated value.
     On failure the value is shrunk via its INTEGRATED tree to a minimal
     counterexample, rendered with `show`. *)
  val forAll : 'a gen -> ('a -> string) -> ('a -> bool) -> property

  (* As forAll, but the body returns a classified `prop` for coverage stats. *)
  val forAllP : 'a gen -> ('a -> string) -> ('a -> prop) -> property

  (* As forAll, but minimisation uses an EXPLICIT user shrinker instead of
     the generator's integrated tree (QuickCheck-style). Shrinking stops
     after 10000 steps, so a shrinker that keeps offering a failing value
     cannot loop forever; the value reached by then is reported. *)
  val forAllShrink : 'a gen -> 'a shrink -> ('a -> string) -> ('a -> bool) -> property

  (* As forAllShrink, with a body that returns a `prop`. *)
  val forAllShrinkP : 'a gen -> 'a shrink -> ('a -> string) -> ('a -> prop) -> property

  (* Two or three generators, each with its printer; the counterexample is
     shown as "(a, b)" or "(a, b, c)". The P forms take a `prop` body. *)
  val forAll2  : 'a gen * ('a -> string) -> 'b gen * ('b -> string)
                 -> ('a * 'b -> bool) -> property
  val forAll2P : 'a gen * ('a -> string) -> 'b gen * ('b -> string)
                 -> ('a * 'b -> prop) -> property
  val forAll3  : 'a gen * ('a -> string) -> 'b gen * ('b -> string)
                 -> 'c gen * ('c -> string) -> ('a * 'b * 'c -> bool) -> property
  val forAll3P : 'a gen * ('a -> string) -> 'b gen * ('b -> string)
                 -> 'c gen * ('c -> string) -> ('a * 'b * 'c -> prop) -> property

  (* conjoin: every part must hold; the first failing part is reported.
     disjoin: one part must hold; if none does, all counterexamples are
     reported, joined by "; ". A part that discards makes the case a discard
     unless another part decides it. Each part draws from its own stream.
     conjoin [] passes and disjoin [] fails. The settings below (withTests,
     withMaxSize, expectFailure) are read from the outermost property only. *)
  val conjoin : property list -> property
  val disjoin : property list -> property

  (* Run this property for n cases, or up to this size, whatever the runner
     was asked for. `once` is `withTests 1`. Raise Domain on a negative. *)
  val withTests   : int -> property -> property
  val withMaxSize : int -> property -> property
  val once        : property -> property

  (* The property is expected to be false: the run succeeds at the first
     failing case, and fails if every case passes. *)
  val expectFailure : property -> property

  datatype result =
      Passed of { tests : int, labels : (string * int) list }
    | Failed of { counterexample : string
                , seed    : seed
                , shrinks : int
                , tests   : int }

  val defaultSeed     : seed
  val defaultNumTests : int
  val defaultMaxSize  : int   (* 100 *)

  (* The size of case i of n (1 <= i <= n) is
     1 + ((i - 1) * (maxSize - 1)) div (n - 1): 1 for the first case, maxSize
     for the last. A single case runs at maxSize. A run that discards cases
     adds one for every ten discards so far, up to maxSize. *)

  (* Run a property over `numTests` cases from `seed`. Pure & reproducible.
     Raises Domain if numTests < 0. If the generator raises GenFailure the
     result is Failed, with the counterexample "<generator failed: ...>".
     Gives up, as a Failed result, after ten discards per test asked for
     (at least 1000). *)
  val check      : { seed : seed, numTests : int } -> property -> result
  val quickCheck : property -> result   (* check with the defaults *)

  (* A deterministic, multi-line human-readable rendering of a result. *)
  val report : result -> string

  (* ---- Configurable runs, with everything a run can tell ------------- *)

  (* `result` above is kept as it was. `checkWith` returns an `outcome`,
     which also carries discards, coverage, tables, the exception a body
     raised, and what is needed to replay the failing case alone. *)

  type config =
    { seed       : seed
    , numTests   : int
    , maxSize    : int   (* size of the last case *)
    , maxShrinks : int   (* shrink steps before the value reached is reported *)
    , maxDiscard : int } (* discards tolerated before the run gives up *)

  (* defaultSeed, 100 tests, size 100, 10000 shrinks, 1000 discards. *)
  val defaultConfig : config

  type stats =
    { seed      : seed
    , tests     : int                    (* cases that passed *)
    , discarded : int
    , labels    : (string * int) list    (* as in Passed *)
    , coverage  : { label : string
                  , required : int       (* tenths of a percent *)
                  , count : int } list   (* by label *)
    , tables    : (string * (string * int) list) list }   (* by name *)

  type failure =
    { counterexample : string
    , notes     : string list     (* `counterexample` lines, outermost first *)
    , exn       : string option   (* the exception the body raised on the
                                     counterexample: its name, with the
                                     message for Fail and Test.TestFailure *)
    , seed      : seed            (* the run's seed *)
    , caseSeed  : seed            (* the failing case's own seed ... *)
    , size      : int             (* ... and size: see `recheck` *)
    , shrinks   : int
    , tests     : int             (* the failing case's number *)
    , discarded : int }

  datatype outcome =
      Success of stats
    | Failure of failure
    | GaveUp of stats                 (* more than maxDiscard discards *)
    | InsufficientCoverage of stats   (* a `cover` requirement was missed *)
    | NoExpectedFailure of stats      (* expectFailure, and nothing failed *)
    | FailedAsExpected of failure     (* expectFailure, and a case failed *)

  (* Success and FailedAsExpected. *)
  val isSuccess : outcome -> bool

  (* Run a property. With `defaultConfig` the cases are those of
     `quickCheck`. Unlike `check`, the shrink-step limit also applies to
     integrated shrinking. Raises Domain if a count in the config is
     negative. *)
  val checkWith : config -> property -> outcome

  (* Run the one case a failure names, at most 10000 shrink steps. The
     outcome is Failure (with seed = caseSeed and tests = 1), Success, or
     GaveUp if the case is a discard. Raises Domain if size < 0. *)
  val recheck : { caseSeed : seed, size : int } -> property -> outcome

  (* As `report`, and the same text for a plain pass; a failure also shows
     its notes, the exception, and the `recheck` argument that replays it. *)
  val reportOutcome : outcome -> string

  (* The `result` that `check` gives for this outcome: Passed for the two
     successes, otherwise Failed, with any notes appended to the
     counterexample on lines of their own and "<gave up: ...>",
     "<insufficient coverage: ...>" or "<expected a failure, ...>" as the
     counterexample of the outcomes that have none. *)
  val toResult : outcome -> result

  (* ---- Bridge into sml-test suites ----------------------------------- *)

  (* Wrap a property as an ordinary `Test.test`, checked with the defaults;
     on failure raises `Test.TestFailure` with the shrunk counterexample,
     shrink count and seed so the failure reproduces exactly. *)
  val toTest : string -> property -> Test.test

  (* As toTest, run by `checkWith`; the failure text also names the
     exception and the `recheck` argument. *)
  val toTestWith : config -> string -> property -> Test.test

  (* ---- Printers ------------------------------------------------------ *)

  (* Renderings for `forAll`, the same under both compilers. All but `real`
     are in SML syntax. *)
  structure Show :
  sig
    val int    : int -> string            (* ~5 *)
    val bool   : bool -> string
    val unit   : unit -> string
    val char   : char -> string           (* #"a", escaped as in SML *)
    val string : string -> string         (* "a\n", escaped as in SML *)
    val word64 : Word64.word -> string    (* 0wx1F *)
    val real   : real -> string           (* fixed-point with the fewest
                                             decimals, up to 15, that read
                                             back equal: 0.5, 30, ~2.25; else
                                             17 significant digits in E
                                             notation: 3.3333333333333331E~1;
                                             nan, inf, ~inf. Reads back equal
                                             with Real.fromString; not an SML
                                             literal (30, not 30.0). *)
    val list   : ('a -> string) -> 'a list -> string      (* [1, 2] *)
    val vector : ('a -> string) -> 'a vector -> string    (* #[1, 2] *)
    val option : ('a -> string) -> 'a option -> string    (* SOME 1, NONE *)
    val pair   : ('a -> string) * ('b -> string) -> 'a * 'b -> string
    val triple : ('a -> string) * ('b -> string) * ('c -> string)
                 -> 'a * 'b * 'c -> string
    val record : (string * string) list -> string         (* {x = 1, y = 2} *)
  end
end
