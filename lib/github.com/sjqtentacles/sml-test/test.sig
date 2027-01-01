(* test.sig

   A small, dependency-free test framework for the sjqtentacles SML libraries.
   It supersedes the hand-rolled `Harness` that each library used to carry:
   tests are first-class values grouped into named suites, assertions raise a
   distinguished `TestFailure`, and `run` executes everything, prints
   TAP-like output, and reports a final summary. `runWith` hands the same
   report to a function instead of printing it, and `runTap14` writes
   TAP version 14.

   Output is plain text and deterministic -- identical across MLton and
   Poly/ML -- so runs under the two compilers can be diffed directly.

   The `Prop` substructure adds QuickCheck-style property testing on top of a
   self-contained, splittable SplitMix64 generator (no external RNG
   dependency). A failing property shrinks its counterexample toward a minimal
   failing case and prints the seed so failures reproduce exactly. *)

signature TEST =
sig
  (* ---- Failure signalling -------------------------------------------- *)

  (* Raised by the assertion combinators below. `run` catches it (and any
     other exception) per-test and reports the test as failed; the carried
     string is the failure detail printed in the report. *)
  exception TestFailure of string

  (* ---- Model -------------------------------------------------------- *)

  type test
  type suite

  (* A single named test. The body runs for effect and signals failure by
     raising (TestFailure for assertion failures, or anything else). *)
  val test  : string -> (unit -> unit) -> test

  (* A named group of tests. *)
  val suite : string -> test list -> suite

  (* skip reason t: `t` is not run; it is reported as
     "ok N - name # SKIP reason" and counted as skipped.
     todo reason t: `t` is run and expected to fail. A failure is reported as
     "not ok N - name # TODO reason" and counted as skipped, not as failed; a
     pass is reported as "ok N - name # TODO reason" and counted as passed.
     only t: marks `t`. When a run contains a marked test, every unmarked
     test is skipped (reason "not marked only").
     The marks combine; of `skip` and `todo` the one applied last wins, and a
     skipped test stays skipped even when it is marked `only`. *)
  val skip : string -> test -> test
  val todo : string -> test -> test
  val only : test -> test

  (* ---- Assertions (for use inside a test body) ----------------------- *)

  (* Fail the test with the given reason: raises TestFailure. *)
  val fail : string -> 'a

  (* Fail unless the condition holds. *)
  val assert    : bool -> unit
  (* As `assert`, but with a caller-supplied failure message. *)
  val assertMsg : string -> bool -> unit

  (* Equality assertions over an equality type, taking (expected, actual). *)
  val assertEq  : ''a * ''a -> unit
  val assertNeq : ''a * ''a -> unit

  (* Succeeds iff forcing the thunk raises some exception. *)
  val assertRaises : (unit -> 'a) -> unit

  (* assertNear (expected, actual, epsilon): fail unless
     |expected - actual| <= epsilon. NaNs never compare near, and neither
     do infinities, not even to themselves (inf - inf is NaN): compare those
     with `assertEqBy Real.==`. *)
  val assertNear : real * real * real -> unit

  (* assertNearRel (expected, actual, tolerance): fail unless
     |expected - actual| <= tolerance * max (|expected|, |actual|).
     NaNs and infinities never compare near, and neither do two finite
     values whose difference overflows (1E308 and ~1E308). *)
  val assertNearRel : real * real * real -> unit

  (* Equality assertions whose failure reason shows both values:
     "expected <e>, got <a>". assertEqWith prints with the given function;
     assertEqBy also takes the equality, for types without `=`. *)
  val assertEqWith : (''a -> string) -> ''a * ''a -> unit
  val assertEqBy   : ('a * 'a -> bool) -> ('a -> string) -> 'a * 'a -> unit
  val assertEqInt  : int * int -> unit
  val assertEqBool : bool * bool -> unit

  (* Strings are shown quoted and escaped as SML literals, followed by
     "(first difference at index i)"; i counts from 0, and is the length of
     the shorter string when one is a prefix of the other. *)
  val assertEqString : string * string -> unit

  (* The reason names the first index at which the lists differ, the two
     elements there ("end of list" where one list has ended) and both
     lengths. *)
  val assertEqList : (''a -> string) -> ''a list * ''a list -> unit

  (* The reason names the first differing offset, the two bytes there, both
     lengths, and both vectors in upper-case hex. *)
  val assertBytes : Word8Vector.vector * Word8Vector.vector -> unit

  (* Succeeds iff forcing the thunk raises an exception the predicate
     accepts. Any other exception fails the test and is named in the reason
     (see `exnText`). *)
  val assertRaisesWith : (exn -> bool) -> (unit -> 'a) -> unit

  (* assertSome returns the value inside SOME and fails on NONE.
     assertNone fails on SOME x, showing x with the given function. *)
  val assertSome : 'a option -> 'a
  val assertNone : ('a -> string) -> 'a option -> unit

  (* A rendering of an exception that is the same under every compiler:
     "Fail: <message>", "TestFailure: <reason>", "Io: <file name>",
     "SysErr: <message>", and for any other exception its name. *)
  val exnText : exn -> string

  (* ---- Property-based testing --------------------------------------- *)

  structure Prop :
  sig
    (* A splittable, seeded generator of 'a. Generators are pure: they map a
       seed to a value, so the same seed always yields the same value. *)
    type 'a gen

    (* A property: a generator paired with a predicate to check on each
       generated value, plus the machinery to shrink a failing value. *)
    type property

    structure Gen :
    sig
      type 'a t = 'a gen

      (* Functor / monad combinators for building generators. *)
      val map  : ('a -> 'b) -> 'a gen -> 'b gen
      val bind : 'a gen -> ('a -> 'b gen) -> 'b gen
      val pure : 'a -> 'a gen

      (* Primitive generators. *)
      val int      : int gen                    (* small ints, both signs *)
      val intRange : int * int -> int gen        (* uniform in [lo, hi] *)
        (* raises Domain if lo > hi or if hi - lo >= 2^64 *)
      val real     : real gen                    (* in [0, 1) *)
      val bool     : bool gen
      val char     : char gen                    (* printable ASCII *)
      val string   : string gen                  (* short printable string *)

      (* More primitives. Each raises Domain if its range is empty
         (lo > hi); realRange also if a bound is not finite. *)
      val word8       : Word8.word gen           (* shown as 0wxFF *)
      val word64      : Word64.word gen          (* shown as 0wx...; any word *)
      val intInfRange : IntInf.int * IntInf.int -> IntInf.int gen
        (* uniform in [lo, hi], of any width; draws the same values as
           `intRange` when the bounds fit an int *)
      val realRange   : real * real -> real gen
        (* in [lo, hi]; the same bits under every compiler, also for the
           bounds ~0.0 and 0.0, which draw +0.0 *)
      val charRange   : char * char -> char gen  (* uniform in [lo, hi] *)
      val stringOf    : char gen -> string gen   (* length 0..7 *)
      val stringOfRange : int * int -> string gen
        (* printable ASCII, length in [lo, hi]; `string` is (0, 7).
           Domain if lo < 0 or lo > hi *)
      val bytes       : int * int -> Word8Vector.vector gen
        (* length in [lo, hi], shown in hex; Domain as stringOfRange *)

      (* Containers / composition. *)
      val list   : 'a gen -> 'a list gen          (* short list *)
      val tuple2 : 'a gen * 'b gen -> ('a * 'b) gen
      val oneof  : 'a gen list -> 'a gen          (* pick a sub-generator *)
      val choose : 'a list -> 'a gen              (* pick an element *)

      val tuple3 : 'a gen * 'b gen * 'c gen -> ('a * 'b * 'c) gen
      val option : 'a gen -> 'a option gen        (* NONE one time in four *)
      val vector : 'a gen -> 'a vector gen        (* as `list`; shown #[..] *)

      (* Lists with a length in [lo, hi]; `list` is listOfRange (0, 5),
         nonEmptyList is (1, 5) and listOfLength n is (n, n). Shrinking never
         goes below lo. Domain if lo < 0 or lo > hi.
         A list of more than 8 elements is first offered without runs of
         n/2, n/4, ... elements, so its length shrinks in few steps. Even so,
         every step builds and tries on the order of n candidates of n
         elements, and a failing value can need n steps: about n^3 work, a
         fraction of a second at 150 elements and a minute at 1,000. `check`
         and `propTest` shrink without limit, so check long ranges (this
         applies to stringOfRange and bytes too) with `checkWith` or
         `propTestWith` and a `maxShrinks`. *)
      val listOfRange  : int * int -> 'a gen -> 'a list gen
      val listOfLength : int -> 'a gen -> 'a list gen
      val nonEmptyList : 'a gen -> 'a list gen

      (* union gs draws exactly what `oneof gs` draws, but its values can be
         shown and shrunk: it prints with the first sub-generator's printer
         and offers every sub-generator's shrink candidates, so the
         sub-generators should agree on what a valid value is. Where their
         ranges are disjoint a value only shrinks inside the range it came
         from or into an earlier one: over intRange (10, 20) and
         intRange (100, 200), "n < 12" is reported as 100, not 12.
         frequency is the weighted form: a sub-generator is picked with
         probability weight / total. Domain if the list is empty, a weight is
         negative, or all weights are 0. *)
      val union     : 'a gen list -> 'a gen
      val frequency : (int * 'a gen) list -> 'a gen

      (* elements show xs draws exactly what `choose xs` draws, prints with
         `show`, and shrinks toward the head of the list. A value is located
         in the list by its printed form. Domain if the list is empty. *)
      val elements : ('a -> string) -> 'a list -> 'a gen

      (* What a generator is made of. `map`, `bind`, `pure`, `oneof` and
         `choose` have no way to print or shrink their values: they print a
         placeholder (<mapped>, <bound>, <?>, <oneof>, <choose>) and never
         shrink. withShow and withShrink supply the missing piece; imap is
         `map` with an inverse, and keeps both by going through the
         pre-image (so a value is printed as its pre-image unless withShow
         says otherwise). *)
      val withShow   : ('a -> string) -> 'a gen -> 'a gen
      val withShrink : ('a -> 'a list) -> 'a gen -> 'a gen
      val imap       : ('a -> 'b) * ('b -> 'a) -> 'a gen -> 'b gen

      (* The value a generator draws from a seed, the candidates it would try
         in place of a failing value (simplest first), and its printer. *)
      val sample : 'a gen -> Word64.word -> 'a
      val shrink : 'a gen -> 'a -> 'a list
      val show   : 'a gen -> 'a -> string
    end

    (* forAll gen pred: the property "pred holds for every generated value".
       On failure the offending value is shrunk and reported. *)
    val forAll : 'a gen -> ('a -> bool) -> property

    (* forAllShow gen show pred: as forAll, printing the counterexample with
       `show` instead of the generator's printer.
       forAllUnit gen body: the property "body returns for every generated
       value", so that the body can use the assertions above.
       These two say more than forAll when they fail: the reason is appended
       to the counterexample -- "[1,0] (values differ)" for a TestFailure,
       "0 (raised Div)" for any other exception (see `exnText`) -- and an
       exception raised while generating a value is reported as the
       counterexample "<exception Div while generating>" instead of escaping
       from `check`. forAll itself reports as it always has: a predicate that
       raises counts as false, with no reason given. *)
    val forAllShow : 'a gen -> ('a -> string) -> ('a -> bool) -> property
    val forAllUnit : 'a gen -> ('a -> unit) -> property

    (* The outcome of checking a property: either every case passed, or a
       (shrunk) counterexample was found, described as a string together with
       the seed that produced the original failure. *)
    datatype result =
        Passed of int                       (* number of cases checked *)
      | Failed of { counterexample : string (* shown, post-shrink *)
                  , seed : Word64.word       (* seed of the run *)
                  , shrinks : int }          (* shrink steps applied *)

    (* Run a property over `numTests` cases starting at the given seed.
       Pure and reproducible: the same seed yields the same result. *)
    val check : Word64.word -> property -> result

    (* As `check`, with the number of cases and a limit on shrink steps
       chosen by the caller (`check` runs `numTests` cases and shrinks without
       limit). `testsRun` counts the cases checked, the failing one included,
       so on failure it is the 1-based index of the failing case. Raises
       Domain if numTests or maxShrinks is negative. *)
    val checkWith : { seed : Word64.word, numTests : int, maxShrinks : int }
                    -> property -> { result : result, testsRun : int }

    (* The fixed default seed used when a property is run as a test, so runs
       are reproducible. *)
    val defaultSeed : Word64.word

    (* Number of random cases checked per property. *)
    val numTests : int
  end

  (* Wrap a property as a test. The property is checked over `Prop.numTests`
     cases starting from `Prop.defaultSeed`; on failure the shrunk
     counterexample and the seed are reported via TestFailure. *)
  val propTest : string -> Prop.property -> test

  (* As propTest, checked with `Prop.checkWith`. The failure reason also
     says which case failed:
     "property falsified: 50 (after 3 tests, 7 shrinks, seed ...)". *)
  val propTestWith : { seed : Word64.word, numTests : int, maxShrinks : int }
                     -> string -> Prop.property -> test

  (* ---- Running ------------------------------------------------------- *)

  (* Execute every test in every suite. Prints TAP-like "ok"/"not ok" lines
     and a final "<p> passed, <f> failed" summary (followed by
     ", <s> skipped" when tests were skipped). Returns true iff no test
     failed. In names and failure reasons, line breaks are printed as
     \n and \r, and `\` and `#` as `\\` and `\#`; a reason that starts with
     TODO or SKIP is preceded by "failed: ", so that it is not read as a TAP
     directive. Catches TestFailure and any other exception per-test, so
     one failing test never aborts the run. *)
  val run : suite list -> bool

  (* The line `run` prints for one test, without the final newline: its number,
     its name, and the failure reason (NONE if it passed). *)
  val resultLine : int * string * string option -> string

  (* ---- Running, with the report in the caller's hands ---------------- *)

  (* What a run did. `skipped` counts tests that were not run (`skip`, or
     unmarked beside an `only`) and `todo` tests that failed. `failures`
     lists the failed tests in order, with the reason as raised (unescaped). *)
  type summary =
    { passed : int, failed : int, skipped : int
    , failures : { suite : string, name : string, reason : string } list }

  (* runWith {emit, filter, failFast} suites: as `run`, except that
     - each piece of the report is passed to `emit` instead of printed (the
       pieces, concatenated, are the text `run` prints);
     - only tests for which `filter (suiteName ^ "/" ^ testName)` holds take
       part; the others are neither run, numbered nor counted, and a suite
       left with no test loses its header;
     - with `failFast`, nothing is run after the first failure (the summary
       line still follows);
     - an exception other than TestFailure is described with `exnText`:
       "unexpected exception: Fail: kaboom", where `run` prints only the
       name, "unexpected exception: Fail". *)
  val runWith : { emit : string -> unit, filter : string -> bool
                , failFast : bool } -> suite list -> summary

  (* As runWith, but the report is TAP version 14: the version line, the
     plan "1..N", a test point "ok N - suite: name" or "not ok ..." for each
     test (with a "# SKIP reason" or "# TODO reason" directive where it
     applies), and after each "not ok" a YAML block giving `message` and
     `suite`. The totals follow as three comment lines. With `failFast` a
     failure is followed by a "Bail out!" line. *)
  val runTap14 : { emit : string -> unit, filter : string -> bool
                 , failFast : bool } -> suite list -> summary
end
