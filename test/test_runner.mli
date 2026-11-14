(** Deterministic zero-dependency unit and property test runner. *)

(** Outcome of a single named test case. *)
type test_case = {
  name : string;  (** Descriptive human-readable test case name. *)
  fn : unit -> unit;  (** Thunk executing assertions for the test case. *)
}

(** Creates a named [test_case] record.
    @param name Human-readable name of the test.
    @param fn Thunk executing the test assertions.
    @return Constructed [test_case] value. *)
val test : string -> (unit -> unit) -> test_case

(** Fails the current test unconditionally with a diagnostic message.
    @param msg Diagnostic explanation of the failure.
    @return Never returns; raises an internal assertion exception. *)
val fail : string -> 'a

(** Asserts that a boolean condition is [true].
    @param msg Context message displayed when [cond] is [false].
    @param cond Boolean condition under test.
    @return Unit when [cond] holds. *)
val assert_true : msg:string -> bool -> unit

(** Asserts that two values are equal under an explicit equality predicate.
    @param eq Equality predicate comparing expected and actual values.
    @param pp Formatter rendering values to strings on mismatch.
    @param msg Context label for failure diagnostics.
    @param expected Expected reference value.
    @param actual Actual computed value.
    @return Unit when [eq expected actual] is [true]. *)
val assert_equal :
  eq:('a -> 'a -> bool) ->
  pp:('a -> string) ->
  msg:string ->
  'a ->
  'a ->
  unit

(** Asserts that two strings are byte-for-byte identical, printing line diffs on mismatch.
    @param msg Context label for failure diagnostics.
    @param expected Expected string.
    @param actual Actual string.
    @return Unit when strings are identical. *)
val assert_string_eq : msg:string -> string -> string -> unit

(** Asserts that two integers are equal.
    @param msg Context label for failure diagnostics.
    @param expected Expected integer.
    @param actual Actual integer.
    @return Unit when integers are equal. *)
val assert_int_eq : msg:string -> int -> int -> unit

(** Asserts that two booleans are equal.
    @param msg Context label for failure diagnostics.
    @param expected Expected boolean.
    @param actual Actual boolean.
    @return Unit when booleans are equal. *)
val assert_bool_eq : msg:string -> bool -> bool -> unit

(** Unwraps an [Ok] result or fails the test with the formatted error.
    @param pp_err Formatter converting error values to diagnostic strings.
    @param msg Context label for failure diagnostics.
    @param res Result value expected to be [Ok _].
    @return Extracted payload inside [Ok]. *)
val assert_ok :
  pp_err:('e -> string) -> msg:string -> ('a, 'e) result -> 'a

(** Unwraps an [Error] result or fails the test if [Ok] was produced.
    @param pp_ok Formatter converting unexpected [Ok] values to strings.
    @param msg Context label for failure diagnostics.
    @param res Result value expected to be [Error _].
    @return Extracted error payload inside [Error]. *)
val assert_err :
  pp_ok:('a -> string) -> msg:string -> ('a, 'e) result -> 'e

(** Deterministic 64-bit xorshift pseudo-random generator state for property tests. *)
type rng = {
  mutable state : int64;  (** Current non-zero 64-bit PRNG state. *)
}

(** Creates a deterministic PRNG seeded with an integer.
    @param seed Initial integer seed (mapped to a non-zero 64-bit state).
    @return Fresh deterministic [rng] state. *)
val make_rng : int -> rng

(** Generates a deterministic integer in [[0, bound - 1]].
    @param rng Mutable PRNG state to advance.
    @param bound Exclusive positive upper bound.
    @return Pseudo-random integer in [[0, bound - 1]]. *)
val rng_int : rng -> int -> int

(** Generates a deterministic ASCII identifier/trivia sample string of given length.
    @param rng Mutable PRNG state to advance.
    @param alphabet Non-empty string of candidate characters.
    @param len Desired output string length.
    @return Generated sample string. *)
val rng_string : rng -> alphabet:string -> len:int -> string

(** Executes a named test suite and exits with non-zero status on any failure.
    @param suite_name Name of the test suite being executed.
    @param cases Ordered list of [test_case] items to run.
    @return Unit after all cases pass (or terminates process with exit code 1). *)
val run_suite : string -> test_case list -> unit
