(** Deterministic zero-dependency unit and property test runner. *)

(** Internal exception raised when a test assertion fails. *)
exception Assertion_failed of string

(** Outcome of a single named test case. *)
type test_case = {
  name : string;  (** Descriptive human-readable test case name. *)
  fn : unit -> unit;  (** Thunk executing assertions for the test case. *)
}

(** Creates a named [test_case] record.
    @param name Human-readable name of the test.
    @param fn Thunk executing the test assertions.
    @return Constructed [test_case] value. *)
let test name fn = { name; fn }

(** Fails the current test unconditionally with a diagnostic message.
    @param msg Diagnostic explanation of the failure.
    @return Never returns; raises an internal assertion exception. *)
let fail msg = raise (Assertion_failed msg)

(** Asserts that a boolean condition is [true].
    @param msg Context message displayed when [cond] is [false].
    @param cond Boolean condition under test.
    @return Unit when [cond] holds. *)
let assert_true ~msg cond =
  if not cond then fail (Printf.sprintf "%s: expected true, got false" msg)

(** Asserts that two values are equal under an explicit equality predicate.
    @param eq Equality predicate comparing expected and actual values.
    @param pp Formatter rendering values to strings on mismatch.
    @param msg Context label for failure diagnostics.
    @param expected Expected reference value.
    @param actual Actual computed value.
    @return Unit when [eq expected actual] is [true]. *)
let assert_equal ~eq ~pp ~msg expected actual =
  if not (eq expected actual) then
    fail
      (Printf.sprintf "%s:\x0a  expected: %s\x0a  actual:   %s" msg
         (pp expected) (pp actual))

(** Formats line-numbered string output for readable diff diagnostics.
    @param s Input string to render with numbered lines.
    @return Human-readable multi-line representation of [s]. *)
let format_lines s =
  let lines = String.split_on_char '\x0a' s in
  let rendered =
    List.mapi
      (fun idx line -> Printf.sprintf "    %03d | %S" (idx + 1) line)
      lines
  in
  String.concat "\x0a" rendered

(** Asserts that two strings are byte-for-byte identical, printing line diffs on mismatch.
    @param msg Context label for failure diagnostics.
    @param expected Expected string.
    @param actual Actual string.
    @return Unit when strings are identical. *)
let assert_string_eq ~msg expected actual =
  if not (String.equal expected actual) then
    fail
      (Printf.sprintf "%s: string mismatch\x0a  expected:\x0a%s\x0a  actual:\x0a%s"
         msg (format_lines expected) (format_lines actual))

(** Asserts that two integers are equal.
    @param msg Context label for failure diagnostics.
    @param expected Expected integer.
    @param actual Actual integer.
    @return Unit when integers are equal. *)
let assert_int_eq ~msg expected actual =
  assert_equal ~eq:Int.equal ~pp:Int.to_string ~msg expected actual

(** Asserts that two booleans are equal.
    @param msg Context label for failure diagnostics.
    @param expected Expected boolean.
    @param actual Actual boolean.
    @return Unit when booleans are equal. *)
let assert_bool_eq ~msg expected actual =
  assert_equal ~eq:Bool.equal ~pp:Bool.to_string ~msg expected actual

(** Unwraps an [Ok] result or fails the test with the formatted error.
    @param pp_err Formatter converting error values to diagnostic strings.
    @param msg Context label for failure diagnostics.
    @param res Result value expected to be [Ok _].
    @return Extracted payload inside [Ok]. *)
let assert_ok ~pp_err ~msg res =
  match res with
  | Ok v -> v
  | Error e ->
      fail (Printf.sprintf "%s: expected Ok, got Error (%s)" msg (pp_err e))

(** Unwraps an [Error] result or fails the test if [Ok] was produced.
    @param pp_ok Formatter converting unexpected [Ok] values to strings.
    @param msg Context label for failure diagnostics.
    @param res Result value expected to be [Error _].
    @return Extracted error payload inside [Error]. *)
let assert_err ~pp_ok ~msg res =
  match res with
  | Error e -> e
  | Ok v ->
      fail (Printf.sprintf "%s: expected Error, got Ok (%s)" msg (pp_ok v))

(** Deterministic 64-bit xorshift pseudo-random generator state for property tests. *)
type rng = {
  mutable state : int64;  (** Current non-zero 64-bit PRNG state. *)
}

(** Creates a deterministic PRNG seeded with an integer.
    @param seed Initial integer seed (mapped to a non-zero 64-bit state).
    @return Fresh deterministic [rng] state. *)
let make_rng seed =
  let base = Int64.of_int seed in
  let non_zero =
    if Int64.equal base 0L then 0x9E3779B97F4A7C15L else base
  in
  { state = non_zero }

(** Advances the xorshift64 state and returns the next 64-bit word.
    @param rng Mutable PRNG state to advance.
    @return Next pseudo-random 64-bit integer. *)
let next_u64 rng =
  let x = rng.state in
  let x = Int64.logxor x (Int64.shift_left x 13) in
  let x = Int64.logxor x (Int64.shift_right_logical x 7) in
  let x = Int64.logxor x (Int64.shift_left x 17) in
  rng.state <- x;
  x

(** Generates a deterministic integer in [[0, bound - 1]].
    @param rng Mutable PRNG state to advance.
    @param bound Exclusive positive upper bound.
    @return Pseudo-random integer in [[0, bound - 1]]. *)
let rng_int rng bound =
  let safe_bound = if bound <= 0 then 1 else bound in
  let raw = Int64.logand (next_u64 rng) 0x7FFFFFFFFFFFFFFFL in
  Int64.to_int (Int64.rem raw (Int64.of_int safe_bound))

(** Generates a deterministic ASCII identifier/trivia sample string of given length.
    @param rng Mutable PRNG state to advance.
    @param alphabet Non-empty string of candidate characters.
    @param len Desired output string length.
    @return Generated sample string. *)
let rng_string rng ~alphabet ~len =
  let alpha_len = String.length alphabet in
  if alpha_len = 0 || len <= 0 then ""
  else
    String.init len (fun _idx ->
        let pick = rng_int rng alpha_len in
        String.get alphabet pick)

(** Executes a named test suite and exits with non-zero status on any failure.
    @param suite_name Name of the test suite being executed.
    @param cases Ordered list of [test_case] items to run.
    @return Unit after all cases pass (or terminates process with exit code 1). *)
let run_suite suite_name cases =
  let failures = ref [] in
  let total = List.length cases in
  List.iter
    (fun tc ->
      try tc.fn () with
      | Assertion_failed msg -> failures := (tc.name, msg) :: !failures
      | exn ->
          failures :=
            (tc.name, Printf.sprintf "Uncaught exception: %s" (Printexc.to_string exn))
            :: !failures)
    cases;
  match List.rev !failures with
  | [] ->
      Printf.printf "[PASS] %s (%d/%d tests)\x0a%!" suite_name total total
  | errs ->
      List.iter
        (fun (name, msg) -> Printf.eprintf "[FAIL] %s :: %s\x0a  %s\x0a%!" suite_name name msg)
        errs;
      Printf.eprintf "[SUMMARY] %s: %d/%d failed\x0a%!" suite_name (List.length errs) total;
      exit 1
