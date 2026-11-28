(** Unit and integration tests for [check_doc_coverage] and [check_coverage] quality gates. *)

(** Creates a temporary directory inside the current test sandbox.
    @param prefix Directory name prefix.
    @return Path to the newly created temporary directory. *)
let make_temp_dir prefix =
  let path =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "%s_%d_%d" prefix (Unix.getpid ()) (Random.bits ()))
  in
  Unix.mkdir path 0o755;
  path

(** Writes string [content] to [path].
    @param path Destination file path.
    @param content Full text to write.
    @return Unit. *)
let write_file path content =
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

(** Runs an external command and returns its exit code and combined output.
    @param prog Executable path.
    @param args Argument list (excluding [prog]).
    @return Pair [(exit_code, combined_output)]. *)
let run_cmd prog args =
  let out_file = Filename.temp_file "cdd_qt_out" ".log" in
  let quoted =
    String.concat " " (List.map Filename.quote (prog :: args))
    ^ " > " ^ Filename.quote out_file ^ " 2>&1"
  in
  let code = Sys.command quoted in
  let ic = open_in_bin out_file in
  let len = in_channel_length ic in
  let output = really_input_string ic len in
  close_in ic;
  Sys.remove out_file;
  (code, output)

(** Verifies that [check_doc_coverage.exe] accepts compliant records, variants, classes, modules, and functions.
    @param () Unit argument.
    @return Unit. *)
let test_doc_coverage_pass () =
  let dir = make_temp_dir "cdd_doc_pass" in
  let mli_path = Filename.concat dir "sample.mli" in
  let ml_path = Filename.concat dir "sample.ml" in
  write_file mli_path
    (String.concat "\x0a"
       [
         "(** Sample documented interface. *)";
         "";
         "(** Variant example. *)";
         "type color =";
         "  | Red  (** Red arm. *)";
         "  | Rgb of {";
         "      r : int;  (** Red channel. *)";
         "    }  (** Inline RGB arm. *)";
         "";
         "(** Record example. *)";
         "type point = {";
         "  x : int;  (** X coordinate. *)";
         "  y : int;  (** Y coordinate. *)";
         "}";
         "";
         "(** Adds coordinates.";
         "    @param scale Multiplier.";
         "    @param p Point input.";
         "    @return Scaled sum. *)";
         "val sum_point : scale:int -> point -> int";
         "";
       ]);
  write_file ml_path
    (String.concat "\x0a"
       [
         "(** Sample documented implementation. *)";
         "";
         "(** Variant example. *)";
         "type color =";
         "  | Red  (** Red arm. *)";
         "  | Rgb of {";
         "      r : int;  (** Red channel. *)";
         "    }  (** Inline RGB arm. *)";
         "";
         "(** Record example. *)";
         "type point = {";
         "  x : int;  (** X coordinate. *)";
         "  y : int;  (** Y coordinate. *)";
         "}";
         "";
         "(** Box class.";
         "    @param init Initial value.";
         "    @param () Unit terminator. *)";
         "class box ~(init : int) () = object";
         "  (** Backing value. *)";
         "  val v : int = init";
         "  (** Gets value.";
         "      @return Stored integer. *)";
         "  method get : int = v";
         "end";
         "";
         "(** Nested submodule. *)";
         "module Sub = struct";
         "  (** Doubler.";
         "      @param n Input.";
         "      @return Doubled. *)";
         "  let dbl n = n * 2";
         "end";
         "";
         "(** Adds coordinates.";
         "    @param scale Multiplier.";
         "    @param p Point input.";
         "    @return Scaled sum. *)";
         "let sum_point ~scale p =";
         "  let base = p.x + p.y in";
         "  Sub.dbl scale + base";
         "";
       ]);
  let code, out = run_cmd "../tools/check_doc_coverage.exe" [ dir ] in
  Test_runner.assert_int_eq ~msg:("expected pass: " ^ out) 0 code;
  let ws_code, ws_out =
    run_cmd "../tools/check_doc_coverage.exe"
      [ "../lib"; "../bin"; "../tools"; "." ]
  in
  Test_runner.assert_int_eq ~msg:("workspace doc gate: " ^ ws_out) 0 ws_code

(** Verifies that [check_doc_coverage.exe] rejects undocumented items, missing [@param]/[@return], and forbidden constructs.
    @param () Unit argument.
    @return Unit. *)
let test_doc_coverage_failures () =
  let dir = make_temp_dir "cdd_doc_fail" in
  let bad_ml = Filename.concat dir "bad.ml" in
  write_file bad_ml
    (String.concat "\x0a"
       [
         "type bad_rec = { a : int }";
         "type bad_var = A | B";
         "(** Missing param and return. *)";
         "let f x y = Option.get (Some (x + y))";
         "let g r = Result.get_ok r + Stdlib.invalid_arg \x22x\x22 + failwith \x22y\x22";
         "class c x = object";
         "  val z = x";
         "  method m = z";
         "end";
         "[@@@coverage off]";
         "";
       ]);
  let code, out = run_cmd "../tools/check_doc_coverage.exe" [ dir ] in
  Test_runner.assert_int_eq ~msg:"expected violation exit 1" 1 code;
  Test_runner.assert_true ~msg:"reports missing module doc"
    (String.includes ~affix:"Missing top-of-file module docstring" out);
  Test_runner.assert_true ~msg:"reports missing field doc"
    (String.includes ~affix:"bad_rec.a" out);
  Test_runner.assert_true ~msg:"reports missing ctor doc"
    (String.includes ~affix:"bad_var.A" out);
  Test_runner.assert_true ~msg:"reports forbidden Option.get"
    (String.includes ~affix:"Option.get" out);
  Test_runner.assert_true ~msg:"reports forbidden Result.get_ok"
    (String.includes ~affix:"Result.get_ok" out);
  Test_runner.assert_true ~msg:"reports forbidden Stdlib.invalid_arg"
    (String.includes ~affix:"Stdlib.invalid_arg" out);
  Test_runner.assert_true ~msg:"reports forbidden failwith"
    (String.includes ~affix:"failwith" out);
  Test_runner.assert_true ~msg:"reports forbidden coverage off"
    (String.includes ~affix:"coverage off" out);
  let missing_code, _ =
    run_cmd "../tools/check_doc_coverage.exe" [ "/nonexistent_cdd_dir_xyz" ]
  in
  Test_runner.assert_int_eq ~msg:"missing path exit 2" 2 missing_code

(** Verifies that [check_coverage.exe] enforces 100% Cobertura, summary, and module presence rules.
    @param () Unit argument.
    @return Unit. *)
let test_coverage_verifier () =
  let dir = make_temp_dir "cdd_cov_test" in
  let lib_dir = Filename.concat dir "lib" in
  Unix.mkdir lib_dir 0o755;
  let mod_path = Filename.concat lib_dir "foo.ml" in
  write_file mod_path "(** Foo. *)\x0alet add x y = x + y\x0a";
  let xml_ok = Filename.concat dir "ok.xml" in
  let sum_ok = Filename.concat dir "ok.sum" in
  write_file xml_ok
    (String.concat "\x0a"
       [
         "<coverage line-rate=\x221.0\x22>";
         "<packages><package><classes>";
         Printf.sprintf
           "<class name=\x22Foo\x22 filename=\x22%s\x22 line-rate=\x221.0\x22>"
           mod_path;
         "<lines><line number=\x222\x22 hits=\x225\x22 branch=\x22true\x22 condition-coverage=\x22100% (2/2)\x22/></lines>";
         "</class>";
         "</classes></package></packages></coverage>";
         "";
       ]);
  write_file sum_ok (Printf.sprintf " 100.00%%   4/4   %s\x0a" mod_path);
  let code_ok, out_ok =
    run_cmd "../tools/check_coverage.exe"
      [ xml_ok; "--summary"; sum_ok; "--dirs"; lib_dir ]
  in
  Test_runner.assert_int_eq ~msg:("expected cov pass: " ^ out_ok) 0 code_ok;
  let xml_bad = Filename.concat dir "bad.xml" in
  let sum_bad = Filename.concat dir "bad.sum" in
  write_file xml_bad
    (String.concat "\x0a"
       [
         "<coverage line-rate=\x220.5\x22>";
         Printf.sprintf
           "<class name=\x22Foo\x22 filename=\x22%s\x22 line-rate=\x220.5\x22>"
           mod_path;
         "<lines><line number=\x222\x22 hits=\x220\x22 branch=\x22true\x22 condition-coverage=\x2250% (1/2)\x22/></lines>";
         "</class></coverage>";
         "";
       ]);
  write_file sum_bad (Printf.sprintf "  75.00%%   3/4   %s\x0a" mod_path);
  let code_bad, out_bad =
    run_cmd "../tools/check_coverage.exe"
      [ xml_bad; "--summary"; sum_bad; "--dirs"; lib_dir ]
  in
  Test_runner.assert_int_eq ~msg:"expected cov failure exit 1" 1 code_bad;
  Test_runner.assert_true ~msg:"reports 0 hits"
    (String.includes ~affix:"0 hits" out_bad);
  Test_runner.assert_true ~msg:"reports incomplete branch"
    (String.includes ~affix:"Incomplete branch" out_bad);
  Test_runner.assert_true ~msg:"reports summary below 100%"
    (String.includes ~affix:"below 100%" out_bad);
  let code_usage, _ = run_cmd "../tools/check_coverage.exe" [] in
  Test_runner.assert_int_eq ~msg:"empty args exit 2" 2 code_usage

(** Test Runner self-tests for PRNG and assertion helpers.
    @param () Unit argument.
    @return Unit. *)
let test_runner_helpers () =
  let rng1 = Test_runner.make_rng 0 in
  let rng2 = Test_runner.make_rng 0 in
  let s1 = Test_runner.rng_string rng1 ~alphabet:"abc123" ~len:16 in
  let s2 = Test_runner.rng_string rng2 ~alphabet:"abc123" ~len:16 in
  Test_runner.assert_string_eq ~msg:"deterministic rng_string" s1 s2;
  Test_runner.assert_string_eq ~msg:"empty rng_string" ""
    (Test_runner.rng_string rng1 ~alphabet:"" ~len:5);
  Test_runner.assert_bool_eq ~msg:"bool eq" true true;
  let v = Test_runner.assert_ok ~pp_err:Fun.id ~msg:"ok" (Ok 42) in
  Test_runner.assert_int_eq ~msg:"unwrapped 42" 42 v;
  let e =
    Test_runner.assert_err ~pp_ok:Int.to_string ~msg:"err" (Error "boom")
  in
  Test_runner.assert_string_eq ~msg:"unwrapped err" "boom" e

(** Verifies that [format_code.exe] auto-formats CRLF, tabs, and trailing whitespace while preserving OCaml string literals, Makefile tabs, and Windows [.bat] CRLF line endings, then passes [--check].
    @param () Unit argument.
    @return Unit. *)
let test_format_code_tool () =
  let dir = make_temp_dir "cdd_fmt_test" in
  let ml_path = Filename.concat dir "sample.ml" in
  let mk_path = Filename.concat dir "Makefile" in
  let md_path = Filename.concat dir "README.md" in
  let bat_path = Filename.concat dir "make.bat" in
  (* Dirty OCaml file: leading tab, trailing spaces, CRLF, and quoted string with internal spaces/tabs that MUST be preserved. *)
  write_file ml_path
    "(** Module doc. *)   \x0d\x0alet s = {|raw   \x09line|}\x0d\x0alet x =\x0d\x0a\x091 + 2   \x0d\x0a\x0d\x0a";
  write_file mk_path "all:\x0d\x0a\x09@echo hi   \x0d\x0a";
  (* Markdown line with intentional two-space hard break + accidental 3-space trailing line. *)
  write_file md_path "# Title   \x0d\x0aLine one  \x0d\x0aLine two\x0d\x0a";
  (* Dirty Windows batch file with LF line endings, tab indent, and trailing whitespace. *)
  write_file bat_path "@echo off   \x0a\x09echo hi   \x0a\x0a";
  (* 1. Initial --check must detect drift (exit 1). *)
  let c_drift, out_drift =
    run_cmd "../tools/format_code.exe" [ "--check"; dir ]
  in
  Test_runner.assert_int_eq ~msg:"expected format drift exit 1" 1 c_drift;
  Test_runner.assert_true ~msg:"reports sample.ml drift"
    (String.includes ~affix:"sample.ml" out_drift);
  Test_runner.assert_true ~msg:"reports make.bat drift"
    (String.includes ~affix:"make.bat" out_drift);
  (* 2. Run auto-format fix (--write), then recheck (--check -> exit 0). *)
  let c_write, _ = run_cmd "../tools/format_code.exe" [ "--write"; dir ] in
  Test_runner.assert_int_eq ~msg:"expected write exit 0" 0 c_write;
  let c_recheck, _ = run_cmd "../tools/format_code.exe" [ "--check"; dir ] in
  Test_runner.assert_int_eq ~msg:"expected recheck exit 0" 0 c_recheck;
  (* Verify OCaml quoted string literal stayed intact while code indentation/CRLF were normalized. *)
  let ic_ml = open_in_bin ml_path in
  let formatted_ml = really_input_string ic_ml (in_channel_length ic_ml) in
  close_in ic_ml;
  Test_runner.assert_string_eq ~msg:"formatted ml exact"
    "(** Module doc. *)\x0alet s = {|raw   \x09line|}\x0alet x =\x0a  1 + 2\x0a"
    formatted_ml;
  let ic_mk = open_in_bin mk_path in
  let formatted_mk = really_input_string ic_mk (in_channel_length ic_mk) in
  close_in ic_mk;
  Test_runner.assert_string_eq ~msg:"formatted Makefile preserves recipe tab"
    "all:\x0a\x09@echo hi\x0a" formatted_mk;
  let ic_md = open_in_bin md_path in
  let formatted_md = really_input_string ic_md (in_channel_length ic_md) in
  close_in ic_md;
  Test_runner.assert_string_eq ~msg:"formatted Markdown preserves 2-space break"
    "# Title\x0aLine one  \x0aLine two\x0a" formatted_md;
  let ic_bat = open_in_bin bat_path in
  let formatted_bat = really_input_string ic_bat (in_channel_length ic_bat) in
  close_in ic_bat;
  Test_runner.assert_string_eq ~msg:"formatted .bat enforces CRLF and 2-space indent"
    "@echo off\x0d\x0a  echo hi\x0d\x0a" formatted_bat;
  (* Invalid CLI flag and nonexistent path return exit code 2. *)
  let c_bad, _ = run_cmd "../tools/format_code.exe" [ "--bogus" ] in
  Test_runner.assert_int_eq ~msg:"unknown flag -> 2" 2 c_bad;
  let c_missing, _ =
    run_cmd "../tools/format_code.exe" [ "--check"; "/nonexistent_cdd_fmt_xyz" ]
  in
  Test_runner.assert_int_eq ~msg:"missing path -> 2" 2 c_missing

(** Verifies that [update_shields.exe] computes exact doc/test coverage percentages and adds or updates shields in [README.md].
    @param () Unit argument.
    @return Unit. *)
let test_update_shields_tool () =
  let dir = make_temp_dir "cdd_shields_test" in
  let src_dir = Filename.concat dir "src" in
  Unix.mkdir src_dir 0o755;
  let ml_file = Filename.concat src_dir "m.ml" in
  let readme = Filename.concat dir "README.md" in
  let sum_file = Filename.concat dir "coverage.summary" in
  let xml_file = Filename.concat dir "coverage.xml" in
  (* 1. Start with a bare README without any shields and 50% documented source (header present, let undocumented). *)
  write_file readme "# Demo Project\x0a\x0a> Tagline.\x0a\x0aBody text.\x0a";
  write_file ml_file "(** Module header. *)\x0alet f x = x + 1\x0a";
  write_file sum_file " 85.00%   17/20   lib/m.ml\x0a 85.00%   17/20   Project coverage\x0a";
  (* --check on bare README must exit 1 (drift). *)
  let c_chk1, _ =
    run_cmd "../tools/update_shields.exe"
      [ "--readme"; readme; "--doc-dirs"; src_dir; "--check" ]
  in
  Test_runner.assert_int_eq ~msg:"missing shield check -> 1" 1 c_chk1;
  (* Add doc coverage shield and test coverage shield separately (mimicking pre-commit hooks). *)
  let c_doc1, _ =
    run_cmd "../tools/update_shields.exe"
      [ "--readme"; readme; "--doc-dirs"; src_dir ]
  in
  Test_runner.assert_int_eq ~msg:"add doc shield -> 0" 0 c_doc1;
  let c_tst1, _ =
    run_cmd "../tools/update_shields.exe"
      [ "--readme"; readme; "--coverage-summary"; sum_file ]
  in
  Test_runner.assert_int_eq ~msg:"add test shield -> 0" 0 c_tst1;
  let ic1 = open_in_bin readme in
  let r1 = really_input_string ic1 (in_channel_length ic1) in
  close_in ic1;
  Test_runner.assert_true ~msg:"inserted 50% red doc shield"
    (String.includes ~affix:"[![Doc Coverage: 50%](https://img.shields.io/badge/doc%20coverage-50%25-red.svg)]" r1);
  Test_runner.assert_true ~msg:"inserted 85% yellowgreen test shield"
    (String.includes ~affix:"[![Test Coverage: 85%](https://img.shields.io/badge/test%20coverage-85%25-yellowgreen.svg)]" r1);
  (* 2. Upgrade source to 100% documented and test coverage to 100%, then update in place! *)
  write_file ml_file
    "(** Module header. *)\x0a\x0a(** Increments x.\x0a    @param x Input.\x0a    @return x + 1. *)\x0alet f x = x + 1\x0a";
  write_file xml_file
    "<coverage line-rate=\x221.0\x22 branch-rate=\x221.0\x22><packages><package><classes><class name=\x22M\x22 filename=\x22lib/m.ml\x22 line-rate=\x221.0\x22><lines><line number=\x221\x22 hits=\x223\x22/></lines></class></classes></package></packages></coverage>\x0a";
  let c_up, _ =
    run_cmd "../tools/update_shields.exe"
      [ "--readme"; readme; "--doc-dirs"; src_dir; "--coverage-xml"; xml_file ]
  in
  Test_runner.assert_int_eq ~msg:"update to 100% -> 0" 0 c_up;
  (* Idempotent re-run with --check must now pass (exit 0). *)
  let c_chk2, _ =
    run_cmd "../tools/update_shields.exe"
      [
        "--readme";
        readme;
        "--doc-dirs";
        src_dir;
        "--coverage-xml";
        xml_file;
        "--check";
      ]
  in
  Test_runner.assert_int_eq ~msg:"up-to-date check -> 0" 0 c_chk2;
  let ic2 = open_in_bin readme in
  let r2 = really_input_string ic2 (in_channel_length ic2) in
  close_in ic2;
  Test_runner.assert_true ~msg:"updated 100% brightgreen doc shield"
    (String.includes ~affix:"[![Doc Coverage: 100%](https://img.shields.io/badge/doc%20coverage-100%25-brightgreen.svg)]" r2);
  Test_runner.assert_true ~msg:"updated 100% brightgreen test shield"
    (String.includes ~affix:"[![Test Coverage: 100%](https://img.shields.io/badge/test%20coverage-100%25-brightgreen.svg)]" r2);
  (* CLI usage error (no action flags) -> exit 2. *)
  let c_err, _ = run_cmd "../tools/update_shields.exe" [] in
  Test_runner.assert_int_eq ~msg:"no flags -> 2" 2 c_err

(** Reads an entire file in binary mode.
    @param path File path to read.
    @return Exact byte contents of [path]. *)
let read_file_bin path =
  let ic = open_in_bin path in
  let n = in_channel_length ic in
  let s = really_input_string ic n in
  close_in ic;
  s

(** Verifies that root [make.bat] implements every [.PHONY] target from [Makefile] and uses strict CRLF line endings without BOM.
    @param () Unit argument.
    @return Unit. *)
let test_make_bat_parity () =
  let makefile = read_file_bin "../Makefile" in
  let make_bat = read_file_bin "../make.bat" in
  Test_runner.assert_true ~msg:"make.bat has no UTF-8 BOM"
    (not (String.starts_with ~prefix:"\xef\xbb\xbf" make_bat));
  Test_runner.assert_true ~msg:"make.bat ends with CRLF"
    (String.ends_with ~suffix:"\x0d\x0a" make_bat);
  let blen = String.length make_bat in
  for i = 0 to blen - 1 do
    if make_bat.[i] = '\x0a' then
      Test_runner.assert_true ~msg:"every LF in make.bat is preceded by CR"
        (i > 0 && make_bat.[i - 1] = '\x0d');
    if make_bat.[i] = '\x0d' then
      Test_runner.assert_true ~msg:"every CR in make.bat is followed by LF"
        (i + 1 < blen && make_bat.[i + 1] = '\x0a')
  done;
  let phony_targets =
    String.split_on_char '\x0a' makefile
    |> List.filter_map (fun line ->
           let prefix = ".PHONY:" in
           if String.starts_with ~prefix line then
             let rest =
               String.sub line (String.length prefix)
                 (String.length line - String.length prefix)
             in
             Some
               (String.split_on_char ' ' rest
               |> List.map String.trim
               |> List.filter (fun s -> not (String.is_empty s)))
           else None)
    |> List.concat
  in
  Test_runner.assert_true ~msg:"Makefile declares .PHONY targets"
    (phony_targets <> []);
  List.iter
    (fun target ->
      let label_suffix =
        String.map (fun c -> if c = '-' then '_' else c) target
      in
      let dispatch_rule =
        Printf.sprintf "if /i \x22%%~1\x22==\x22%s\x22 goto :target_%s\x0d\x0a"
          target label_suffix
      in
      let label_decl = Printf.sprintf "\x0d\x0a:target_%s\x0d\x0a" label_suffix in
      Test_runner.assert_true
        ~msg:("make.bat dispatches target " ^ target)
        (String.includes ~affix:dispatch_rule make_bat);
      Test_runner.assert_true
        ~msg:("make.bat defines label for target " ^ target)
        (String.includes ~affix:label_decl make_bat))
    phony_targets

(** Verifies [.pre-commit-config.yaml] hook definitions, [Makefile]/[make.bat] local OPAM switch resolution, and git-push safety invariants.
    @param () Unit argument.
    @return Unit. *)
let test_precommit_and_toolchain_hooks () =
  let precommit = read_file_bin "../.pre-commit-config.yaml" in
  let makefile = read_file_bin "../Makefile" in
  let make_bat = read_file_bin "../make.bat" in
  List.iter
    (fun hook_id ->
      Test_runner.assert_true
        ~msg:("pre-commit defines hook " ^ hook_id)
        (String.includes ~affix:("- id: " ^ hook_id) precommit))
    [
      "check-merge-conflict";
      "fmt";
      "build";
      "lint";
      "test";
      "doc-coverage-shield";
      "test-coverage-shield";
    ];
  Test_runner.assert_true ~msg:"pre-commit normalizes PATH"
    (String.includes ~affix:"/opt/homebrew/bin" precommit);
  Test_runner.assert_true ~msg:"Makefile supports repo-local opam-root"
    (String.includes ~affix:"opam exec --root=_opam/opam-root --switch=default"
       makefile);
  Test_runner.assert_true ~msg:"make.bat supports repo-local opam-root"
    (String.includes ~affix:"opam exec --root=_opam/opam-root --switch=default"
       make_bat);
  Test_runner.assert_true ~msg:"pre-commit forbids git push"
    (not (String.includes ~affix:"git push" precommit));
  Test_runner.assert_true ~msg:"Makefile forbids git push"
    (not (String.includes ~affix:"git push" makefile));
  Test_runner.assert_true ~msg:"make.bat forbids git push"
    (not (String.includes ~affix:"git push" make_bat));
  let help_code, help_out =
    if Sys.win32 then run_cmd "../make.bat" [ "help" ]
    else run_cmd "make" [ "-f"; "../Makefile"; "help" ]
  in
  Test_runner.assert_int_eq ~msg:("make help exits 0: " ^ help_out) 0 help_code

(** Entrypoint running the quality tools test suite. *)
let () =
  Test_runner.run_suite "quality_tools"
    [
      Test_runner.test "doc_coverage_pass" test_doc_coverage_pass;
      Test_runner.test "doc_coverage_failures" test_doc_coverage_failures;
      Test_runner.test "coverage_verifier" test_coverage_verifier;
      Test_runner.test "test_runner_helpers" test_runner_helpers;
      Test_runner.test "format_code_tool" test_format_code_tool;
      Test_runner.test "update_shields_tool" test_update_shields_tool;
      Test_runner.test "make_bat_parity" test_make_bat_parity;
      Test_runner.test "precommit_and_toolchain_hooks"
        test_precommit_and_toolchain_hooks;
    ]
