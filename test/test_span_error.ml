(** Unit tests for [Span], [Error], and [Result_syntax]. *)

open Cdd_ocaml

(** Exercises all [Span] constructors, cursor advancement, merging, equality, and formatting branches.
    @param () Unit argument.
    @return Unit. *)
let test_span () =
  let s0 = Span.empty "a.json" in
  Test_runner.assert_bool_eq ~msg:"initial eq" true
    (Span.equal_position s0.start_pos Span.initial_position);
  Test_runner.assert_bool_eq ~msg:"pos neq offset" false
    (Span.equal_position s0.start_pos { offset = 1; line = 1; column = 1 });
  Test_runner.assert_bool_eq ~msg:"pos neq line" false
    (Span.equal_position s0.start_pos { offset = 0; line = 2; column = 1 });
  Test_runner.assert_bool_eq ~msg:"pos neq col" false
    (Span.equal_position s0.start_pos { offset = 0; line = 1; column = 2 });
  let p1 = Span.advance_string Span.initial_position "ab\x0acd" in
  Test_runner.assert_int_eq ~msg:"offset 5" 5 p1.offset;
  Test_runner.assert_int_eq ~msg:"line 2" 2 p1.line;
  Test_runner.assert_int_eq ~msg:"col 3" 3 p1.column;
  let sp_a =
    Span.make ~source_name:"a.json" ~start_pos:Span.initial_position ~end_pos:p1
  in
  let p2 = Span.advance_char p1 '!' in
  let sp_b = Span.make ~source_name:"a.json" ~start_pos:p1 ~end_pos:p2 in
  let merged_ab = Span.merge sp_a sp_b in
  let merged_ba = Span.merge sp_b sp_a in
  Test_runner.assert_bool_eq ~msg:"merge symmetric bounds" true
    (Span.equal merged_ab merged_ba);
  Test_runner.assert_bool_eq ~msg:"span diff source" false
    (Span.equal sp_a (Span.empty "other.json"));
  Test_runner.assert_bool_eq ~msg:"span diff start" false (Span.equal sp_a sp_b);
  Test_runner.assert_bool_eq ~msg:"span diff end" false
    (Span.equal sp_a merged_ab);
  let formatted = Format.asprintf "%a" Span.pp merged_ab in
  Test_runner.assert_string_eq ~msg:"span pp" "a.json:1:1-2:4" formatted

(** Exercises all [Error.kind] variants, equality comparisons, and [pp]/[to_string] branches.
    @param () Unit argument.
    @return Unit. *)
let test_error () =
  let kinds =
    [
      Error.Json_lex_error { message = "bad hex" };
      Error.Json_parse_error { expected = "}"; found = "EOF" };
      Error.Schema_validation_error { pointer = "/type"; reason = "unknown" };
      Error.Inference_error { pointer = "/"; reason = "scalar root" };
      Error.Ocaml_lex_error { reason = "unterminated comment" };
      Error.Ocaml_parse_error { expected = "end"; found = "EOF" };
      Error.Unsupported_udt_construct { construct = "GADT"; hint = "use record" };
      Error.Udt_not_found { target_name = "user" };
      Error.Duplicate_field { udt_name = "user"; field_name = "id" };
      Error.Cli_usage_error { message = "missing --json" };
      Error.Drift_detected { path = "user.ml" };
      Error.File_io_error { path = "x.ml"; detail = "ENOENT" };
    ]
  in
  List.iter
    (fun k ->
      let e_nospan = Error.make k in
      let sp = Span.empty "f.ml" in
      let e_span = Error.make ~span:sp k in
      Test_runner.assert_bool_eq ~msg:"self equal nospan" true
        (Error.equal e_nospan e_nospan);
      Test_runner.assert_bool_eq ~msg:"self equal span" true
        (Error.equal e_span e_span);
      Test_runner.assert_bool_eq ~msg:"span vs nospan" false
        (Error.equal e_nospan e_span);
      let s1 = Error.to_string e_nospan in
      let s2 = Format.asprintf "%a" Error.pp e_span in
      Test_runner.assert_true ~msg:"non-empty kind string"
        (not (String.is_empty s1));
      Test_runner.assert_true ~msg:"prefixed with span"
        (String.starts_with ~prefix:"f.ml:1:1-1:1: " s2))
    kinds;
  (* Exercise false branches of two-field record payloads and mismatched variants in equal_kind. *)
  Test_runner.assert_bool_eq ~msg:"json_parse diff expected" false
    (Error.equal_kind
       (Error.Json_parse_error { expected = "a"; found = "b" })
       (Error.Json_parse_error { expected = "x"; found = "b" }));
  Test_runner.assert_bool_eq ~msg:"json_parse diff found" false
    (Error.equal_kind
       (Error.Json_parse_error { expected = "a"; found = "b" })
       (Error.Json_parse_error { expected = "a"; found = "y" }));
  Test_runner.assert_bool_eq ~msg:"schema diff pointer" false
    (Error.equal_kind
       (Error.Schema_validation_error { pointer = "a"; reason = "b" })
       (Error.Schema_validation_error { pointer = "x"; reason = "b" }));
  Test_runner.assert_bool_eq ~msg:"schema diff reason" false
    (Error.equal_kind
       (Error.Schema_validation_error { pointer = "a"; reason = "b" })
       (Error.Schema_validation_error { pointer = "a"; reason = "y" }));
  Test_runner.assert_bool_eq ~msg:"infer diff pointer" false
    (Error.equal_kind
       (Error.Inference_error { pointer = "a"; reason = "b" })
       (Error.Inference_error { pointer = "x"; reason = "b" }));
  Test_runner.assert_bool_eq ~msg:"infer diff reason" false
    (Error.equal_kind
       (Error.Inference_error { pointer = "a"; reason = "b" })
       (Error.Inference_error { pointer = "a"; reason = "y" }));
  Test_runner.assert_bool_eq ~msg:"ocaml_parse diff expected" false
    (Error.equal_kind
       (Error.Ocaml_parse_error { expected = "a"; found = "b" })
       (Error.Ocaml_parse_error { expected = "x"; found = "b" }));
  Test_runner.assert_bool_eq ~msg:"ocaml_parse diff found" false
    (Error.equal_kind
       (Error.Ocaml_parse_error { expected = "a"; found = "b" })
       (Error.Ocaml_parse_error { expected = "a"; found = "y" }));
  Test_runner.assert_bool_eq ~msg:"unsupported diff construct" false
    (Error.equal_kind
       (Error.Unsupported_udt_construct { construct = "a"; hint = "b" })
       (Error.Unsupported_udt_construct { construct = "x"; hint = "b" }));
  Test_runner.assert_bool_eq ~msg:"unsupported diff hint" false
    (Error.equal_kind
       (Error.Unsupported_udt_construct { construct = "a"; hint = "b" })
       (Error.Unsupported_udt_construct { construct = "a"; hint = "y" }));
  Test_runner.assert_bool_eq ~msg:"dup diff udt" false
    (Error.equal_kind
       (Error.Duplicate_field { udt_name = "a"; field_name = "b" })
       (Error.Duplicate_field { udt_name = "x"; field_name = "b" }));
  Test_runner.assert_bool_eq ~msg:"dup diff field" false
    (Error.equal_kind
       (Error.Duplicate_field { udt_name = "a"; field_name = "b" })
       (Error.Duplicate_field { udt_name = "a"; field_name = "y" }));
  Test_runner.assert_bool_eq ~msg:"io diff path" false
    (Error.equal_kind
       (Error.File_io_error { path = "a"; detail = "b" })
       (Error.File_io_error { path = "x"; detail = "b" }));
  Test_runner.assert_bool_eq ~msg:"io diff detail" false
    (Error.equal_kind
       (Error.File_io_error { path = "a"; detail = "b" })
       (Error.File_io_error { path = "a"; detail = "y" }));
  Test_runner.assert_bool_eq ~msg:"cross-variant mismatch" false
    (Error.equal
       (Error.make (Error.Udt_not_found { target_name = "x" }))
       (Error.make (Error.Drift_detected { path = "x" })))

(** Exercises all [Result_syntax] operators and traversal combinators on success and error paths.
    @param () Unit argument.
    @return Unit. *)
let test_result_syntax () =
  let open Result_syntax in
  let err = Error.make (Error.Cli_usage_error { message = "err" }) in
  let ok_calc =
    let* a = Ok 10 in
    let+ b = Ok 5 and+ c = Ok 7 in
    a + b + c
  in
  let v = Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"ok_calc" ok_calc in
  Test_runner.assert_int_eq ~msg:"10+5+7" 22 v;
  let zip_left_err =
    let+ a = Error err and+ b = Ok 1 in
    a + b
  in
  let _ =
    Test_runner.assert_err ~pp_ok:Int.to_string ~msg:"zip left" zip_left_err
  in
  let zip_right_err =
    let+ a = Ok 1 and+ b = Error err in
    a + b
  in
  let _ =
    Test_runner.assert_err ~pp_ok:Int.to_string ~msg:"zip right" zip_right_err
  in
  let mapped_ok =
    map_list (fun x -> if x > 0 then Ok (x * 2) else Error err) [ 1; 2; 3 ]
  in
  let ml =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"map_list ok" mapped_ok
  in
  Test_runner.assert_int_eq ~msg:"len 3" 3 (List.length ml);
  let _ =
    Test_runner.assert_err
      ~pp_ok:(fun _ -> "list")
      ~msg:"map_list err"
      (map_list (fun x -> if x > 0 then Ok x else Error err) [ 1; -1; 2 ])
  in
  let folded_ok = fold_left_m (fun acc x -> Ok (acc + x)) 0 [ 1; 2; 3 ] in
  Test_runner.assert_int_eq ~msg:"fold ok" 6
    (Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"fold" folded_ok);
  let _ =
    Test_runner.assert_err ~pp_ok:Int.to_string ~msg:"fold err"
      (fold_left_m
         (fun acc x -> if x > 0 then Ok (acc + x) else Error err)
         0 [ 1; 0; 2 ])
  in
  let sum_ref = ref 0 in
  let () =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"iter ok"
      (iter_list
         (fun x ->
           sum_ref := !sum_ref + x;
           Ok ())
         [ 2; 4 ])
  in
  Test_runner.assert_int_eq ~msg:"iter side effect" 6 !sum_ref;
  let _ =
    Test_runner.assert_err
      ~pp_ok:(fun () -> "()")
      ~msg:"iter err"
      (iter_list (fun x -> if x > 0 then Ok () else Error err) [ 1; 0; 2 ])
  in
  ()

(** Entrypoint for [Span], [Error], and [Result_syntax] tests. *)
let () =
  Test_runner.run_suite "span_error"
    [
      Test_runner.test "span" test_span;
      Test_runner.test "error" test_error;
      Test_runner.test "result_syntax" test_result_syntax;
    ]
