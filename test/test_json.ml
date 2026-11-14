(** Unit and property tests for the zero-dependency RFC 8259 [Json] engine. *)

open Cdd_ocaml

(** Verifies valid RFC 8259 parsing, Unicode escapes, numbers, formatting, and equality.
    @param () Unit argument.
    @return Unit. *)
let test_valid_json () =
  let doc =
    String.concat "\x0a"
      [
        "\x09\x0d{";
        "  \x22null_v\x22: null,";
        "  \x22bool_t\x22: true,";
        "  \x22bool_f\x22: false,";
        "  \x22zero\x22: 0,";
        "  \x22neg_int\x22: -42,";
        "  \x22big_int\x22: 99999999999999999999999999999,";
        "  \x22float_a\x22: 0.5,";
        "  \x22float_b\x22: 1.25e+2,";
        "  \x22float_c\x22: 2E-3,";
        "  \x22escapes\x22: \x22\x5c\x22\x5c\x5c\x5c/\x5cb\x5cf\x5cn\x5cr\x5ct\x5cu0041\x5cu00e9\x5cu00E9\x5cuD83D\x5cuDE00\x22,";
        "  \x22empty_arr\x22: [],";
        "  \x22arr\x22: [1, 2],";
        "  \x22empty_obj\x22: {}";
        "}";
      ]
  in
  let parsed =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"parse valid doc"
      (Json.parse ~source_name:"sample.json" doc)
  in
  Test_runner.assert_bool_eq ~msg:"self equal" true (Json.equal parsed parsed);
  let compact = Json.to_string ~pretty:false parsed in
  let pretty = Json.to_string ~pretty:true ~indent:2 parsed in
  let reparsed =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"reparse pretty"
      (Json.parse pretty)
  in
  Test_runner.assert_bool_eq ~msg:"roundtrip equal" true
    (Json.equal parsed reparsed);
  Test_runner.assert_string_eq ~msg:"pp matches compact" compact
    (Format.asprintf "%a" Json.pp parsed);
  (* Control char < 0x20 escaping & whole float ".0" + non-finite float formatting. *)
  let ctrl = Json.String (String.make 1 (Char.chr 1)) in
  Test_runner.assert_string_eq ~msg:"ctrl escape" "\x22\x5cu0001\x22"
    (Json.to_string ctrl);
  Test_runner.assert_string_eq ~msg:"whole float .0" "3.0"
    (Json.to_string (Json.Float 3.0));
  Test_runner.assert_string_eq ~msg:"sci float e" "1e+18"
    (Json.to_string (Json.Float 1e18));
  Test_runner.assert_string_eq ~msg:"infinity -> null" "null"
    (Json.to_string (Json.Float Float.infinity))

(** Verifies typed lookup helpers and [Json.equal] false branches across all variants.
    @param () Unit argument.
    @return Unit. *)
let test_accessors_and_equality () =
  let obj =
    Json.Object
      [
        ("s", Json.String "hi");
        ("b", Json.Bool true);
        ("i", Json.Int 7);
        ("f", Json.Float 2.5);
        ("a", Json.Array [ Json.Null ]);
      ]
  in
  Test_runner.assert_equal ~eq:(Option.equal String.equal)
    ~pp:(Option.fold ~none:"None" ~some:Fun.id)
    ~msg:"member s" (Some "hi")
    (Option.bind (Json.member "s" obj) Json.to_string_opt);
  Test_runner.assert_bool_eq ~msg:"member missing" true
    (Option.is_none (Json.member "missing" obj));
  Test_runner.assert_bool_eq ~msg:"member non-object" true
    (Option.is_none (Json.member "s" Json.Null));
  Test_runner.assert_bool_eq ~msg:"to_string_opt non-string" true
    (Option.is_none (Json.to_string_opt Json.Null));
  Test_runner.assert_equal ~eq:(Option.equal Bool.equal)
    ~pp:(fun _ -> "bool_opt")
    ~msg:"to_bool_opt" (Some true)
    (Option.bind (Json.member "b" obj) Json.to_bool_opt);
  Test_runner.assert_bool_eq ~msg:"to_bool_opt non-bool" true
    (Option.is_none (Json.to_bool_opt Json.Null));
  Test_runner.assert_equal ~eq:(Option.equal Int.equal)
    ~pp:(fun _ -> "int_opt")
    ~msg:"to_int_opt" (Some 7)
    (Option.bind (Json.member "i" obj) Json.to_int_opt);
  Test_runner.assert_bool_eq ~msg:"to_int_opt non-int" true
    (Option.is_none (Json.to_int_opt Json.Null));
  Test_runner.assert_equal ~eq:(Option.equal Float.equal)
    ~pp:(fun _ -> "float_opt f")
    ~msg:"to_float_opt float" (Some 2.5)
    (Option.bind (Json.member "f" obj) Json.to_float_opt);
  Test_runner.assert_equal ~eq:(Option.equal Float.equal)
    ~pp:(fun _ -> "float_opt i")
    ~msg:"to_float_opt int" (Some 7.0)
    (Option.bind (Json.member "i" obj) Json.to_float_opt);
  Test_runner.assert_bool_eq ~msg:"to_float_opt non-num" true
    (Option.is_none (Json.to_float_opt Json.Null));
  Test_runner.assert_bool_eq ~msg:"to_list_opt ok" true
    (Option.is_some (Option.bind (Json.member "a" obj) Json.to_list_opt));
  Test_runner.assert_bool_eq ~msg:"to_list_opt non-arr" true
    (Option.is_none (Json.to_list_opt Json.Null));
  Test_runner.assert_bool_eq ~msg:"to_assoc_opt ok" true
    (Option.is_some (Json.to_assoc_opt obj));
  Test_runner.assert_bool_eq ~msg:"to_assoc_opt non-obj" true
    (Option.is_none (Json.to_assoc_opt Json.Null));
  Test_runner.assert_bool_eq ~msg:"diff key obj" false
    (Json.equal
       (Json.Object [ ("k1", Json.Int 1) ])
       (Json.Object [ ("k2", Json.Int 1) ]));
  Test_runner.assert_bool_eq ~msg:"diff val obj" false
    (Json.equal
       (Json.Object [ ("k1", Json.Int 1) ])
       (Json.Object [ ("k1", Json.Int 2) ]));
  Test_runner.assert_bool_eq ~msg:"diff variant" false
    (Json.equal Json.Null (Json.Bool false))

(** Verifies every lexical and syntactic RFC 8259 error path in [Json.parse].
    @param () Unit argument.
    @return Unit. *)
let test_invalid_json () =
  let bad_inputs =
    [
      "";
      "   ";
      "nul";
      "tru";
      "fals";
      "@";
      "-";
      "-a";
      "01";
      "1.";
      "1e";
      "1e+";
      "1e9999";
      "9" ^ String.make 400 '9';
      "\x22unterminated";
      "\x22\x01\x22";
      "\x22\x5c";
      "\x22\x5cx\x22";
      "\x22\x5cu12\x22";
      "\x22\x5cu123g\x22";
      "\x22\x5cuD83D\x22";
      "\x22\x5cuD83D\x5cu0041\x22";
      "\x22\x5cuDC00\x22";
      "[1";
      "[1 2]";
      "[1,]";
      "{";
      "{1: 2}";
      "{\x22a\x22";
      "{\x22a\x22 1}";
      "{\x22a\x22: 1";
      "{\x22a\x22: 1 2}";
      "{\x22a\x22: 1,}";
      "true false";
    ]
  in
  List.iter
    (fun bad ->
      let _ =
        Test_runner.assert_err
          ~pp_ok:(fun v -> Json.to_string v)
          ~msg:("must reject: " ^ String.escaped bad)
          (Json.parse bad)
      in
      ())
    bad_inputs

(** Entrypoint for [Json] tests. *)
let () =
  Test_runner.run_suite "json"
    [
      Test_runner.test "valid_json" test_valid_json;
      Test_runner.test "accessors_and_equality" test_accessors_and_equality;
      Test_runner.test "invalid_json" test_invalid_json;
    ]
