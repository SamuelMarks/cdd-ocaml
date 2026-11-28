(** Unit tests for [Schema_ir], [Json_schema], and [Json_infer]. *)

open Cdd_ocaml

(** Parses raw JSON text or fails the test.
    @param s JSON document string.
    @return Parsed [Json.t] value. *)
let must_json s =
  Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"must_json" (Json.parse s)

(** Exercises all [Schema_ir] equality, type rendering, reference collection, sorting, and cycle checks.
    @param () Unit argument.
    @return Unit. *)
let test_schema_ir () =
  let open Schema_ir in
  Test_runner.assert_bool_eq ~msg:"wrap idempotent" true
    (equal_typ (T_option T_int) (wrap_option (wrap_option T_int)));
  Test_runner.assert_bool_eq ~msg:"unwrap non-opt" true
    (equal_typ T_string (unwrap_option T_string));
  Test_runner.assert_bool_eq ~msg:"unwrap opt" true
    (equal_typ T_string (unwrap_option (T_option T_string)));
  let all_prims = [ T_bool; T_int; T_float; T_string; T_any_json ] in
  List.iter
    (fun t ->
      Test_runner.assert_bool_eq ~msg:"self eq" true (equal_typ t t);
      let s = Format.asprintf "%a" pp_typ t in
      Test_runner.assert_true ~msg:"non-empty typ str" (not (String.is_empty s)))
    all_prims;
  Test_runner.assert_string_eq ~msg:"nested opt" "(int option) option"
    (typ_to_ocaml_string (T_option (T_option T_int)));
  Test_runner.assert_string_eq ~msg:"opt list" "(int option) list"
    (typ_to_ocaml_string (T_list (T_option T_int)));
  Test_runner.assert_string_eq ~msg:"plain list" "string list"
    (typ_to_ocaml_string (T_list T_string));
  Test_runner.assert_string_eq ~msg:"ref typ" "addr"
    (typ_to_ocaml_string (T_ref "addr"));
  Test_runner.assert_bool_eq ~msg:"typ diff" false (equal_typ T_int T_bool);
  Test_runner.assert_bool_eq ~msg:"flavor eq rec" true
    (equal_flavor Record Record);
  Test_runner.assert_bool_eq ~msg:"flavor eq cls" true
    (equal_flavor Class Class);
  Test_runner.assert_bool_eq ~msg:"flavor neq" false
    (equal_flavor Record Class);
  let f1 =
    {
      ocaml_name = "a";
      json_name = "a";
      field_type = T_list (T_ref "child");
      required = true;
      mutable_field = false;
      doc = Some "doc";
    }
  in
  let f2 =
    {
      ocaml_name = "b";
      json_name = "b";
      field_type = T_option (T_ref "child");
      required = false;
      mutable_field = true;
      doc = None;
    }
  in
  Test_runner.assert_bool_eq ~msg:"field self eq" true (equal_field f1 f1);
  Test_runner.assert_bool_eq ~msg:"field diff name" false (equal_field f1 f2);
  Test_runner.assert_bool_eq ~msg:"field diff json" false
    (equal_field f1 { f1 with json_name = "x" });
  Test_runner.assert_bool_eq ~msg:"field diff type" false
    (equal_field f1 { f1 with field_type = T_int });
  Test_runner.assert_bool_eq ~msg:"field diff req" false
    (equal_field f1 { f1 with required = false });
  Test_runner.assert_bool_eq ~msg:"field diff mut" false
    (equal_field f1 { f1 with mutable_field = true });
  Test_runner.assert_bool_eq ~msg:"field diff doc" false
    (equal_field f1 { f1 with doc = None });
  let u_parent =
    {
      ocaml_type_name = "parent";
      json_title = "Parent";
      flavor = Record;
      fields = [ f1; f2 ];
      doc = Some "p";
    }
  in
  let u_child =
    {
      ocaml_type_name = "child";
      json_title = "Child";
      flavor = Record;
      fields =
        [
          {
            f1 with
            field_type = T_ref "missing_ext";
          };
        ];
      doc = None;
    }
  in
  Test_runner.assert_bool_eq ~msg:"udt self eq" true
    (equal_udt u_parent u_parent);
  Test_runner.assert_bool_eq ~msg:"udt diff name" false
    (equal_udt u_parent u_child);
  Test_runner.assert_bool_eq ~msg:"udt diff title" false
    (equal_udt u_parent { u_parent with json_title = "Other" });
  Test_runner.assert_bool_eq ~msg:"udt diff flavor" false
    (equal_udt u_parent { u_parent with flavor = Class });
  Test_runner.assert_bool_eq ~msg:"udt diff fields" false
    (equal_udt u_parent { u_parent with fields = [] });
  Test_runner.assert_bool_eq ~msg:"udt diff doc" false
    (equal_udt u_parent { u_parent with doc = None });
  let sorted = sort_definitions [ u_parent; u_child ] in
  Test_runner.assert_int_eq ~msg:"sorted len 2" 2 (List.length sorted);
  Test_runner.assert_bool_eq ~msg:"acyclic" false
    (has_cycle [ u_parent; u_child ]);
  let u_cyc =
    {
      u_child with
      fields = [ { f1 with field_type = T_ref "parent" } ];
    }
  in
  Test_runner.assert_bool_eq ~msg:"cyclic" true
    (has_cycle [ u_parent; u_cyc ])

(** Exercises Draft 2020-12 and Draft-07 JSON Schema parsing, emission, and validation error branches.
    @param () Unit argument.
    @return Unit. *)
let test_json_schema () =
  let schema_str =
    String.concat "\x0a"
      [
        "{";
        "  \x22$schema\x22: \x22https://json-schema.org/draft/2020-12/schema\x22,";
        "  \x22title\x22: \x22User\x22,";
        "  \x22description\x22: \x22A registered user\x22,";
        "  \x22type\x22: \x22object\x22,";
        "  \x22required\x22: [\x22id\x22, \x22active\x22, \x22score\x22, \x22name\x22, \x22null_only\x22, \x22opt_str\x22, \x22opt_bool\x22, \x22opt_int\x22, \x22opt_num\x22, \x22tags\x22, \x22opt_tags\x22, \x22untyped_arr\x22, \x22addr\x22, \x22opt_addr\x22, \x22parent\x22, \x22meta\x22, \x22dyn\x22, \x22inline_box\x22, \x22poly_union\x22, \x22multi_type\x22, \x22implicit_obj\x22, \x22untyped_any\x22],";
        "  \x22properties\x22: {";
        "    \x22id\x22: {\x22type\x22: \x22integer\x22, \x22description\x22: \x22ID\x22, \x22x-ocaml-mutable\x22: true},";
        "    \x22active\x22: {\x22type\x22: \x22boolean\x22},";
        "    \x22score\x22: {\x22type\x22: \x22number\x22},";
        "    \x22name\x22: {\x22type\x22: \x22string\x22},";
        "    \x22null_only\x22: {\x22type\x22: \x22null\x22},";
        "    \x22opt_str\x22: {\x22type\x22: [\x22string\x22, \x22null\x22], \x22description\x22: \x22Optional text\x22},";
        "    \x22opt_bool\x22: {\x22type\x22: [\x22boolean\x22, \x22null\x22]},";
        "    \x22opt_int\x22: {\x22anyOf\x22: [{\x22type\x22: \x22integer\x22}, {\x22type\x22: \x22null\x22}]},";
        "    \x22opt_num\x22: {\x22oneOf\x22: [{\x22type\x22: \x22null\x22}, {\x22type\x22: \x22number\x22}]},";
        "    \x22tags\x22: {\x22type\x22: \x22array\x22, \x22items\x22: {\x22type\x22: \x22string\x22}},";
        "    \x22opt_tags\x22: {\x22anyOf\x22: [{\x22type\x22: \x22array\x22, \x22items\x22: {\x22type\x22: \x22integer\x22}}, {\x22type\x22: \x22null\x22}]},";
        "    \x22untyped_arr\x22: {\x22type\x22: \x22array\x22},";
        "    \x22addr\x22: {\x22$ref\x22: \x22#/$defs/Address\x22},";
        "    \x22opt_addr\x22: {\x22anyOf\x22: [{\x22$ref\x22: \x22#/definitions/LegacyAddr\x22}, {\x22type\x22: \x22null\x22}]},";
        "    \x22parent\x22: {\x22$ref\x22: \x22#\x22},";
        "    \x22meta\x22: {\x22type\x22: \x22object\x22},";
        "    \x22dyn\x22: {\x22type\x22: \x22object\x22, \x22properties\x22: {}, \x22additionalProperties\x22: true},";
        "    \x22inline_box\x22: {\x22type\x22: \x22object\x22, \x22title\x22: \x22Box\x22, \x22properties\x22: {\x22v\x22: {\x22type\x22: \x22integer\x22}}},";
        "    \x22poly_union\x22: {\x22anyOf\x22: [{\x22type\x22: \x22string\x22}, {\x22type\x22: \x22integer\x22}]},";
        "    \x22multi_type\x22: {\x22type\x22: [\x22string\x22, \x22integer\x22]},";
        "    \x22implicit_obj\x22: {\x22properties\x22: {\x22k\x22: {\x22type\x22: \x22string\x22}}},";
        "    \x22untyped_any\x22: {},";
        "    \x22bool_any\x22: true,";
        "    \x22escaped_ref\x22: {\x22$ref\x22: \x22#/$defs/Ns~1Item~01\x22},";
        "    \x22nickname\x22: {\x22type\x22: \x22string\x22}";
        "  },";
        "  \x22$defs\x22: {";
        "    \x22Address\x22: {\x22title\x22: \x22Address\x22, \x22type\x22: \x22object\x22, \x22properties\x22: {\x22city\x22: {\x22type\x22: \x22string\x22}, \x22self\x22: {\x22$ref\x22: \x22#/$defs/Address\x22}}},";
        "    \x22Ns/Item~1\x22: {\x22type\x22: \x22object\x22, \x22properties\x22: {\x22v\x22: {\x22type\x22: \x22integer\x22}}}";
        "  },";
        "  \x22definitions\x22: {";
        "    \x22LegacyAddr\x22: {\x22type\x22: \x22object\x22}";
        "  }";
        "}";
      ]
  in
  let j = must_json schema_str in
  Test_runner.assert_bool_eq ~msg:"is_json_schema $schema" true
    (Json_schema.is_json_schema j);
  Test_runner.assert_bool_eq ~msg:"is_json_schema $ref" true
    (Json_schema.is_json_schema (must_json "{\x22$ref\x22: \x22#\x22}"));
  Test_runner.assert_bool_eq ~msg:"is_json_schema $defs" true
    (Json_schema.is_json_schema (must_json "{\x22$defs\x22: {}}"));
  Test_runner.assert_bool_eq ~msg:"is_json_schema type+props" true
    (Json_schema.is_json_schema
       (must_json "{\x22type\x22: \x22object\x22, \x22properties\x22: {}}"));
  Test_runner.assert_bool_eq ~msg:"is_json_schema type+defs" true
    (Json_schema.is_json_schema
       (must_json "{\x22type\x22: \x22object\x22, \x22$defs\x22: {}}"));
  Test_runner.assert_bool_eq ~msg:"is_json_schema type+definitions" true
    (Json_schema.is_json_schema
       (must_json "{\x22type\x22: \x22object\x22, \x22definitions\x22: {}}"));
  Test_runner.assert_bool_eq ~msg:"is_json_schema array+items" true
    (Json_schema.is_json_schema
       (must_json "{\x22type\x22: \x22array\x22, \x22items\x22: {}}"));
  Test_runner.assert_bool_eq ~msg:"is_json_schema addlProps" true
    (Json_schema.is_json_schema
       (must_json
          "{\x22type\x22: \x22object\x22, \x22additionalProperties\x22: false}"));
  Test_runner.assert_bool_eq ~msg:"sample obj with type string" false
    (Json_schema.is_json_schema
       (must_json "{\x22type\x22: \x22admin\x22, \x22id\x22: 1}"));
  Test_runner.assert_bool_eq ~msg:"sample obj with type=object data" false
    (Json_schema.is_json_schema
       (must_json "{\x22type\x22: \x22object\x22, \x22id\x22: 1}"));
  Test_runner.assert_bool_eq ~msg:"non-obj not schema" false
    (Json_schema.is_json_schema (Json.Int 1));
  let bundle =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"of_json valid"
      (Json_schema.of_json j)
  in
  let emitted = Json_schema.to_json bundle in
  let reparsed =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"reparse emitted schema"
      (Json_schema.of_json emitted)
  in
  Test_runner.assert_string_eq ~msg:"root preserved" bundle.root reparsed.root;
  (* Also test single-UDT bundle emission (no $defs, no required) and empty-definitions fallback. *)
  let minimal =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"minimal schema"
      (Json_schema.of_json ~root_name:"item" (must_json "{}"))
  in
  let min_json = Json_schema.to_json minimal in
  Test_runner.assert_bool_eq ~msg:"no $defs on single" true
    (Option.is_none (Json.member "$defs" min_json));
  let empty_bundle = { Schema_ir.root = "ghost"; definitions = [] } in
  let ghost_json = Json_schema.to_json empty_bundle in
  Test_runner.assert_bool_eq ~msg:"ghost fallback object" true
    (Option.is_some (Json.member "properties" ghost_json));
  (* Validation error paths. *)
  let bad_schemas =
    [
      "42";
      "{\x22type\x22: \x22string\x22}";
      "{\x22$defs\x22: 1}";
      "{\x22definitions\x22: 1}";
      "{\x22required\x22: 1}";
      "{\x22required\x22: [1]}";
      "{\x22properties\x22: 1}";
      "{\x22properties\x22: {\x22a\x22: 1}}";
      "{\x22properties\x22: {\x22a\x22: false}}";
      "{\x22properties\x22: {\x22a\x22: {\x22$ref\x22: 1}}}";
      "{\x22properties\x22: {\x22a\x22: {\x22$ref\x22: \x22http://ext\x22}}}";
      "{\x22properties\x22: {\x22a\x22: {\x22$ref\x22: \x22#/$defs/Missing\x22}}}";
      "{\x22properties\x22: {\x22a\x22: {\x22anyOf\x22: 1}}}";
      "{\x22properties\x22: {\x22a\x22: {\x22type\x22: \x22bogus\x22}}}";
      "{\x22properties\x22: {\x22a\x22: {\x22type\x22: 123}}}";
      "{\x22properties\x22: {\x22a\x22: {\x22type\x22: [123]}}}";
      "{\x22properties\x22: {\x22a\x22: {\x22type\x22: \x22object\x22, \x22properties\x22: 1}}}";
      "{\x22title\x22: \x22DupObj\x22, \x22properties\x22: {\x22id\x22: {\x22type\x22: \x22integer\x22}, \x22id\x22: {\x22type\x22: \x22string\x22}}}";
    ]
  in
  List.iter
    (fun s ->
      let _ =
        Test_runner.assert_err
          ~pp_ok:(fun b -> b.Schema_ir.root)
          ~msg:("bad schema: " ^ s)
          (Json_schema.of_json (must_json s))
      in
      ())
    bad_schemas

(** Exercises Sample JSON inference, array unification, sample emission, and [parse_json_input] modes.
    @param () Unit argument.
    @return Unit. *)
let test_json_infer () =
  let sample_rows =
    must_json
      (String.concat "\x0a"
         [
           "[";
           "  {";
           "    \x22id\x22: 1,";
           "    \x22flag\x22: true,";
           "    \x22ratio\x22: 1,";
           "    \x22ratio2\x22: 1.5,";
           "    \x22title\x22: \x22a\x22,";
           "    \x22opt_a\x22: null,";
           "    \x22opt_b\x22: \x22present\x22,";
           "    \x22opt_c\x22: 10,";
           "    \x22mixed\x22: [1, \x22two\x22],";
           "    \x22nested_lists\x22: [[1], [null, 2.5]],";
           "    \x22empty_arr\x22: [],";
           "    \x22children\x22: [{\x22k\x22: 1}, {\x22k\x22: 2, \x22extra\x22: true}],";
           "    \x22sub\x22: {\x22x\x22: 1}";
           "  },";
           "  {";
           "    \x22id\x22: 2,";
           "    \x22flag\x22: false,";
           "    \x22ratio\x22: 2.5,";
           "    \x22ratio2\x22: 2,";
           "    \x22title\x22: \x22b\x22,";
           "    \x22opt_a\x22: \x22now_str\x22,";
           "    \x22opt_b\x22: null,";
           "    \x22opt_c\x22: null,";
           "    \x22opt_d\x22: 3.14,";
           "    \x22mixed\x22: [true],";
           "    \x22nested_lists\x22: [[3]],";
           "    \x22empty_arr\x22: [],";
           "    \x22children\x22: [{\x22k\x22: 3}],";
           "    \x22sub\x22: {\x22x\x22: 2}";
           "  },";
           "  {";
           "    \x22id\x22: 3,";
           "    \x22flag\x22: true,";
           "    \x22ratio\x22: 3.0,";
           "    \x22ratio2\x22: 4.0,";
           "    \x22title\x22: \x22c\x22,";
           "    \x22opt_a\x22: \x22again\x22,";
           "    \x22opt_c\x22: 20.5,";
           "    \x22mixed\x22: [],";
           "    \x22nested_lists\x22: [],";
           "    \x22empty_arr\x22: [],";
           "    \x22children\x22: [],";
           "    \x22sub\x22: {\x22x\x22: 3}";
           "  }";
           "]";
         ])
  in
  let b_arr =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"infer object array"
      (Json_infer.parse_json_input ~mode:Json_infer.Auto ~root_name:"Event"
         sample_rows)
  in
  let sample_out = Json_infer.emit_sample b_arr in
  let b_single =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"infer emitted sample"
      (Json_infer.parse_json_input ~mode:Json_infer.Sample ~root_name:"Event"
         sample_out)
  in
  Test_runner.assert_string_eq ~msg:"root event" "event" b_single.root;
  (* Exercise Auto -> Schema, explicit Schema mode, recursive & missing-ref sample emission, and error paths. *)
  let schema_in =
    must_json
      "{\x22$schema\x22: \x22https://json-schema.org/draft/2020-12/schema\x22, \x22type\x22: \x22object\x22, \x22required\x22: [\x22self\x22], \x22properties\x22: {\x22self\x22: {\x22$ref\x22: \x22#\x22}}}"
  in
  let b_rec =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"auto schema"
      (Json_infer.parse_json_input ~mode:Json_infer.Auto schema_in)
  in
  let _ =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"explicit schema"
      (Json_infer.parse_json_input ~mode:Json_infer.Schema schema_in)
  in
  let rec_sample = Json_infer.emit_sample b_rec in
  Test_runner.assert_bool_eq ~msg:"recursive ref terminates" true
    (Option.is_some (Json.member "self" rec_sample));
  let dangling_bundle =
    {
      Schema_ir.root = "r";
      definitions =
        [
          {
            ocaml_type_name = "r";
            json_title = "r";
            flavor = Record;
            fields =
              [
                {
                  ocaml_name = "d";
                  json_name = "d";
                  field_type = T_ref "missing";
                  required = true;
                  mutable_field = false;
                  doc = None;
                };
                {
                  ocaml_name = "any_v";
                  json_name = "any_v";
                  field_type = T_any_json;
                  required = true;
                  mutable_field = false;
                  doc = None;
                };
              ];
            doc = None;
          };
        ];
    }
  in
  Test_runner.assert_bool_eq ~msg:"dangling ref fallback" true
    (Option.is_some (Json.member "d" (Json_infer.emit_sample dangling_bundle)));
  let _ =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"default mode arg"
      (Json_infer.parse_json_input (must_json "{\x22k\x22: 1}"))
  in
  Test_runner.assert_bool_eq ~msg:"missing root fallback" true
    (Json.equal (Json.Object [])
       (Json_infer.emit_sample { Schema_ir.root = "none"; definitions = [] }));
  let _ =
    Test_runner.assert_err
      ~pp_ok:(fun b -> b.Schema_ir.root)
      ~msg:"reject scalar sample"
      (Json_infer.infer (Json.Int 5))
  in
  let _ =
    Test_runner.assert_err
      ~pp_ok:(fun b -> b.Schema_ir.root)
      ~msg:"reject non-object array sample"
      (Json_infer.infer (must_json "[1, 2]"))
  in
  ()

(** Entrypoint for [Schema_ir], [Json_schema], and [Json_infer] tests. *)
let () =
  Test_runner.run_suite "schema_infer"
    [
      Test_runner.test "schema_ir" test_schema_ir;
      Test_runner.test "json_schema" test_json_schema;
      Test_runner.test "json_infer" test_json_infer;
    ]
