(** Unit tests for [Json_to_udt] (Capability 0: JSON Schema & Sample JSON -> OCaml 5.5 Records & Classes). *)

open Cdd_ocaml

(** Exercises Record and Class `.ml`/`.mli` codegen across JSON Schema, Sample JSON, recursive refs, empty objects, mutable fields, special JSON keys, and docstring toggle options.
    @param () Unit argument.
    @return Unit. *)
let test_json_to_udt_all () =
  let schema =
    String.concat "\x0a"
      [
        "{";
        "  \x22$schema\x22: \x22https://json-schema.org/draft/2020-12/schema\x22,";
        "  \x22title\x22: \x22Account\x22,";
        "  \x22description\x22: \x22User account record\x22,";
        "  \x22type\x22: \x22object\x22,";
        "  \x22required\x22: [\x22$id\x22, \x22type\x22, \x22nullable_req\x22, \x22empty_child\x22],";
        "  \x22properties\x22: {";
        "    \x22$id\x22: {\x22type\x22: \x22integer\x22, \x22description\x22: \x22Primary ID\x22, \x22x-ocaml-mutable\x22: true},";
        "    \x22type\x22: {\x22type\x22: \x22string\x22},";
        "    \x22weird\x5c\x22\x5c\x5c\x5cn\x5cr\x5ctkey\x22: {\x22type\x22: \x22boolean\x22},";
        "    \x22nullable_req\x22: {\x22type\x22: [\x22string\x22, \x22null\x22]},";
        "    \x22empty_child\x22: {\x22$ref\x22: \x22#/$defs/EmptyObj\x22},";
        "    \x22self_next\x22: {\x22$ref\x22: \x22#\x22}";
        "  },";
        "  \x22$defs\x22: {";
        "    \x22EmptyObj\x22: {\x22type\x22: \x22object\x22, \x22properties\x22: {}}";
        "  }";
        "}";
      ]
  in
  let rec_ml =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"schema -> record ml"
      (Json_to_udt.of_json_string schema)
  in
  Test_runner.assert_true ~msg:"has empty_object attr"
    (String.includes ~affix:"[@@json.empty_object]" rec_ml);
  Test_runner.assert_true ~msg:"has nullable attr"
    (String.includes ~affix:"[@json.nullable]" rec_ml);
  Test_runner.assert_true ~msg:"has recursive and"
    (String.includes ~affix:"\x0aand account = {" rec_ml);
  (* Parse generated record code with our lossless CST parser. *)
  let _ =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"generated record parses"
      (Cst_parser.parse rec_ml)
  in
  (* Class generation (.ml and .mli, with and without docstrings, cyclic and acyclic). *)
  let j =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"parse j"
      (Json.parse schema)
  in
  let cls_opts =
    {
      Json_to_udt.default_options with
      flavor = Schema_ir.Class;
      json_type_ref = "json";
    }
  in
  let cls_bundle =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"cls bundle"
      (Json_schema.of_json ~flavor:Schema_ir.Class j)
  in
  let cls_ml = Json_to_udt.emit_ml ~options:cls_opts cls_bundle in
  let cls_mli = Json_to_udt.emit_mli ~options:cls_opts cls_bundle in
  let rec_mli = Json_to_udt.emit_mli cls_bundle in
  Test_runner.assert_true ~msg:"cls ml has method set_"
    (String.includes ~affix:"method set_dollar_id" cls_ml);
  Test_runner.assert_true ~msg:"cls mli has object"
    (String.includes ~affix:"object" cls_mli);
  Test_runner.assert_true ~msg:"rec mli default options"
    (String.includes ~affix:"type empty_obj" rec_mli);
  let _ =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"cls_ml parses"
      (Cst_parser.parse cls_ml)
  in
  let _ =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"cls_mli parses"
      (Cst_parser.parse cls_mli)
  in
  (* Without docstrings & acyclic multi-UDT bundle (testing non-`and` sequential emission). *)
  let sample_acyclic =
    "{\x22userName\x22: \x22Ada\x22, \x22profile\x22: {\x22bio\x22: \x22math\x22}}"
  in
  let nodoc_rec_opts =
    { Json_to_udt.default_options with emit_docstrings = false }
  in
  let nodoc_cls_opts =
    {
      Json_to_udt.default_options with
      flavor = Schema_ir.Class;
      emit_docstrings = false;
    }
  in
  let nodoc_rec =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"sample -> nodoc rec"
      (Json_to_udt.of_json_string ~mode:Json_infer.Sample
         ~options:nodoc_rec_opts sample_acyclic)
  in
  Test_runner.assert_bool_eq ~msg:"no docstrings in nodoc_rec" false
    (String.includes ~affix:"(**" nodoc_rec);
  let sample_bundle =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"infer sample cls"
      (Json_infer.infer ~flavor:Schema_ir.Class
         (Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"j"
            (Json.parse sample_acyclic)))
  in
  let nodoc_cls_ml = Json_to_udt.emit_ml ~options:nodoc_cls_opts sample_bundle in
  let nodoc_cls_mli =
    Json_to_udt.emit_mli ~options:nodoc_cls_opts sample_bundle
  in
  let _ = Json_to_udt.emit_ml sample_bundle in
  Test_runner.assert_bool_eq ~msg:"no docstrings in nodoc_cls_ml" false
    (String.includes ~affix:"(**" nodoc_cls_ml);
  Test_runner.assert_bool_eq ~msg:"no docstrings in nodoc_cls_mli" false
    (String.includes ~affix:"(**" nodoc_cls_mli);
  (* Also cover mutable field in nodoc class ml/mli. *)
  let mut_nodoc_bundle =
    { cls_bundle with Schema_ir.definitions = cls_bundle.definitions }
  in
  let _ = Json_to_udt.emit_ml ~options:nodoc_cls_opts mut_nodoc_bundle in
  let _ = Json_to_udt.emit_mli ~options:nodoc_cls_opts mut_nodoc_bundle in
  ()

(** Entrypoint for [Json_to_udt] tests. *)
let () =
  Test_runner.run_suite "json_to_udt"
    [ Test_runner.test "json_to_udt_all" test_json_to_udt_all ]
