(** Unit and bidirectional round-trip tests for [Udt_to_json] (Capability 1: OCaml 5.5 UDT -> JSON). *)

open Cdd_ocaml

(** Verifies Record & Class -> JSON Schema & Sample JSON round-trips, submodule extraction, and error handling.
    @param () Unit argument.
    @return Unit. *)
let test_udt_to_json_roundtrips () =
  let orig_schema_str =
    String.concat "\x0a"
      [
        "{";
        "  \x22$schema\x22: \x22https://json-schema.org/draft/2020-12/schema\x22,";
        "  \x22title\x22: \x22order\x22,";
        "  \x22description\x22: \x22Customer order\x22,";
        "  \x22type\x22: \x22object\x22,";
        "  \x22required\x22: [\x22$id\x22, \x22paid\x22, \x22amount\x22, \x22items\x22, \x22meta\x22, \x22shipping\x22, \x22empty_ext\x22, \x22null_note\x22],";
        "  \x22properties\x22: {";
        "    \x22$id\x22: {\x22description\x22: \x22Order ID\x22, \x22type\x22: \x22integer\x22, \x22x-ocaml-mutable\x22: true},";
        "    \x22paid\x22: {\x22type\x22: \x22boolean\x22},";
        "    \x22amount\x22: {\x22type\x22: \x22number\x22},";
        "    \x22items\x22: {\x22type\x22: \x22array\x22, \x22items\x22: {\x22type\x22: \x22string\x22}},";
        "    \x22meta\x22: {},";
        "    \x22shipping\x22: {\x22$ref\x22: \x22#/$defs/address\x22},";
        "    \x22empty_ext\x22: {\x22$ref\x22: \x22#/$defs/empty_meta\x22},";
        "    \x22null_note\x22: {\x22type\x22: [\x22string\x22, \x22null\x22]},";
        "    \x22coupon\x22: {\x22type\x22: \x22string\x22}";
        "  },";
        "  \x22$defs\x22: {";
        "    \x22address\x22: {\x22title\x22: \x22address\x22, \x22type\x22: \x22object\x22, \x22required\x22: [\x22city\x22], \x22properties\x22: {\x22city\x22: {\x22type\x22: \x22string\x22}}},";
        "    \x22empty_meta\x22: {\x22title\x22: \x22empty_meta\x22, \x22type\x22: \x22object\x22, \x22properties\x22: {}}";
        "  }";
        "}";
      ]
  in
  (* 1. JSON Schema -> Record -> JSON Schema & Sample JSON *)
  let rec_ml =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"schema -> record"
      (Json_to_udt.of_json_string orig_schema_str)
  in
  let schema_from_rec =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"record -> schema"
      (Udt_to_json.to_json_schema rec_ml)
  in
  let sample_from_rec =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"record -> sample"
      (Udt_to_json.to_sample_json ~pretty:false rec_ml)
  in
  Test_runner.assert_true ~msg:"schema_from_rec has $id"
    (String.includes ~affix:"\x22$id\x22" schema_from_rec);
  Test_runner.assert_true ~msg:"sample_from_rec has shipping"
    (String.includes ~affix:"\x22shipping\x22" sample_from_rec);
  (* 2. JSON Schema -> Class (.ml and .mli) -> JSON Schema *)
  let cls_opts =
    { Json_to_udt.default_options with flavor = Schema_ir.Class }
  in
  let cls_ml =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"schema -> class"
      (Json_to_udt.of_json_string ~options:cls_opts orig_schema_str)
  in
  let schema_from_cls =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"class -> schema"
      (Udt_to_json.to_json_schema ~target_name:"Order" cls_ml)
  in
  Test_runner.assert_string_eq ~msg:"Record and Class emit identical JSON Schema"
    schema_from_rec schema_from_cls;
  (* Also test .mli class signature extraction, trailing field docs, parenthesized types, submodule UDTs, and non-stripped mutable val names. *)
  let custom_ocaml =
    String.concat "\x0a"
      [
        "open Stdlib";
        "module Inner = struct";
        "  (** @return only tag *)";
        "  type sub_rec = {";
        "    (** Line one";
        "";
        "        Line two *)";
        "    a : (int)";
        "  }";
        "  and trailing_doc_rec = {";
        "    b : string; (** trailing semi doc *)";
        "    c : bool (** trailing semi-less doc *)";
        "  }";
        "  and ignored_sum = X | Y";
        "end";
        "";
        "class custom_cls () = object";
        "  val mutable x : int = 0";
        "  val mutable _ : int = 0";
        "  method x : int = x";
        "  method opt_m : int option = None";
        "  method set_x : int -> unit = fun _ -> ()";
        "end";
        "";
        "let custom_cls_to_json v = v";
        "";
      ]
  in
  let _ =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"extract sub_rec"
      (Udt_to_json.to_json_schema ~target_name:"sub_rec" custom_ocaml)
  in
  let _ =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"extract trailing_doc_rec"
      (Udt_to_json.to_json_schema ~target_name:"trailing_doc_rec" custom_ocaml)
  in
  let _ =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"extract custom_cls"
      (Udt_to_json.to_sample_json ~target_name:"custom_cls" custom_ocaml)
  in
  (* Test dangling ref in reachable_closure & error branches. *)
  let dangling_src = "type r = { ext : unknown_udt }" in
  let _ =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"dangling ref ok"
      (Udt_to_json.to_json_schema dangling_src)
  in
  let bad_cases =
    [
      (Some "missing", "type a = { x : int }");
      (None, "type sum_only = A | B");
      (None, "type 'a poly = { x : 'a }");
      (Some "poly", "type ok = { k : int }\x0atype 'a poly = { x : 'a }");
      (None, "type unit_field = { u : unit }");
      (None, "type tup_field = { t : int * string }");
      (None, "class bad_cls () = object method m : int * string = (1, \x22a\x22) end");
      (None, "type dup_ocaml = { x : int; x : string }");
      (None, "type dup_json = { a : int [@json.key \x22k\x22]; b : int [@json.key \x22k\x22] }");
      (None, "class dup_cls () = object val a_ = 1 val b_ = 2 method a : int = a_ [@json.key \x22k\x22] method b : int = b_ [@json.key \x22k\x22] end");
    ]
  in
  List.iter
    (fun (target_opt, src) ->
      let _ =
        Test_runner.assert_err ~pp_ok:Fun.id ~msg:("must fail: " ^ src)
          (Udt_to_json.to_json_schema ?target_name:target_opt src)
      in
      ())
    bad_cases

(** Entrypoint for [Udt_to_json] tests. *)
let () =
  Test_runner.run_suite "udt_to_json"
    [ Test_runner.test "udt_to_json_roundtrips" test_udt_to_json_roundtrips ]
