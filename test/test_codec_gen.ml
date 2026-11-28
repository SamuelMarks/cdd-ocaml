(** Unit, doc-coverage, and ocamlc compile-and-execute tests for [Codec_runtime] and [Codec_gen] (Capability 2). *)

open Cdd_ocaml

(** Creates a unique temporary sandbox directory.
    @param prefix Directory name prefix.
    @return Path to the created directory. *)
let make_sandbox prefix =
  let p =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "%s_%d_%d" prefix (Unix.getpid ()) (Random.bits ()))
  in
  Unix.mkdir p 0o755;
  p

(** Writes [content] to [path].
    @param path File path.
    @param content File text.
    @return Unit. *)
let write_text path content =
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

(** Executes a shell command and returns [(exit_code, combined_output)].
    @param args Command and arguments list.
    @return Pair [(code, output)]. *)
let run_proc args =
  let log = Filename.temp_file "cdd_codec_test" ".log" in
  let cmd =
    String.concat " " (List.map Filename.quote args)
    ^ " > " ^ Filename.quote log ^ " 2>&1"
  in
  let code = Sys.command cmd in
  let ic = open_in_bin log in
  let out = really_input_string ic (in_channel_length ic) in
  close_in ic;
  Sys.remove log;
  (code, out)

(** Compiles and executes generated standalone Record and Class codecs with `ocamlc` under strict warnings and verifies 100% doc coverage on generated code.
    @param () Unit argument.
    @return Unit. *)
let test_compile_and_execute_codecs () =
  let rec_schema =
    String.concat "\x0a"
      [
        "{";
        "  \x22$schema\x22: \x22https://json-schema.org/draft/2020-12/schema\x22,";
        "  \x22title\x22: \x22Node\x22,";
        "  \x22type\x22: \x22object\x22,";
        "  \x22required\x22: [\x22$id\x22, \x22ok\x22, \x22weight\x22, \x22label\x22, \x22matrix\x22, \x22raw_meta\x22, \x22empty_tag\x22, \x22nullable_str\x22],";
        "  \x22properties\x22: {";
        "    \x22$id\x22: {\x22type\x22: \x22integer\x22},";
        "    \x22ok\x22: {\x22type\x22: \x22boolean\x22},";
        "    \x22weight\x22: {\x22type\x22: \x22number\x22},";
        "    \x22label\x22: {\x22type\x22: \x22string\x22},";
        "    \x22weird\x5c\x22\x5c\x5c\x5cn\x5cr\x5ct\x22: {\x22type\x22: \x22string\x22},";
        "    \x22matrix\x22: {\x22type\x22: \x22array\x22, \x22items\x22: {\x22type\x22: \x22array\x22, \x22items\x22: {\x22type\x22: \x22integer\x22}}},";
        "    \x22raw_meta\x22: {},";
        "    \x22empty_tag\x22: {\x22$ref\x22: \x22#/$defs/EmptyTag\x22},";
        "    \x22nullable_str\x22: {\x22type\x22: [\x22string\x22, \x22null\x22]},";
        "    \x22next\x22: {\x22$ref\x22: \x22#\x22}";
        "  },";
        "  \x22$defs\x22: {";
        "    \x22EmptyTag\x22: {\x22type\x22: \x22object\x22, \x22properties\x22: {}}";
        "  }";
        "}";
      ]
  in
  let j =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"parse schema"
      (Json.parse rec_schema)
  in
  let rec_bundle =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"rec bundle"
      (Json_schema.of_json ~flavor:Schema_ir.Record j)
  in
  let dir = make_sandbox "cdd_gen_rec" in
  let mli_file = Filename.concat dir "gen_rec.mli" in
  let ml_file = Filename.concat dir "gen_rec.ml" in
  let driver_ml = Filename.concat dir "driver.ml" in
  let exe_file = Filename.concat dir "driver.exe" in
  let header_doc = "(** Generated record types and JSON codecs. *)\x0a\x0a" in
  write_text mli_file
    (header_doc ^ Codec_runtime.emit_mli () ^ "\x0a"
   ^ Json_to_udt.emit_mli rec_bundle ^ "\x0a"
   ^ Codec_gen.emit_codecs_mli rec_bundle);
  write_text ml_file
    (header_doc ^ Codec_runtime.emit_ml () ^ "\x0a"
   ^ Json_to_udt.emit_ml rec_bundle ^ "\x0a"
   ^ Codec_gen.emit_codecs_ml rec_bundle);
  (* 1. Prove 100% doc coverage on generated .ml and .mli! *)
  let doc_code, doc_out =
    run_proc [ "../tools/check_doc_coverage.exe"; dir ]
  in
  Test_runner.assert_int_eq ~msg:("gen_rec doc check: " ^ doc_out) 0 doc_code;
  (* 2. Compile with ocamlc under strict flags and execute round-trip + error tests! *)
  write_text driver_ml
    (String.concat "\x0a"
       [
         "let () =";
         "  let valid = \x22{\x5c\x22$id\x5c\x22: 7, \x5c\x22ok\x5c\x22: true, \x5c\x22weight\x5c\x22: 3, \x5c\x22label\x5c\x22: \x5c\x22hi\x5c\x5cuD83D\x5c\x5cuDE00\x5c\x22, \x5c\x22matrix\x5c\x22: [[1, 2]], \x5c\x22raw_meta\x5c\x22: {\x5c\x22k\x5c\x22: [true, false, null, 1.5]}, \x5c\x22empty_tag\x5c\x22: {}, \x5c\x22nullable_str\x5c\x22: null, \x5c\x22next\x5c\x22: {\x5c\x22$id\x5c\x22: 8, \x5c\x22ok\x5c\x22: false, \x5c\x22weight\x5c\x22: 2.5, \x5c\x22label\x5c\x22: \x5c\x22leaf\x5c\x22, \x5c\x22matrix\x5c\x22: [], \x5c\x22raw_meta\x5c\x22: 0, \x5c\x22empty_tag\x5c\x22: {}, \x5c\x22nullable_str\x5c\x22: \x5c\x22s\x5c\x22}}\x22 in";
         "  match Gen_rec.node_of_json_string valid with";
         "  | Error e -> failwith (Gen_rec.Json_runtime.decode_error_to_string e)";
         "  | Ok v ->";
         "      let pretty = Gen_rec.node_to_json_string ~pretty:true v in";
         "      (match Gen_rec.node_of_json_string pretty with";
         "       | Ok v2 -> assert (v2.dollar_id = 7 && v2.weight = 3.0)";
         "       | Error e -> failwith (Gen_rec.Json_runtime.decode_error_to_string e));";
         "      (match Gen_rec.node_of_json_string \x22{}\x22 with";
         "       | Error (Gen_rec.Json_runtime.Missing_field _) -> ()";
         "       | _ -> failwith \x22expected Missing_field\x22);";
         "      (match Gen_rec.node_of_json_string \x22{\x5c\x22$id\x5c\x22: \x5c\x22bad\x5c\x22}\x22 with";
         "       | Error (Gen_rec.Json_runtime.Type_mismatch e) ->";
         "           assert (String.length (Gen_rec.Json_runtime.decode_error_to_string (Gen_rec.Json_runtime.Type_mismatch e)) > 0)";
         "       | _ -> failwith \x22expected Type_mismatch\x22);";
         "      (match Gen_rec.node_of_json_string \x22{\x22 with";
         "       | Error (Gen_rec.Json_runtime.Invalid_json _) -> ()";
         "       | _ -> failwith \x22expected Invalid_json\x22);";
         "      (match Gen_rec.node_of_json_string \x22{\x5c\x22$id\x5c\x22: 1e500}\x22 with";
         "       | Error (Gen_rec.Json_runtime.Invalid_json _) -> ()";
         "       | _ -> failwith \x22expected overflow Invalid_json\x22)";
         "";
       ]);
  let cc_code, cc_out =
    run_proc
      [
        "ocamlc";
        "-w";
        "+A-4-40-42-44-70";
        "-warn-error";
        "+A-4-40-42-44-70";
        "-I";
        dir;
        "-c";
        mli_file;
        ml_file;
        driver_ml;
      ]
  in
  Test_runner.assert_int_eq ~msg:("ocamlc compile rec: " ^ cc_out) 0 cc_code;
  let link_code, link_out =
    run_proc
      [
        "ocamlc";
        "-I";
        dir;
        "-o";
        exe_file;
        Filename.concat dir "gen_rec.cmo";
        Filename.concat dir "driver.cmo";
      ]
  in
  Test_runner.assert_int_eq ~msg:("ocamlc link rec: " ^ link_out) 0 link_code;
  let run_code, run_out = run_proc [ exe_file ] in
  Test_runner.assert_int_eq ~msg:("run rec driver: " ^ run_out) 0 run_code;
  (* 3. Acyclic Class standalone codecs + compile & execute + doc check + nodoc options + from_ocaml_source! *)
  let cls_schema =
    String.concat "\x0a"
      [
        "{";
        "  \x22$schema\x22: \x22https://json-schema.org/draft/2020-12/schema\x22,";
        "  \x22title\x22: \x22Account\x22,";
        "  \x22type\x22: \x22object\x22,";
        "  \x22required\x22: [\x22id\x22, \x22empty_c\x22],";
        "  \x22properties\x22: {";
        "    \x22id\x22: {\x22type\x22: \x22integer\x22},";
        "    \x22nick\x22: {\x22type\x22: \x22string\x22},";
        "    \x22empty_c\x22: {\x22$ref\x22: \x22#/$defs/EmptyCls\x22}";
        "  },";
        "  \x22$defs\x22: {";
        "    \x22EmptyCls\x22: {\x22type\x22: \x22object\x22, \x22properties\x22: {}}";
        "  }";
        "}";
      ]
  in
  let jc =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"jc"
      (Json.parse cls_schema)
  in
  let cls_bundle =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"cls_bundle"
      (Json_schema.of_json ~flavor:Schema_ir.Class jc)
  in
  let cdir = make_sandbox "cdd_gen_cls" in
  let cmli = Filename.concat cdir "gen_cls.mli" in
  let cml = Filename.concat cdir "gen_cls.ml" in
  let cdrv = Filename.concat cdir "cdriver.ml" in
  let cexe = Filename.concat cdir "cdriver.exe" in
  let cls_udt_opts =
    { Json_to_udt.default_options with flavor = Schema_ir.Class }
  in
  let standalone_opts =
    { Codec_gen.default_options with standalone = true }
  in
  write_text cmli
    ("(** Generated class types and codecs. *)\x0a\x0a"
    ^ Codec_runtime.emit_mli () ^ "\x0a"
    ^ Json_to_udt.emit_mli ~options:cls_udt_opts cls_bundle
    ^ "\x0a"
    ^ Codec_gen.emit_codecs_mli cls_bundle);
  write_text cml
    ("(** Generated class types and codecs. *)\x0a\x0a"
    ^ Codec_runtime.emit_ml () ^ "\x0a"
    ^ Json_to_udt.emit_ml ~options:cls_udt_opts cls_bundle
    ^ "\x0a"
    ^ Codec_gen.emit_codecs_ml cls_bundle);
  let cdoc_code, cdoc_out =
    run_proc [ "../tools/check_doc_coverage.exe"; cdir ]
  in
  Test_runner.assert_int_eq ~msg:("gen_cls doc check: " ^ cdoc_out) 0 cdoc_code;
  write_text cdrv
    (String.concat "\x0a"
       [
         "let () =";
         "  let s = \x22{\x5c\x22id\x5c\x22: 99, \x5c\x22nick\x5c\x22: \x5c\x22neo\x5c\x22, \x5c\x22empty_c\x5c\x22: {}}\x22 in";
         "  match Gen_cls.account_of_json_string s with";
         "  | Error e -> failwith (Gen_cls.Json_runtime.decode_error_to_string e)";
         "  | Ok acc ->";
         "      assert (acc#id = 99 && acc#nick = Some \x22neo\x22);";
         "      let out = Gen_cls.account_to_json_string acc in";
         "      match Gen_cls.account_of_json_string out with";
         "      | Ok a2 -> assert (a2#id = 99)";
         "      | Error e -> failwith (Gen_cls.Json_runtime.decode_error_to_string e)";
         "";
       ]);
  let ccc, cco =
    run_proc
      [
        "ocamlc";
        "-w";
        "+A-4-40-42-44-70";
        "-warn-error";
        "+A-4-40-42-44-70";
        "-I";
        cdir;
        "-o";
        cexe;
        cmli;
        cml;
        cdrv;
      ]
  in
  Test_runner.assert_int_eq ~msg:("compile/link cls: " ^ cco) 0 ccc;
  let crc, cro = run_proc [ cexe ] in
  Test_runner.assert_int_eq ~msg:("run cls driver: " ^ cro) 0 crc;
  (* Also test standalone = true on emit_codecs_ml / emit_codecs_mli, emit_docstrings = false, default options, and from_ocaml_source. *)
  let nodoc_opts =
    { Codec_gen.default_options with standalone = true; emit_docstrings = false }
  in
  let standalone_ml =
    Codec_gen.emit_codecs_ml ~options:nodoc_opts cls_bundle
  in
  let standalone_mli =
    Codec_gen.emit_codecs_mli ~options:nodoc_opts cls_bundle
  in
  Test_runner.assert_true ~msg:"standalone ml has Json_runtime"
    (String.includes ~affix:"module Json_runtime" standalone_ml);
  Test_runner.assert_true ~msg:"standalone mli has Json_runtime"
    (String.includes ~affix:"module Json_runtime" standalone_mli);
  let udt_only = Json_to_udt.emit_ml ~options:cls_udt_opts cls_bundle in
  let from_src =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"from_ocaml_source"
      (Codec_gen.from_ocaml_source ~options:standalone_opts udt_only)
  in
  Test_runner.assert_true ~msg:"from_src has account_to_json"
    (String.includes ~affix:"account_to_json" from_src);
  let _ =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"from_ocaml_source default"
      (Codec_gen.from_ocaml_source udt_only)
  in
  let first_u =
    match cls_bundle.definitions with
    | u :: _ -> u
    | [] -> Test_runner.fail "non-empty cls_bundle"
  in
  let _ =
    Codec_gen.emit_single_binding ~include_doc:false ~is_rec:false
      ~lead_kw:"let" first_u Cst.To_json
  in
  let _ = Codec_gen.emit_single_sig ~include_doc:false first_u Cst.To_json in
  ()

(** Entrypoint for [Codec_runtime] and [Codec_gen] tests. *)
let () =
  Test_runner.run_suite "codec_gen"
    [
      Test_runner.test "compile_and_execute_codecs"
        test_compile_and_execute_codecs;
    ]
