(** Golden trivia-preservation, surgical edit, class/codec sync, and idempotence tests for [Patcher] (Capability 3). *)

open Cdd_ocaml

(** Runs [Patcher.sync] and automatically verifies strict byte-for-byte idempotence on a second pass.
    @param label Diagnostic test label.
    @param options Optional patcher options.
    @param json_source JSON Schema or Sample JSON input.
    @param ocaml_source Initial OCaml source input.
    @return Synchronized OCaml source string. *)
let assert_sync_idempotent label ?options ~json_source ~ocaml_source () =
  let pass1 =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:(label ^ " pass1")
      (Patcher.sync ?options ~json_source ocaml_source)
  in
  let pass2 =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:(label ^ " pass2")
      (Patcher.sync ?options ~json_source pass1)
  in
  Test_runner.assert_string_eq ~msg:(label ^ " idempotence") pass1 pass2;
  pass1

(** Tests surgical Record field addition, removal, type updates, inline comment preservation on semicolon insertion, nested comments, and codec trivia preservation above/below `to_json` and `of_json`.
    @param () Unit argument.
    @return Unit. *)
let test_record_and_codec_trivia_preservation () =
  let ocaml_src =
    String.concat "\x0a"
      [
        "(* === FILE HEADER COMMENT === *)";
        "open Stdlib";
        "";
        "(** User domain record with rich comments. *)";
        "type user = {";
        "  (* comment inside lbrace before first field *)";
        "  mutable id : int; (* primary key inline comment *)";
        "";
        "  (* outer (* nested comment between fields *) still outer *)";
        "  legacy_removed : string; (* will be deleted cleanly *)";
        "  score : int; (* will change from int to float *)";
        "  nickname : string (* NO semicolon, inline comment must stay on this line! *)";
        "  (* comment anchored to closing rbrace *)";
        "}";
        "and untouched_other = { keep_me : bool }";
        "";
        "(* --- TOP BANNER ABOVE TO_JSON --- *)";
        "(** Custom user docstring above user_to_json. *)";
        "let user_to_json v = Json_runtime.Null";
        "(* --- COMMENT IMMEDIATELY BELOW TO_JSON / ABOVE OF_JSON --- *)";
        "";
        "let user_of_json ?path:_ _j = Error (Json_runtime.Invalid_json { line = 1; col = 1; message = \x22stub\x22 })";
        "(* --- BOTTOM BANNER BELOW OF_JSON --- *)";
        "";
        "let unrelated_codec_to_json x = x";
        "";
        "let custom_business_logic (u : user) = u.id + 1";
        "(* === EOF TRAILING COMMENT === *)";
        "";
      ]
  in
  let new_schema =
    String.concat "\x0a"
      [
        "{";
        "  \x22$schema\x22: \x22https://json-schema.org/draft/2020-12/schema\x22,";
        "  \x22title\x22: \x22DifferentTitleAlignedToUser\x22,";
        "  \x22type\x22: \x22object\x22,";
        "  \x22required\x22: [\x22prefix_added\x22, \x22id\x22, \x22score\x22, \x22nickname\x22, \x22address\x22, \x22nullable_tag\x22],";
        "  \x22properties\x22: {";
        "    \x22prefix_added\x22: {\x22type\x22: \x22boolean\x22, \x22description\x22: \x22Added at start\x22, \x22x-ocaml-mutable\x22: true},";
        "    \x22id\x22: {\x22type\x22: \x22integer\x22},";
        "    \x22mid_added\x22: {\x22type\x22: \x22string\x22},";
        "    \x22score\x22: {\x22type\x22: \x22number\x22, \x22x-ocaml-mutable\x22: true},";
        "    \x22nickname\x22: {\x22type\x22: \x22string\x22},";
        "    \x22address\x22: {\x22type\x22: \x22object\x22, \x22title\x22: \x22Address\x22, \x22required\x22: [\x22zip\x22], \x22properties\x22: {\x22zip\x22: {\x22type\x22: \x22string\x22}}},";
        "    \x22nullable_tag\x22: {\x22type\x22: [\x22string\x22, \x22null\x22]},";
        "    \x22suffix_added\x22: {\x22type\x22: \x22integer\x22}";
        "  }";
        "}";
      ]
  in
  let synced =
    assert_sync_idempotent "record_rich" ~json_source:new_schema
      ~ocaml_source:ocaml_src ()
  in
  (* Verify every single trivia & surgical guarantee! *)
  Test_runner.assert_true ~msg:"preserves file header"
    (String.includes ~affix:"(* === FILE HEADER COMMENT === *)" synced);
  Test_runner.assert_true ~msg:"preserves mutable id and its inline comment"
    (String.includes ~affix:"mutable id : int; (* primary key inline comment *)" synced);
  Test_runner.assert_bool_eq ~msg:"removes legacy_removed field" false
    (String.includes ~affix:"legacy_removed" synced);
  Test_runner.assert_true ~msg:"updates score type to mutable float keeping inline comment"
    (String.includes ~affix:"mutable score : float; (* will change from int to float *)" synced);
  Test_runner.assert_true
    ~msg:"inserts semicolon BEFORE nickname inline comment on same line"
    (String.includes
       ~affix:"nickname : string; (* NO semicolon, inline comment must stay on this line! *)"
       synced);
  Test_runner.assert_true ~msg:"preserves rbrace leading comment"
    (String.includes ~affix:"(* comment anchored to closing rbrace *)" synced);
  Test_runner.assert_true ~msg:"prepends helper type address before user"
    (String.includes ~affix:"type address = {" synced);
  Test_runner.assert_true ~msg:"preserves untouched_other"
    (String.includes ~affix:"and untouched_other = { keep_me : bool }" synced);
  Test_runner.assert_true ~msg:"preserves banner above user_to_json"
    (String.includes ~affix:"(* --- TOP BANNER ABOVE TO_JSON --- *)" synced);
  Test_runner.assert_true ~msg:"preserves custom docstring above user_to_json"
    (String.includes ~affix:"(** Custom user docstring above user_to_json. *)" synced);
  Test_runner.assert_true ~msg:"updates user_to_json body with suffix_added"
    (String.includes ~affix:"value.suffix_added" synced);
  Test_runner.assert_true ~msg:"preserves comment between to_json and of_json"
    (String.includes
       ~affix:"(* --- COMMENT IMMEDIATELY BELOW TO_JSON / ABOVE OF_JSON --- *)"
       synced);
  Test_runner.assert_true ~msg:"preserves banner below user_of_json"
    (String.includes ~affix:"(* --- BOTTOM BANNER BELOW OF_JSON --- *)" synced);
  Test_runner.assert_true ~msg:"preserves custom_business_logic"
    (String.includes ~affix:"let custom_business_logic (u : user) = u.id + 1" synced);
  Test_runner.assert_true ~msg:"preserves EOF trailing comment"
    (String.includes ~affix:"(* === EOF TRAILING COMMENT === *)" synced)

(** Tests surgical Class synchronization preserving `inherit`, `initializer`, custom helper methods, CRLF line endings, and 4-space indentation.
    @param () Unit argument.
    @return Unit. *)
let test_class_and_style_variations () =
  let cls_src =
    String.concat "\x0d\x0a"
      [
        "(* CRLF Class File *)";
        "class account ~(id : int) ~(obsolete : bool) ~(rate : int) () = object";
        "    inherit base_entity";
        "    val id_ : int = id";
        "    val obsolete_ : bool = obsolete";
        "    val mutable rate_ : int = rate";
        "    val custom_internal : int = 42";
        "    method id : int = id_";
        "    method obsolete : bool = obsolete_";
        "    method rate : int = rate_";
        "    method set_rate (v : int) : unit = rate_ <- v";
        "    (* Custom user method that must never be deleted *)";
        "    method custom_label : string = string_of_int custom_internal";
        "    initializer ()";
        "end";
        "";
      ]
  in
  let sample_json =
    "{\x22id\x22: 1, \x22$rate\x22: 2.5, \x22email\x22: \x22a@b.c\x22}"
  in
  (* Sync with standalone=true & CRLF preservation! *)
  let opts =
    {
      Patcher.default_options with
      standalone = true;
      target_name = Some "account";
    }
  in
  let synced_cls =
    assert_sync_idempotent "class_crlf" ~options:opts ~json_source:sample_json
      ~ocaml_source:cls_src ()
  in
  Test_runner.assert_true ~msg:"preserves CRLF"
    (String.includes ~affix:"\x0d\x0a" synced_cls);
  Test_runner.assert_true ~msg:"prepends Json_runtime"
    (String.includes ~affix:"module Json_runtime" synced_cls);
  Test_runner.assert_bool_eq ~msg:"removes obsolete getter" false
    (String.includes ~affix:"method obsolete" synced_cls);
  Test_runner.assert_true ~msg:"adds email method"
    (String.includes ~affix:"method email" synced_cls);
  Test_runner.assert_true ~msg:"preserves inherit base_entity"
    (String.includes ~affix:"inherit base_entity" synced_cls);
  Test_runner.assert_true ~msg:"preserves custom_label method"
    (String.includes ~affix:"method custom_label : string" synced_cls);
  Test_runner.assert_true ~msg:"preserves initializer"
    (String.includes ~affix:"initializer ()" synced_cls);
  (* Also test type-updating an existing class property in place (`rate : int` -> `rate : float`), upgrading immutable `id` to mutable + required-nullable, and keeping unchanged mutable setter on second pass! *)
  let rate_update_schema =
    "{\x22$schema\x22: \x22https://json-schema.org/draft/2020-12/schema\x22, \x22type\x22: \x22object\x22, \x22required\x22: [\x22id\x22, \x22rate\x22], \x22properties\x22: {\x22id\x22: {\x22type\x22: [\x22integer\x22, \x22null\x22], \x22x-ocaml-mutable\x22: true}, \x22rate\x22: {\x22type\x22: \x22number\x22, \x22x-ocaml-mutable\x22: true}}}"
  in
  let synced_rate =
    assert_sync_idempotent "class_rate_type_update"
      ~options:{ Patcher.default_options with sync_codecs = false }
      ~json_source:rate_update_schema ~ocaml_source:cls_src ()
  in
  Test_runner.assert_true ~msg:"updates val rate_ : float"
    (String.includes ~affix:"val mutable rate_ : float = rate" synced_rate);
  Test_runner.assert_true ~msg:"updates method rate : float"
    (String.includes ~affix:"method rate : float = rate_" synced_rate);
  Test_runner.assert_true ~msg:"updates method set_rate to float"
    (String.includes ~affix:"method set_rate (v : float) : unit = rate_ <- v" synced_rate);
  Test_runner.assert_true ~msg:"upgrades id to mutable nullable with set_id"
    (String.includes ~affix:"method set_id (v : int option) : unit = id_ <- v" synced_rate
    && String.includes ~affix:"[@json.nullable]" synced_rate)

(** Tests edge cases: empty file bootstrap, empty_object <-> record transitions, tight colon styles, `.mli` sig codec sync, submodule UDT sync, and all `set_type_expr_trailing` branches.
    @param () Unit argument.
    @return Unit. *)
let test_edge_cases_and_type_variants () =
  (* 1. Empty file bootstrap. *)
  let boot =
    assert_sync_idempotent "bootstrap_empty"
      ~options:
        {
          Patcher.default_options with
          flavor = Some Schema_ir.Record;
          sync_codecs = false;
        }
      ~json_source:"{\x22x\x22: 1}" ~ocaml_source:"" ()
  in
  Test_runner.assert_true ~msg:"bootstrapped root record"
    (String.includes ~affix:"type root = {" boot);
  (* 2. Record -> empty_object `{}` -> populated record again! *)
  let empty_synced =
    assert_sync_idempotent "to_empty_obj"
      ~options:{ Patcher.default_options with sync_codecs = false }
      ~json_source:"{\x22$schema\x22: \x22https://json-schema.org/draft/2020-12/schema\x22, \x22type\x22: \x22object\x22, \x22properties\x22: {}}"
      ~ocaml_source:boot ()
  in
  Test_runner.assert_true ~msg:"converted to empty_object"
    (String.includes ~affix:"[@@json.empty_object]" empty_synced);
  let repopulated =
    assert_sync_idempotent "from_empty_obj"
      ~options:{ Patcher.default_options with sync_codecs = false }
      ~json_source:"{\x22y\x22: \x22hello\x22}" ~ocaml_source:empty_synced ()
  in
  Test_runner.assert_true ~msg:"upgraded back to record"
    (String.includes ~affix:"y : string;" repopulated);
  (* 3. Single-line brace, tight colon `a :int` / `a:int`, attributed last field without semicolon, and all old field CST type shapes (`bool`, `float`, `string`, `unit`, `option`, `list`, `paren`, `json`, `ref`, `raw`) changing types! *)
  let all_types_src =
    String.concat "\x0a"
      [
        "module Sub = struct";
        "  type cfg = { f_bool:bool [@json.key \x22f_bool\x22]; f_float :float [@key \x22f_float\x22]; f_str : string [@json.nullable]; f_unit : unit; f_opt : int option; f_lst : int list; f_par : (int); f_js : json; f_ref : other; f_raw : int * int; f_attr : int [@custom] }";
        "  val cfg_to_json : cfg -> Json_runtime.json";
        "end";
        "";
      ]
  in
  let updated_cfg_json =
    "{\x22f_bool\x22: 1.5, \x22f_float\x22: [1], \x22f_str\x22: null, \x22f_unit\x22: {}, \x22f_opt\x22: true, \x22f_lst\x22: \x22s\x22, \x22f_par\x22: 5, \x22f_js\x22: [1, \x22a\x22], \x22f_ref\x22: 7, \x22f_raw\x22: 8, \x22f_attr\x22: 9, \x22esc\x5c\x22\x5c\x5c\x5cn\x5cr\x5ct\x22: 10}"
  in
  let synced_sub =
    assert_sync_idempotent "all_types_submodule" ~json_source:updated_cfg_json
      ~ocaml_source:all_types_src ()
  in
  Test_runner.assert_true ~msg:"preserves [@custom] attr"
    (String.includes ~affix:"[@custom]" synced_sub);
  (* Test tight braces `{a:unit}`, `{a:(int)}`, `{a:int*int}`, `{a:int[@x]}` with zero trailing trivia before `}`. *)
  List.iter
    (fun src_tight ->
      let _ =
        assert_sync_idempotent "tight_brace"
          ~options:{ Patcher.default_options with sync_codecs = false }
          ~json_source:"{\x22a\x22: 1, \x22b\x22: 2}" ~ocaml_source:src_tight
          ()
      in
      ())
    [
      "type t = {a:unit}";
      "type t = {a:(int)}";
      "type t = {a:int * int}";
      "type t = {a:int[@x]}";
      "type t = { a : int; }";
    ];
  (* Test untyped class val (`val r_ = r`), unrelated sibling class, CRLF UDT append, cyclic in-place codec sync, and default `sync_cst`. *)
  let cls_untyped_val =
    "(*\x0d\x0a*)\x0d\x0aclass keep_me () = object end\x0d\x0aclass target_c ~(r : int) () = object val r_ = r method r : int = r_ end\x0d\x0a"
  in
  let _ =
    assert_sync_idempotent "untyped_val_and_sibling_cls"
      ~options:
        {
          Patcher.default_options with
          target_name = Some "target_c";
          flavor = Some Schema_ir.Class;
          sync_codecs = false;
        }
      ~json_source:"{\x22r\x22: \x22str_now\x22}" ~ocaml_source:cls_untyped_val
      ()
  in
  let _ =
    assert_sync_idempotent "append_udt_in_crlf"
      ~options:
        {
          Patcher.default_options with
          target_name = Some "brand_new";
          sync_codecs = false;
        }
      ~json_source:"{\x22v\x22: 1}" ~ocaml_source:"(* hdr *)\x0d\x0a" ()
  in
  Test_runner.assert_true ~msg:"updates val sig in module"
    (String.includes ~affix:"val cfg_to_json : cfg -> Json_runtime.json" synced_sub);
  (* Also test finalizing newly added attributed last field in semicolon-less style (`$last` key). *)
  let no_semi_src = "type t = {\x0a  a : int option\x0a}\x0alet t_to_json x = x\x0a" in
  let with_key_last =
    assert_sync_idempotent "attr_last_no_semi"
      ~options:{ Patcher.default_options with sync_codecs = false }
      ~json_source:"{\x22a\x22: null, \x22$last\x22: 2}" ~ocaml_source:no_semi_src ()
  in
  Test_runner.assert_true ~msg:"$last has json.key without trailing semi"
    (String.includes ~affix:"[@json.key \x22$last\x22]\x0a}" with_key_last);
  let with_plain_last =
    assert_sync_idempotent "plain_last_no_semi"
      ~options:{ Patcher.default_options with standalone = true }
      ~json_source:
        "{\x22$schema\x22: \x22https://json-schema.org/draft/2020-12/schema\x22, \x22type\x22: \x22object\x22, \x22required\x22: [\x22a\x22, \x22plain_last\x22], \x22properties\x22: {\x22a\x22: {\x22type\x22: [\x22integer\x22, \x22null\x22]}, \x22plain_last\x22: {\x22type\x22: \x22integer\x22}}}"
      ~ocaml_source:no_semi_src ()
  in
  Test_runner.assert_true ~msg:"LF standalone prepends Json_runtime"
    (String.includes ~affix:"module Json_runtime" with_plain_last);
  (* Also test abstract type `type abs` upgraded to empty_object & populated record, and empty class style detection. *)
  let abs_src = "type abs\x0aclass empty_c () = object end\x0a" in
  let abs_to_empty =
    assert_sync_idempotent "abs_to_empty"
      ~options:
        {
          Patcher.default_options with
          target_name = Some "abs";
          sync_codecs = false;
        }
      ~json_source:"{\x22$schema\x22: \x22https://json-schema.org/draft/2020-12/schema\x22, \x22type\x22: \x22object\x22, \x22properties\x22: {}}"
      ~ocaml_source:abs_src ()
  in
  Test_runner.assert_true ~msg:"abs became empty_object"
    (String.includes ~affix:"type abs = unit [@@json.empty_object]" abs_to_empty);
  let abs_to_pop =
    assert_sync_idempotent "abs_to_pop"
      ~options:
        {
          Patcher.default_options with
          target_name = Some "abs";
          sync_codecs = false;
        }
      ~json_source:"{\x22k\x22: 1}" ~ocaml_source:abs_src ()
  in
  Test_runner.assert_true ~msg:"abs became record"
    (String.includes ~affix:"type abs = {" abs_to_pop);
  let empty_cls_pop =
    assert_sync_idempotent "empty_cls_pop"
      ~options:
        {
          Patcher.default_options with
          target_name = Some "empty_c";
          flavor = Some Schema_ir.Class;
          sync_codecs = false;
        }
      ~json_source:
        "{\x22$schema\x22: \x22https://json-schema.org/draft/2020-12/schema\x22, \x22type\x22: \x22object\x22, \x22required\x22: [\x22k\x22], \x22properties\x22: {\x22k\x22: {\x22type\x22: \x22integer\x22, \x22description\x22: \x22Key doc\x22, \x22x-ocaml-mutable\x22: true}}}"
      ~ocaml_source:abs_src ()
  in
  Test_runner.assert_true ~msg:"empty_c gained method k and set_k"
    (String.includes ~affix:"method k : int" empty_cls_pop
    && String.includes ~affix:"method set_k (v : int) : unit = k_ <- v" empty_cls_pop);
  (* Also test helper UDT insertion before a Class root and recursive codec sync! *)
  let cls_nested =
    assert_sync_idempotent "cls_with_nested_helper"
      ~options:
        {
          Patcher.default_options with
          target_name = Some "empty_c";
          flavor = Some Schema_ir.Class;
        }
      ~json_source:"{\x22child\x22: {\x22v\x22: 1}}" ~ocaml_source:abs_src ()
  in
  Test_runner.assert_true ~msg:"helper class prepended before empty_c"
    (String.includes ~affix:"class empty_c_child" cls_nested);
  let rec_codec_src =
    "module Json_runtime = struct end\x0atype node = { id : int }\x0alet node_to_json v = v\x0alet node_of_json v = v\x0alet node_to_json_string v = v\x0a"
  in
  let rec_schema =
    "{\x22$schema\x22: \x22https://json-schema.org/draft/2020-12/schema\x22, \x22title\x22: \x22OtherTitle\x22, \x22type\x22: \x22object\x22, \x22properties\x22: {\x22id\x22: {\x22type\x22: \x22integer\x22}, \x22next\x22: {\x22$ref\x22: \x22#\x22}, \x22arr\x22: {\x22type\x22: \x22array\x22, \x22items\x22: {\x22$ref\x22: \x22#\x22}}}}"
  in
  let synced_rec_codec =
    assert_sync_idempotent "rec_codec_sync"
      ~options:
        {
          Patcher.default_options with
          target_name = Some "node";
          standalone = true;
        }
      ~json_source:rec_schema ~ocaml_source:rec_codec_src ()
  in
  Test_runner.assert_true ~msg:"cyclic node_to_json became let rec"
    (String.includes ~affix:"let rec node_to_json" synced_rec_codec);
  let cst_direct =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"parse direct"
      (Cst_parser.parse "type d = { x : int }\x0a")
  in
  let bundle_direct =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"bundle direct"
      (Udt_to_json.extract_schema cst_direct)
  in
  let _ =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"sync_cst default opts"
      (Patcher.sync_cst bundle_direct cst_direct)
  in
  (* Test full .mli interface synchronization (class signature + record signature + standalone Json_runtime sig + val codecs). *)
  let mli_cls_src =
    String.concat "\x0a"
      [
        "(** Account interface. *)";
        "class account_sig : id:int -> obsolete:bool -> unit -> object";
        "  val id_ : int";
        "  method id : int";
        "  val obsolete_ : bool";
        "  method obsolete : bool";
        "end";
        "";
      ]
  in
  let synced_mli_cls =
    assert_sync_idempotent "mli_class_sync"
      ~options:
        {
          Patcher.default_options with
          target_name = Some "account_sig";
          flavor = Some Schema_ir.Class;
          standalone = true;
        }
      ~json_source:
        "{\x22id\x22: 1, \x22$rate\x22: 2.5, \x22email\x22: \x22a@b.c\x22, \x22child\x22: {\x22v\x22: 1}}"
      ~ocaml_source:mli_cls_src ()
  in
  Test_runner.assert_true ~msg:"mli class emits runtime sig without = struct"
    (String.includes ~affix:"module Json_runtime : sig" synced_mli_cls
    && not (String.includes ~affix:"end = struct" synced_mli_cls));
  Test_runner.assert_true ~msg:"mli class emits val codec sigs"
    (String.includes ~affix:"val account_sig_to_json :" synced_mli_cls);
  let one_mli_cls =
    "class one_sig : x:int -> m:int -> unit -> object\x0a  val x_ : int\x0a  method x : int\x0a  val mutable m_ : int\x0a  method m : int\x0a  method set_m : int -> unit\x0aend\x0a"
  in
  let synced_mli_mut =
    assert_sync_idempotent "mli_cls_same_len_type_change"
      ~options:{ Patcher.default_options with sync_codecs = false }
      ~json_source:
        "{\x22$schema\x22: \x22https://json-schema.org/draft/2020-12/schema\x22, \x22type\x22: \x22object\x22, \x22required\x22: [\x22x\x22, \x22m\x22, \x22added_mut\x22], \x22properties\x22: {\x22x\x22: {\x22type\x22: \x22string\x22}, \x22m\x22: {\x22type\x22: \x22number\x22, \x22x-ocaml-mutable\x22: true}, \x22added_mut\x22: {\x22type\x22: \x22boolean\x22, \x22x-ocaml-mutable\x22: true}}}"
      ~ocaml_source:one_mli_cls ()
  in
  Test_runner.assert_true ~msg:"mli setter updated to float -> unit and bool -> unit"
    (String.includes ~affix:"method set_m : float -> unit" synced_mli_mut
    && String.includes ~affix:"method set_added_mut : bool -> unit" synced_mli_mut);
  let two_mli_cls =
    "class one_sig : x:int -> unit -> object\x0a  val x_ : int\x0a  method x : int\x0aend\x0a"
  in
  let _ =
    assert_sync_idempotent "mli_cls_same_len_type_only"
      ~options:{ Patcher.default_options with sync_codecs = false }
      ~json_source:"{\x22x\x22: \x22now_str\x22}" ~ocaml_source:two_mli_cls ()
  in
  let _ =
    assert_sync_idempotent "mli_cls_same_len_name_change"
      ~options:{ Patcher.default_options with sync_codecs = false }
      ~json_source:"{\x22y\x22: 1}" ~ocaml_source:two_mli_cls ()
  in
  let mli_val_rec_src =
    "type cfg_sig = { k : int }\x0aval custom_helper : cfg_sig -> int\x0a"
  in
  let synced_mli_rec =
    assert_sync_idempotent "mli_val_detected_sync"
      ~options:{ Patcher.default_options with standalone = true }
      ~json_source:"{\x22k\x22: 1, \x22added\x22: \x22ok\x22}"
      ~ocaml_source:mli_val_rec_src ()
  in
  Test_runner.assert_true ~msg:"mli val auto-detected emits val codecs"
    (String.includes ~affix:"val cfg_sig_of_json :" synced_mli_rec);
  ()

(** Entrypoint for [Patcher] tests. *)
let () =
  Test_runner.run_suite "patcher"
    [
      Test_runner.test "record_and_codec_trivia_preservation"
        test_record_and_codec_trivia_preservation;
      Test_runner.test "class_and_style_variations"
        test_class_and_style_variations;
      Test_runner.test "edge_cases_and_type_variants"
        test_edge_cases_and_type_variants;
    ]
