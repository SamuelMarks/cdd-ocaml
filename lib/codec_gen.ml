(** Capability 2: Generates zero-dependency strongly-typed JSON <-> UDT codec subroutines for Records and Classes. *)

open Result_syntax

(** Configuration options for codec code generation. *)
type options = {
  standalone : bool;  (** When [true], prepends [Codec_runtime.emit_ml]/[emit_mli] so generated code has zero external dependencies. *)
  emit_docstrings : bool;  (** Whether to attach [odoc]-compliant [@param]/[@return] docstrings to every generated subroutine. *)
  runtime_module : string;  (** Module path providing [json], [decode_error], and decoder helpers (defaults to ["Json_runtime"]). *)
}

(** Default codec options ([standalone = false], [emit_docstrings = true], [runtime_module = "Json_runtime"]). *)
let default_options =
  {
    standalone = false;
    emit_docstrings = true;
    runtime_module = "Json_runtime";
  }

(** Escapes a raw JSON property name as a valid OCaml double-quoted string literal.
    @param raw Raw JSON property key.
    @return Escaped OCaml string literal with quotes. *)
let ocaml_str_lit raw =
  let buf = Buffer.create (String.length raw + 4) in
  Buffer.add_char buf '\x22';
  String.iter
    (fun c ->
      match c with
      | '\x22' -> Buffer.add_string buf "\x5c\x22"
      | '\x5c' -> Buffer.add_string buf "\x5c\x5c"
      | '\x0a' -> Buffer.add_string buf "\x5cn"
      | '\x0d' -> Buffer.add_string buf "\x5cr"
      | '\x09' -> Buffer.add_string buf "\x5ct"
      | ch -> Buffer.add_char buf ch)
    raw;
  Buffer.add_char buf '\x22';
  Buffer.contents buf

(** Generates an OCaml expression encoding [expr] of type [typ] into [<rt>.json].
    @param rt Runtime module identifier.
    @param depth Nesting depth for unique lambda variable names.
    @param typ IR type of [expr].
    @param expr OCaml expression string to encode.
    @return OCaml expression of type [<rt>.json]. *)
let rec encode_expr ~rt ~depth typ expr =
  match typ with
  | Schema_ir.T_bool -> Printf.sprintf "%s.Bool (%s)" rt expr
  | Schema_ir.T_int -> Printf.sprintf "%s.Int (%s)" rt expr
  | Schema_ir.T_float -> Printf.sprintf "%s.Float (%s)" rt expr
  | Schema_ir.T_string -> Printf.sprintf "%s.String (%s)" rt expr
  | Schema_ir.T_any_json -> expr
  | Schema_ir.T_ref target -> Printf.sprintf "%s_to_json (%s)" target expr
  | Schema_ir.T_option inner ->
      let v = Printf.sprintf "opt_%d" depth in
      Printf.sprintf "(match %s with None -> %s.Null | Some %s -> %s)" expr rt v
        (encode_expr ~rt ~depth:(depth + 1) inner v)
  | Schema_ir.T_list elem ->
      let v = Printf.sprintf "el_%d" depth in
      Printf.sprintf "%s.Array (List.map (fun %s -> %s) (%s))" rt v
        (encode_expr ~rt ~depth:(depth + 1) elem v)
        expr

(** Generates an OCaml decoder function expression `(string list -> json -> ('a, decode_error) result)` for [typ].
    @param rt Runtime module identifier.
    @param typ IR type to decode.
    @return OCaml function expression decoding a JSON value given `rev_path`. *)
let rec decoder_fn_expr ~rt typ =
  match typ with
  | Schema_ir.T_bool -> Printf.sprintf "%s.decode_bool" rt
  | Schema_ir.T_int -> Printf.sprintf "%s.decode_int" rt
  | Schema_ir.T_float -> Printf.sprintf "%s.decode_float" rt
  | Schema_ir.T_string -> Printf.sprintf "%s.decode_string" rt
  | Schema_ir.T_any_json -> "(fun _rev_path j_any -> Ok j_any)"
  | Schema_ir.T_ref target ->
      Printf.sprintf "(fun rev_p j_ref -> %s_of_json ~path:rev_p j_ref)" target
  | Schema_ir.T_option inner ->
      Printf.sprintf "(%s.decode_nullable %s)" rt (decoder_fn_expr ~rt inner)
  | Schema_ir.T_list elem ->
      Printf.sprintf "(%s.decode_list %s)" rt (decoder_fn_expr ~rt elem)

(** Renders the docstring for a codec subroutine role.
    @param udt_name Name of the UDT.
    @param role Codec role.
    @return Formatted OCaml docstring ending with newline. *)
let role_docstring ~udt_name role =
  let body =
    match role with
    | Cst.To_json ->
        Printf.sprintf
          "Serializes a [%s] value into a JSON AST.\x0a@param value [%s] instance to encode.\x0a@return Encoded JSON value."
          udt_name udt_name
    | Cst.Of_json ->
        Printf.sprintf
          "Deserializes a [%s] value from a JSON AST.\x0a@param path Optional reversed JSON breadcrumb path.\x0a@param json JSON AST value to decode.\x0a@return [Ok %s] or [Error decode_error]."
          udt_name udt_name
    | Cst.To_json_string ->
        Printf.sprintf
          "Serializes a [%s] value into an RFC 8259 JSON string.\x0a@param pretty Whether to pretty-print with indentation (defaults to [false]).\x0a@param value [%s] instance to serialize.\x0a@return RFC 8259 JSON text."
          udt_name udt_name
    | Cst.Of_json_string ->
        Printf.sprintf
          "Parses and deserializes a [%s] value from raw RFC 8259 JSON text.\x0a@param input Raw UTF-8 JSON string.\x0a@return [Ok %s] or [Error decode_error]."
          udt_name udt_name
  in
  Trivia.format_docstring body ^ "\x0a"

(** Emits the body of `<udt>_to_json`.
    @param rt Runtime module name.
    @param udt Target UDT.
    @return Multi-line OCaml expression body. *)
let emit_to_json_body ~rt (udt : Schema_ir.udt) =
  match (udt.flavor, udt.fields) with
  | Schema_ir.Record, [] ->
      Printf.sprintf "  let () = value in\x0a  %s.Object []" rt
  | Schema_ir.Class, [] ->
      Printf.sprintf "  ignore (value : %s);\x0a  %s.Object []"
        udt.ocaml_type_name rt
  | flavor, fields ->
      let entries =
        List.map
          (fun (f : Schema_ir.field) ->
            let access =
              match flavor with
              | Schema_ir.Record -> "value." ^ f.ocaml_name
              | Schema_ir.Class -> "value#" ^ f.ocaml_name
            in
            let key_lit = ocaml_str_lit f.json_name in
            match (f.required, f.field_type) with
            | false, Schema_ir.T_option inner ->
                Printf.sprintf
                  "    (match %s with None -> [] | Some fv -> [ (%s, %s) ])"
                  access key_lit
                  (encode_expr ~rt ~depth:0 inner "fv")
            | _, ft ->
                Printf.sprintf "    [ (%s, %s) ]" key_lit
                  (encode_expr ~rt ~depth:0 ft access))
          fields
      in
      Printf.sprintf "  %s.Object\x0a    (List.concat\x0a       [\x0a%s\x0a       ])"
        rt
        (String.concat ";\x0a" entries)

(** Emits the body of `<udt>_of_json`.
    @param rt Runtime module name.
    @param udt Target UDT.
    @return Multi-line OCaml expression body. *)
let emit_of_json_body ~rt (udt : Schema_ir.udt) =
  match (udt.flavor, udt.fields) with
  | Schema_ir.Record, [] ->
      Printf.sprintf
        "  Result.map (fun _kv -> ()) (%s.expect_object path json)" rt
  | Schema_ir.Class, [] ->
      Printf.sprintf
        "  Result.map (fun _kv -> new %s ()) (%s.expect_object path json)"
        udt.ocaml_type_name rt
  | flavor, fields ->
      let steps =
        List.mapi
          (fun idx (f : Schema_ir.field) ->
            let var_name = Printf.sprintf "f_%d" idx in
            let key_lit = ocaml_str_lit f.json_name in
            let indent = String.make (4 + (idx * 2)) ' ' in
            let decode_rhs =
              match (f.required, f.field_type) with
              | false, Schema_ir.T_option inner ->
                  Printf.sprintf
                    "(match %s.find_field %s kv with None | Some %s.Null -> Ok None | Some raw_v -> Result.map (fun x -> Some x) (%s (%s :: path) raw_v))"
                    rt key_lit rt (decoder_fn_expr ~rt inner) key_lit
              | _, ft ->
                  Printf.sprintf
                    "(match %s.find_field %s kv with None -> Error (%s.Missing_field { path = List.rev path; field = %s }) | Some raw_v -> %s (%s :: path) raw_v)"
                    rt key_lit rt key_lit (decoder_fn_expr ~rt ft) key_lit
            in
            (var_name, f.ocaml_name, indent, decode_rhs))
          fields
      in
      let final_indent = String.make (4 + (List.length fields * 2)) ' ' in
      let construct_expr =
        match flavor with
        | Schema_ir.Record ->
            let assigns =
              List.map
                (fun (vname, oname, _, _) ->
                  Printf.sprintf "%s = %s" oname vname)
                steps
            in
            Printf.sprintf "%sOk { %s }" final_indent
              (String.concat "; " assigns)
        | Schema_ir.Class ->
            let args =
              List.map
                (fun (vname, oname, _, _) ->
                  Printf.sprintf "~%s:%s" oname vname)
                steps
            in
            Printf.sprintf "%sOk (new %s %s ())" final_indent
              udt.ocaml_type_name (String.concat " " args)
      in
      let nested =
        List.fold_right
          (fun (vname, _, indent, rhs) inner_code ->
            Printf.sprintf
              "%smatch %s with\x0a%s| Error e -> Error e\x0a%s| Ok %s ->\x0a%s"
              indent rhs indent indent vname inner_code)
          steps construct_expr
      in
      Printf.sprintf
        "  match %s.expect_object path json with\x0a  | Error e -> Error e\x0a  | Ok kv ->\x0a%s"
        rt nested

(** Emits a single [.ml] codec subroutine binding ([to_json], [of_json], [to_json_string], or [of_json_string]) for [udt].
    @param options Optional codec configuration (defaults to [default_options]).
    @param include_doc Whether to prepend a docstring before [lead_kw] (set [false] when preserving existing CST leading trivia).
    @param is_rec Whether to include [rec] after [let].
    @param lead_kw Leading keyword (["let"] or ["and"]).
    @param udt UDT specification.
    @param role Specific codec subroutine role to emit.
    @return Formatted OCaml 5.5 function definition snippet. *)
let emit_single_binding ?(options = default_options) ~include_doc ~is_rec
    ~lead_kw (udt : Schema_ir.udt) role =
  let rt = options.runtime_module in
  let name = udt.ocaml_type_name in
  let doc_prefix =
    if include_doc && options.emit_docstrings then
      role_docstring ~udt_name:name role
    else ""
  in
  let rec_part =
    if is_rec && String.equal lead_kw "let" then " rec" else ""
  in
  match role with
  | Cst.To_json ->
      Printf.sprintf "%s%s%s %s_to_json (value : %s) : %s.json =\x0a%s"
        doc_prefix lead_kw rec_part name name rt (emit_to_json_body ~rt udt)
  | Cst.Of_json ->
      Printf.sprintf
        "%s%s%s %s_of_json ?(path : string list = []) (json : %s.json) : (%s, %s.decode_error) result =\x0a%s"
        doc_prefix lead_kw rec_part name rt name rt (emit_of_json_body ~rt udt)
  | Cst.To_json_string ->
      Printf.sprintf
        "%s%s %s_to_json_string ?(pretty : bool = false) (value : %s) : string =\x0a  %s.to_string ~pretty (%s_to_json value)"
        doc_prefix lead_kw name name rt name
  | Cst.Of_json_string ->
      Printf.sprintf
        "%s%s %s_of_json_string (input : string) : (%s, %s.decode_error) result =\x0a  Result.bind (%s.parse_string input) (%s_of_json ~path:[])"
        doc_prefix lead_kw name name rt rt name

(** Emits a single [.mli] codec [val] signature item for [udt] and [role].
    @param options Optional codec configuration (defaults to [default_options]).
    @param include_doc Whether to prepend a docstring before [val].
    @param udt UDT specification.
    @param role Specific codec subroutine role to emit.
    @return Formatted OCaml 5.5 [val] signature snippet. *)
let emit_single_sig ?(options = default_options) ~include_doc
    (udt : Schema_ir.udt) role =
  let rt = options.runtime_module in
  let name = udt.ocaml_type_name in
  let doc_prefix =
    if include_doc && options.emit_docstrings then
      role_docstring ~udt_name:name role
    else ""
  in
  match role with
  | Cst.To_json ->
      Printf.sprintf "%sval %s_to_json : %s -> %s.json" doc_prefix name name rt
  | Cst.Of_json ->
      Printf.sprintf
        "%sval %s_of_json : ?path:string list -> %s.json -> (%s, %s.decode_error) result"
        doc_prefix name rt name rt
  | Cst.To_json_string ->
      Printf.sprintf "%sval %s_to_json_string : ?pretty:bool -> %s -> string"
        doc_prefix name name
  | Cst.Of_json_string ->
      Printf.sprintf
        "%sval %s_of_json_string : string -> (%s, %s.decode_error) result"
        doc_prefix name name rt

(** Emits all [.ml] codec subroutines (and optional [Json_runtime]) for a [Schema_ir.schema_bundle].
    @param options Optional codec configuration (defaults to [default_options]).
    @param bundle UDT schema bundle.
    @return Formatted OCaml 5.5 [.ml] codec definitions. *)
let emit_codecs_ml ?(options = default_options)
    (bundle : Schema_ir.schema_bundle) =
  let runtime_header =
    if options.standalone then Codec_runtime.emit_ml () ^ "\x0a" else ""
  in
  let cyclic = Schema_ir.has_cycle bundle.definitions in
  let blocks =
    if cyclic then
      let to_group =
        List.mapi
          (fun idx u ->
            let kw = if idx = 0 then "let" else "and" in
            emit_single_binding ~options ~include_doc:true ~is_rec:(idx = 0)
              ~lead_kw:kw u Cst.To_json)
          bundle.definitions
      in
      let of_group =
        List.mapi
          (fun idx u ->
            let kw = if idx = 0 then "let" else "and" in
            emit_single_binding ~options ~include_doc:true ~is_rec:(idx = 0)
              ~lead_kw:kw u Cst.Of_json)
          bundle.definitions
      in
      let str_wrappers =
        List.concat_map
          (fun u ->
            [
              emit_single_binding ~options ~include_doc:true ~is_rec:false
                ~lead_kw:"let" u Cst.To_json_string;
              emit_single_binding ~options ~include_doc:true ~is_rec:false
                ~lead_kw:"let" u Cst.Of_json_string;
            ])
          bundle.definitions
      in
      [ String.concat "\x0a\x0a" to_group; String.concat "\x0a\x0a" of_group ]
      @ str_wrappers
    else
      List.concat_map
        (fun u ->
          [
            emit_single_binding ~options ~include_doc:true ~is_rec:false
              ~lead_kw:"let" u Cst.To_json;
            emit_single_binding ~options ~include_doc:true ~is_rec:false
              ~lead_kw:"let" u Cst.Of_json;
            emit_single_binding ~options ~include_doc:true ~is_rec:false
              ~lead_kw:"let" u Cst.To_json_string;
            emit_single_binding ~options ~include_doc:true ~is_rec:false
              ~lead_kw:"let" u Cst.Of_json_string;
          ])
        bundle.definitions
  in
  runtime_header ^ String.concat "\x0a\x0a" blocks ^ "\x0a"

(** Emits all [.mli] codec signatures (and optional [Json_runtime] sig) for a [Schema_ir.schema_bundle].
    @param options Optional codec configuration (defaults to [default_options]).
    @param bundle UDT schema bundle.
    @return Formatted OCaml 5.5 [.mli] codec signatures. *)
let emit_codecs_mli ?(options = default_options)
    (bundle : Schema_ir.schema_bundle) =
  let runtime_header =
    if options.standalone then Codec_runtime.emit_mli () ^ "\x0a" else ""
  in
  let sigs =
    List.concat_map
      (fun u ->
        [
          emit_single_sig ~options ~include_doc:true u Cst.To_json;
          emit_single_sig ~options ~include_doc:true u Cst.Of_json;
          emit_single_sig ~options ~include_doc:true u Cst.To_json_string;
          emit_single_sig ~options ~include_doc:true u Cst.Of_json_string;
        ])
      bundle.definitions
  in
  runtime_header ^ String.concat "\x0a\x0a" sigs ^ "\x0a"

(** Parses existing OCaml UDT source code and emits [.ml] or [.mli] codec subroutines for its UDT(s).
    @param is_mli When [true], emits [.mli] [val] signature items instead of [.ml] [let] bindings (defaults to [false]).
    @param target_name Optional target root UDT name.
    @param options Optional codec configuration (defaults to [default_options]).
    @param ocaml_source Existing OCaml [.ml] or [.mli] source containing Record/Class definitions.
    @return [Ok codecs_code] or [Error err]. *)
let from_ocaml_source ?(is_mli = false) ?target_name
    ?(options = default_options) ocaml_source =
  let* cst = Cst_parser.parse ocaml_source in
  let+ bundle = Udt_to_json.extract_schema ?target_name cst in
  if is_mli then emit_codecs_mli ~options bundle
  else emit_codecs_ml ~options bundle
