(** Capability 0: Emits idiomatic OCaml 5.5 Record and Class declarations from JSON Schema or Sample JSON. *)

open Result_syntax

(** Code generation configuration controlling target UDT syntax and formatting. *)
type options = {
  flavor : Schema_ir.udt_flavor;  (** Whether to emit OCaml [Record]s or [Class]es. *)
  root_name : string;  (** Default name for the root UDT when untitled (defaults to ["root"]). *)
  indent : int;  (** Number of spaces per indentation level (defaults to [2]). *)
  emit_docstrings : bool;  (** Whether to emit [odoc]-compliant [(** ... *)] docstrings on all items. *)
  json_type_ref : string;  (** OCaml type expression used for dynamic [T_any_json] fields (defaults to ["Json_runtime.json"]). *)
}

(** Default code-generation options ([Record], [root_name = "root"], [indent = 2], [emit_docstrings = true], [json_type_ref = "Json_runtime.json"]). *)
let default_options =
  {
    flavor = Schema_ir.Record;
    root_name = "root";
    indent = 2;
    emit_docstrings = true;
    json_type_ref = "Json_runtime.json";
  }

(** Escapes a raw JSON key into an OCaml double-quoted string literal.
    @param raw Raw JSON property key.
    @return Escaped OCaml string literal including surrounding quotes. *)
let ocaml_string_literal raw =
  let buf = Buffer.create (String.length raw + 4) in
  Buffer.add_char buf '\x22';
  String.iter
    (fun ch ->
      match ch with
      | '\x22' -> Buffer.add_string buf "\x5c\x22"
      | '\x5c' -> Buffer.add_string buf "\x5c\x5c"
      | '\x0a' -> Buffer.add_string buf "\x5cn"
      | '\x0d' -> Buffer.add_string buf "\x5cr"
      | '\x09' -> Buffer.add_string buf "\x5ct"
      | c -> Buffer.add_char buf c)
    raw;
  Buffer.add_char buf '\x22';
  Buffer.contents buf

(** Builds trailing field/method attribute suffixes ([[@json.key "..."]] and [[@json.nullable]]).
    @param f IR field specification.
    @return Space-prefixed attribute suffix string (or [""] if none needed). *)
let field_attr_suffix (f : Schema_ir.field) =
  let key_attr =
    if String.equal f.json_name f.ocaml_name then ""
    else Printf.sprintf " [@json.key %s]" (ocaml_string_literal f.json_name)
  in
  let nullable_attr =
    match (f.required, f.field_type) with
    | true, Schema_ir.T_option _ -> " [@json.nullable]"
    | _ -> ""
  in
  key_attr ^ nullable_attr

(** Resolves the human-readable documentation summary for a UDT.
    @param u UDT definition.
    @return Non-empty description text. *)
let udt_summary (u : Schema_ir.udt) =
  match u.doc with
  | Some d when not (String.is_empty (String.trim d)) -> String.trim d
  | _ -> Printf.sprintf "Represents the [%s] JSON object." u.json_title

(** Resolves the human-readable documentation summary for a field.
    @param f Field specification.
    @return Non-empty description text. *)
let field_summary (f : Schema_ir.field) =
  match f.doc with
  | Some d when not (String.is_empty (String.trim d)) -> String.trim d
  | _ -> Printf.sprintf "JSON property [%s]." f.json_name

(** Emits a single record UDT declaration (both [.ml] and [.mli] share identical record syntax).
    @param options Active emitter options.
    @param kw Leading keyword (["type"] or ["and"]).
    @param u UDT definition to render as a record.
    @return Formatted OCaml record declaration string. *)
let emit_record_decl ~options ~kw (u : Schema_ir.udt) =
  let pad = String.make (max 0 options.indent) ' ' in
  let top_doc =
    if options.emit_docstrings then
      Trivia.format_docstring (udt_summary u) ^ "\x0a"
    else ""
  in
  match u.fields with
  | [] ->
      Printf.sprintf "%s%s %s = unit [@@json.empty_object]" top_doc kw
        u.ocaml_type_name
  | fields ->
      let rendered_fields =
        List.map
          (fun (f : Schema_ir.field) ->
            let fdoc_suffix =
              if options.emit_docstrings then
                let one_line =
                  String.replace_all ~sub:"\x0a" ~by:" " (field_summary f)
                in
                "  " ^ Trivia.format_docstring one_line
              else ""
            in
            let mut_prefix = if f.mutable_field then "mutable " else "" in
            let typ_str =
              Schema_ir.typ_to_ocaml_string ~json_type_ref:options.json_type_ref
                f.field_type
            in
            let attrs = field_attr_suffix f in
            Printf.sprintf "%s%s%s : %s%s;%s" pad mut_prefix f.ocaml_name
              typ_str attrs fdoc_suffix)
          fields
      in
      Printf.sprintf "%s%s %s = {\x0a%s\x0a}" top_doc kw u.ocaml_type_name
        (String.concat "\x0a" rendered_fields)

(** Emits a single [.ml] class UDT implementation declaration.
    @param options Active emitter options.
    @param kw Leading keyword (["class"] or ["and"]).
    @param u UDT definition to render as an OCaml class.
    @return Formatted OCaml [.ml] class declaration string. *)
let emit_class_ml_decl ~options ~kw (u : Schema_ir.udt) =
  let pad = String.make (max 0 options.indent) ' ' in
  let param_doc_lines =
    List.map
      (fun (f : Schema_ir.field) ->
        Printf.sprintf "@param %s %s" f.ocaml_name (field_summary f))
      u.fields
    @ [ "@param () Unit constructor terminator." ]
  in
  let top_doc =
    if options.emit_docstrings then
      let body = String.concat "\x0a" (udt_summary u :: param_doc_lines) in
      Trivia.format_docstring body ^ "\x0a"
    else ""
  in
  let params_str =
    let labeled =
      List.map
        (fun (f : Schema_ir.field) ->
          let t_s =
            Schema_ir.typ_to_ocaml_string ~json_type_ref:options.json_type_ref
              f.field_type
          in
          Printf.sprintf "~(%s : %s)" f.ocaml_name t_s)
        u.fields
    in
    String.concat " " (labeled @ [ "()" ])
  in
  let vals_and_methods =
    List.concat_map
      (fun (f : Schema_ir.field) ->
        let t_s =
          Schema_ir.typ_to_ocaml_string ~json_type_ref:options.json_type_ref
            f.field_type
        in
        let backing = f.ocaml_name ^ "_" in
        let val_doc =
          if options.emit_docstrings then
            Trivia.format_docstring ~indent:pad
              (Printf.sprintf "Backing storage for [%s]." f.ocaml_name)
            ^ "\x0a"
          else ""
        in
        let mut_kw = if f.mutable_field then "mutable " else "" in
        let val_line =
          Printf.sprintf "%s%sval %s%s : %s = %s" val_doc pad mut_kw backing t_s
            f.ocaml_name
        in
        let get_doc =
          if options.emit_docstrings then
            Trivia.format_docstring ~indent:pad
              (Printf.sprintf "%s\x0a@return Current [%s] value."
                 (field_summary f) f.ocaml_name)
            ^ "\x0a"
          else ""
        in
        let attrs = field_attr_suffix f in
        let get_line =
          Printf.sprintf "%s%smethod %s : %s = %s%s" get_doc pad f.ocaml_name
            t_s backing attrs
        in
        if f.mutable_field then
          let set_doc =
            if options.emit_docstrings then
              Trivia.format_docstring ~indent:pad
                (Printf.sprintf
                   "Updates [%s].\x0a@param v New [%s] value.\x0a@return Unit."
                   f.ocaml_name f.ocaml_name)
              ^ "\x0a"
            else ""
          in
          let set_line =
            Printf.sprintf "%s%smethod set_%s (v : %s) : unit = %s <- v" set_doc
              pad f.ocaml_name t_s backing
          in
          [ val_line; get_line; set_line ]
        else [ val_line; get_line ])
      u.fields
  in
  let inside =
    if List.is_empty vals_and_methods then " "
    else "\x0a" ^ String.concat "\x0a\x0a" vals_and_methods ^ "\x0a"
  in
  Printf.sprintf "%s%s %s %s = object%send" top_doc kw u.ocaml_type_name
    params_str inside

(** Emits a single [.mli] class signature declaration.
    @param options Active emitter options.
    @param kw Leading keyword (["class"] or ["and"]).
    @param u UDT definition to render as an OCaml [.mli] class specification.
    @return Formatted OCaml [.mli] class specification string. *)
let emit_class_mli_decl ~options ~kw (u : Schema_ir.udt) =
  let pad = String.make (max 0 options.indent) ' ' in
  let top_doc =
    if options.emit_docstrings then
      Trivia.format_docstring (udt_summary u) ^ "\x0a"
    else ""
  in
  let sig_arrows =
    List.map
      (fun (f : Schema_ir.field) ->
        let t_s =
          Schema_ir.typ_to_ocaml_string ~json_type_ref:options.json_type_ref
            f.field_type
        in
        Printf.sprintf "%s:%s ->" f.ocaml_name t_s)
      u.fields
    @ [ "unit ->" ]
  in
  let members =
    List.concat_map
      (fun (f : Schema_ir.field) ->
        let t_s =
          Schema_ir.typ_to_ocaml_string ~json_type_ref:options.json_type_ref
            f.field_type
        in
        let backing = f.ocaml_name ^ "_" in
        let mut_kw = if f.mutable_field then "mutable " else "" in
        let val_doc =
          if options.emit_docstrings then
            Trivia.format_docstring ~indent:pad
              (Printf.sprintf "Backing storage for [%s]." f.ocaml_name)
            ^ "\x0a"
          else ""
        in
        let val_line =
          Printf.sprintf "%s%sval %s%s : %s" val_doc pad mut_kw backing t_s
        in
        let get_doc =
          if options.emit_docstrings then
            Trivia.format_docstring ~indent:pad
              (Printf.sprintf "%s\x0a@return Current [%s] value."
                 (field_summary f) f.ocaml_name)
            ^ "\x0a"
          else ""
        in
        let attrs = field_attr_suffix f in
        let get_line =
          Printf.sprintf "%s%smethod %s : %s%s" get_doc pad f.ocaml_name t_s
            attrs
        in
        if f.mutable_field then
          let set_doc =
            if options.emit_docstrings then
              Trivia.format_docstring ~indent:pad
                (Printf.sprintf
                   "Updates [%s].\x0a@param v New [%s] value.\x0a@return Unit."
                   f.ocaml_name f.ocaml_name)
              ^ "\x0a"
            else ""
          in
          let set_line =
            Printf.sprintf "%s%smethod set_%s : %s -> unit" set_doc pad
              f.ocaml_name t_s
          in
          [ val_line; get_line; set_line ]
        else [ val_line; get_line ])
      u.fields
  in
  let inside =
    if List.is_empty members then " "
    else "\x0a" ^ String.concat "\x0a\x0a" members ^ "\x0a"
  in
  Printf.sprintf "%s%s %s :\x0a%s%s\x0a%sobject%send" top_doc kw
    u.ocaml_type_name pad
    (String.concat ("\x0a" ^ pad) sig_arrows)
    pad inside

(** Emits OCaml 5.5 [.ml] UDT declarations for a resolved [Schema_ir.schema_bundle].
    @param options Optional emitter configuration (defaults to [default_options]).
    @param bundle Resolved UDT schema bundle.
    @return Formatted OCaml 5.5 [.ml] declaration snippet. *)
let emit_ml ?(options = default_options) (bundle : Schema_ir.schema_bundle) =
  let cyclic = Schema_ir.has_cycle bundle.definitions in
  let blocks =
    List.mapi
      (fun idx (u : Schema_ir.udt) ->
        match options.flavor with
        | Schema_ir.Record ->
            let kw = if cyclic && idx > 0 then "and" else "type" in
            emit_record_decl ~options ~kw u
        | Schema_ir.Class ->
            let kw = if cyclic && idx > 0 then "and" else "class" in
            emit_class_ml_decl ~options ~kw u)
      bundle.definitions
  in
  String.concat "\x0a\x0a" blocks ^ "\x0a"

(** Emits companion OCaml 5.5 [.mli] UDT interface declarations for a [Schema_ir.schema_bundle].
    @param options Optional emitter configuration (defaults to [default_options]).
    @param bundle Resolved UDT schema bundle.
    @return Formatted OCaml 5.5 [.mli] interface snippet. *)
let emit_mli ?(options = default_options) (bundle : Schema_ir.schema_bundle) =
  let cyclic = Schema_ir.has_cycle bundle.definitions in
  let blocks =
    List.mapi
      (fun idx (u : Schema_ir.udt) ->
        match options.flavor with
        | Schema_ir.Record ->
            let kw = if cyclic && idx > 0 then "and" else "type" in
            emit_record_decl ~options ~kw u
        | Schema_ir.Class ->
            let kw = if cyclic && idx > 0 then "and" else "class" in
            emit_class_mli_decl ~options ~kw u)
      bundle.definitions
  in
  String.concat "\x0a\x0a" blocks ^ "\x0a"

(** Parses raw JSON text (auto-detecting Schema vs Sample unless [mode] is given) and emits OCaml 5.5 UDT [.ml] code.
    @param mode Optional input dispatch mode (defaults to [Json_infer.Auto]).
    @param options Optional emitter configuration (defaults to [default_options]).
    @param json_str Raw JSON Schema or Sample JSON text.
    @return [Ok ocaml_ml_code] or [Error err]. *)
let of_json_string ?(mode = Json_infer.Auto) ?(options = default_options)
    json_str =
  let* json = Json.parse json_str in
  let+ bundle =
    Json_infer.parse_json_input ~mode ~root_name:options.root_name
      ~flavor:options.flavor json
  in
  emit_ml ~options bundle
