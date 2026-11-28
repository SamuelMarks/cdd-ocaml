(** Capability 3: Lossless trivia-preserving surgical in-place synchronizer for OCaml 5.5 Records, Classes, and JSON Codecs. *)

open Result_syntax

(** Detected formatting conventions of an existing OCaml UDT in a source file. *)
type udt_style = {
  indent : string;  (** Indentation string preceding record/class members (2 spaces, 4 spaces, or tab). *)
  newline : string;  (** Line-ending sequence ([LF] or [CRLF]). *)
  colon_prefix : string;  (** Horizontal spacing immediately before [:] (e.g., [" "] or [""]). *)
  colon_suffix : string;  (** Horizontal spacing immediately after [:] (e.g., [" "]). *)
  trailing_semi : bool;  (** Whether the final field of a record uses a trailing semicolon [;]. *)
}

(** Configuration options for [sync] and [sync_cst]. *)
type options = {
  is_mli : bool option;  (** Optional [.mli] interface mode override ([None] auto-detects from signature constructs in the CST). *)
  flavor : Schema_ir.udt_flavor option;  (** Optional flavor override when appending new UDTs ([None] preserves existing UDT flavor or defaults to [Record]). *)
  mode : Json_infer.input_mode;  (** JSON input mode ([Auto], [Schema], or [Sample]). *)
  target_name : string option;  (** Optional target root UDT name ([None] uses schema title or existing root UDT). *)
  sync_codecs : bool;  (** When [true], updates existing [<udt>_to_json]/[<udt>_of_json] subroutines preserving trivia above/below (and appends missing codecs). *)
  standalone : bool;  (** When [true] and [sync_codecs = true], ensures [module Json_runtime] is present. *)
  json_type_ref : string;  (** OCaml type expression used for dynamic [T_any_json] fields (defaults to ["Json_runtime.json"]). *)
}

(** Default synchronization options ([is_mli = None], [flavor = None], [mode = Auto], [target_name = None], [sync_codecs = true], [standalone = false], [json_type_ref = "Json_runtime.json"]). *)
let default_options =
  {
    is_mli = None;
    flavor = None;
    mode = Json_infer.Auto;
    target_name = None;
    sync_codecs = true;
    standalone = false;
    json_type_ref = "Json_runtime.json";
  }

(** Detects whether a parsed [Cst.source_file] represents an [.mli] signature rather than an [.ml] implementation.
    @param cst Source file CST to inspect.
    @return [true] when signature-only constructs ([val] items or [class name : ...] specs) appear in [cst]. *)
let detect_is_mli (cst : Cst.source_file) =
  let rec has_sig_item items =
    List.exists
      (fun it ->
        match it with
        | Cst.Codec_decl_group cbs ->
            List.exists (fun (cb : Cst.codec_binding) -> cb.cb_is_sig) cbs
        | Cst.Class_decl_group cds ->
            List.exists
              (fun (cd : Cst.class_decl) ->
                match cd.cd_sep.kind with Token.Colon -> true | _ -> false)
              cds
        | Cst.Raw_structure_item ({ Token.kind = Token.Kw_val; _ } :: _) -> true
        | Cst.Module_decl { mod_name; mod_items; _ }
          when not (String.equal mod_name.text "Json_runtime") ->
            has_sig_item mod_items
        | _ -> false)
      items
  in
  has_sig_item cst.items

(** Detects whether a CST uses [CRLF] or [LF] line endings.
    @param cst Source file CST to inspect.
    @return CRLF string if any [Trivia.Newline] token uses CRLF, else LF string. *)
let detect_file_newline (cst : Cst.source_file) =
  let toks = Cst.source_file_tokens cst in
  let has_crlf =
    List.exists
      (fun (tok : Token.t) ->
        let check_tr (tr : Trivia.t) =
          String.equal tr.text "\x0d\x0a"
        in
        List.exists check_tr tok.leading_trivia
        || List.exists check_tr tok.trailing_trivia)
      toks
  in
  if has_crlf then "\x0d\x0a" else "\x0a"

(** Extracts trailing horizontal indentation whitespace at the end of a [leading_trivia] list.
    @param trs Leading trivia list of a member token.
    @return [Some ws] if the last trivia item is [Whitespace], else [None]. *)
let extract_leading_indent trs =
  match List.rev trs with
  | { Trivia.kind = Trivia.Whitespace; text; _ } :: _ -> Some text
  | _ -> None

(** Detects the indentation, newline, colon spacing, and trailing-semicolon style of a Record CST declaration.
    @param default_newline Fallback newline sequence detected from the enclosing file.
    @param td Record [Cst.type_decl] node to inspect.
    @return Detected [udt_style]. *)
let detect_record_style ~default_newline (td : Cst.type_decl) =
  match td.td_kind with
  | Cst.Record_type { fields = first_rf :: _ as fields; _ } ->
      let first_lead_tok =
        Option.value ~default:first_rf.rf_name first_rf.rf_mutable
      in
      let indent =
        Option.value ~default:"  "
          (extract_leading_indent first_lead_tok.leading_trivia)
      in
      let colon_prefix =
        match first_rf.rf_name.trailing_trivia with
        | { Trivia.kind = Trivia.Whitespace; text; _ } :: _ -> text
        | _ -> ""
      in
      let colon_suffix =
        match first_rf.rf_colon.trailing_trivia with
        | { Trivia.kind = Trivia.Whitespace; text; _ } :: _ -> text
        | _ -> ""
      in
      let trailing_semi =
        List.fold_left
          (fun _ (rf : Cst.record_field) -> Option.is_some rf.rf_semi)
          true fields
      in
      {
        indent;
        newline = default_newline;
        colon_prefix;
        colon_suffix;
        trailing_semi;
      }
  | _ ->
      {
        indent = "  ";
        newline = default_newline;
        colon_prefix = " ";
        colon_suffix = " ";
        trailing_semi = true;
      }

(** Detects the indentation and newline style of a Class CST declaration.
    @param default_newline Fallback newline sequence detected from the enclosing file.
    @param cd Class [Cst.class_decl] node to inspect.
    @return Detected [udt_style]. *)
let detect_class_style ~default_newline (cd : Cst.class_decl) =
  let first_member_indent =
    List.find_map
      (fun cf ->
        let first_triv = ref None in
        List.iter
          (fun (t : Token.t) ->
            if Option.is_none !first_triv then
              first_triv := Some t.leading_trivia)
          (Cst.class_field_tokens cf);
        Option.bind !first_triv extract_leading_indent)
      cd.cd_fields
  in
  {
    indent = Option.value ~default:"  " first_member_indent;
    newline = default_newline;
    colon_prefix = " ";
    colon_suffix = " ";
    trailing_semi = true;
  }

(** Escapes a raw JSON key as an OCaml string literal.
    @param s Raw JSON property name.
    @return Quoted OCaml string literal. *)
let ocaml_quote s =
  let buf = Buffer.create (String.length s + 4) in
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
    s;
  Buffer.add_char buf '\x22';
  Buffer.contents buf

(** Replaces [trailing_trivia] on the last token of a token list.
    @param trailing New trailing trivia list.
    @param ts Token list.
    @return Updated token list. *)
let set_last_tok_trailing trailing ts =
  let n = List.length ts in
  List.mapi
    (fun idx (tok : Token.t) ->
      if Int.equal idx (n - 1) then { tok with trailing_trivia = trailing }
      else tok)
    ts

(** Replaces the [trailing_trivia] on the final token of a [Cst.type_expr].
    @param trailing New trailing trivia list for the final token.
    @param te CST type expression to update.
    @return Updated [Cst.type_expr]. *)
let set_type_expr_trailing trailing te =
  Cst.Te_raw (set_last_tok_trailing trailing (Cst.type_expr_tokens te))

(** Gets the [trailing_trivia] of the final token of a [Cst.type_expr].
    @param te Type expression node.
    @return Trailing trivia of the last token in [te]. *)
let get_type_expr_trailing te =
  List.fold_left
    (fun _ (t : Token.t) -> t.trailing_trivia)
    []
    (Cst.type_expr_tokens te)

(** Builds a synthetic [Cst.attribute] for `[@json.key "<json_name>"]`.
    @param json_name Exact JSON property key.
    @return Constructed [Cst.attribute]. *)
let make_json_key_attr json_name =
  let ws = Trivia.make_synthetic Trivia.Whitespace " " in
  let sp1 = Trivia.make_synthetic Trivia.Whitespace " " in
  let q = ocaml_quote json_name in
  {
    Cst.attr_open = Token.make_synthetic ~leading:[ ws ] Token.Lbracket_at "[@";
    attr_payload =
      [
        Token.make_synthetic (Token.Lident "json") "json";
        Token.make_synthetic Token.Dot ".";
        Token.make_synthetic ~trailing:[ sp1 ] (Token.Lident "key") "key";
        Token.make_synthetic (Token.String_lit q) q;
      ];
    attr_close = Token.make_synthetic Token.Rbracket "]";
  }

(** Builds a synthetic [Cst.attribute] for `[@json.nullable]`.
    @param () Unit argument.
    @return Constructed [Cst.attribute]. *)
let make_nullable_attr () =
  let ws = Trivia.make_synthetic Trivia.Whitespace " " in
  {
    Cst.attr_open = Token.make_synthetic ~leading:[ ws ] Token.Lbracket_at "[@";
    attr_payload =
      [
        Token.make_synthetic (Token.Lident "json") "json";
        Token.make_synthetic Token.Dot ".";
        Token.make_synthetic (Token.Lident "nullable") "nullable";
      ];
    attr_close = Token.make_synthetic Token.Rbracket "]";
  }

(** Updates an attribute list to reflect [json_name] vs [ocaml_name] and required-nullability,
    while keeping all unrelated custom user attributes untouched.
    @param ocaml_name OCaml field/method identifier.
    @param f Target IR field specification.
    @param existing_attrs Original attribute list.
    @return Updated attribute list. *)
let sync_field_attrs ~ocaml_name (f : Schema_ir.field) existing_attrs =
  let user_attrs =
    List.filter
      (fun a ->
        not
          (Cst.has_attr_named "json.key" [ a ]
          || Cst.has_attr_named "key" [ a ]
          || Cst.has_attr_named "json.nullable" [ a ]))
      existing_attrs
  in
  let key_attrs =
    if String.equal f.json_name ocaml_name then []
    else [ make_json_key_attr f.json_name ]
  in
  let null_attrs =
    match (f.required, f.field_type) with
    | true, Schema_ir.T_option _ -> [ make_nullable_attr () ]
    | _ -> []
  in
  user_attrs @ key_attrs @ null_attrs

(** Parses an IR [Schema_ir.typ] into a clean [Cst.type_expr] using [json_type_ref].
    @param json_type_ref OCaml type name for [T_any_json].
    @param typ Target IR type.
    @return [Ok type_expr] or [Error err]. *)
let ir_type_to_cst ~json_type_ref typ =
  let s = Schema_ir.typ_to_ocaml_string ~json_type_ref typ in
  Cst_parser.parse_type_string s

(** Synthesizes a brand-new [Cst.record_field] formatted with [style].
    @param json_type_ref OCaml type name for [T_any_json].
    @param style Detected record formatting style.
    @param f New IR field to add.
    @return [Ok record_field] or [Error err]. *)
let synthesize_record_field ~json_type_ref ~style (f : Schema_ir.field) =
  let* te = ir_type_to_cst ~json_type_ref f.field_type in
  let indent_tr = Trivia.make_synthetic Trivia.Whitespace style.indent in
  let lead_triv = [ indent_tr ] in
  let rf_mutable, name_lead =
    if f.mutable_field then
      let sp = Trivia.make_synthetic Trivia.Whitespace " " in
      ( Some
          (Token.make_synthetic ~leading:lead_triv ~trailing:[ sp ]
             Token.Kw_mutable "mutable"),
        [] )
    else (None, lead_triv)
  in
  let col_pre =
    if String.is_empty style.colon_prefix then []
    else [ Trivia.make_synthetic Trivia.Whitespace style.colon_prefix ]
  in
  let col_suf =
    if String.is_empty style.colon_suffix then []
    else [ Trivia.make_synthetic Trivia.Whitespace style.colon_suffix ]
  in
  let rf_name =
    Token.make_synthetic ~leading:name_lead ~trailing:col_pre
      (Token.Lident f.ocaml_name) f.ocaml_name
  in
  let rf_colon = Token.make_synthetic ~trailing:col_suf Token.Colon ":" in
  let rf_attrs = sync_field_attrs ~ocaml_name:f.ocaml_name f [] in
  let doc_triv =
    match f.doc with
    | Some d when not (String.is_empty (String.trim d)) ->
        let one_line =
          String.replace_all ~sub:"\x0a" ~by:" " (String.trim d)
        in
        [
          Trivia.make_synthetic Trivia.Whitespace "  ";
          Trivia.make_synthetic Trivia.Doc_comment
            (Trivia.format_docstring one_line);
        ]
    | _ -> []
  in
  let nl_tr = Trivia.make_synthetic Trivia.Newline style.newline in
  let rf_semi =
    Some
      (Token.make_synthetic ~trailing:(doc_triv @ [ nl_tr ]) Token.Semicolon ";")
  in
  Ok { Cst.rf_mutable; rf_name; rf_colon; rf_type = te; rf_attrs; rf_semi }

(** Ensures a non-final [Cst.record_field] has `rf_semi = Some _`, inserting `;` BEFORE any inline trailing comment/newline.
    @param nl Fallback newline string if the field had no trailing newline.
    @param rf Record field that precedes another field.
    @return Updated [Cst.record_field] guaranteed to carry [rf_semi = Some _]. *)
let ensure_field_has_semicolon ~nl (rf : Cst.record_field) =
  match rf.rf_semi with
  | Some _ -> rf
  | None -> (
      match List.rev rf.rf_attrs with
      | last_attr :: rev_rest_attrs ->
          let detached = last_attr.attr_close.trailing_trivia in
          let clean_close = { last_attr.attr_close with trailing_trivia = [] } in
          let clean_attrs =
            List.rev ({ last_attr with attr_close = clean_close } :: rev_rest_attrs)
          in
          let semi_trail =
            if List.is_empty detached then
              [ Trivia.make_synthetic Trivia.Newline nl ]
            else detached
          in
          {
            rf with
            rf_attrs = clean_attrs;
            rf_semi =
              Some (Token.make_synthetic ~trailing:semi_trail Token.Semicolon ";");
          }
      | [] ->
          let detached = get_type_expr_trailing rf.rf_type in
          let clean_te = set_type_expr_trailing [] rf.rf_type in
          let semi_trail =
            if List.is_empty detached then
              [ Trivia.make_synthetic Trivia.Newline nl ]
            else detached
          in
          {
            rf with
            rf_type = clean_te;
            rf_semi =
              Some (Token.make_synthetic ~trailing:semi_trail Token.Semicolon ";");
          })

(** Adjusts a newly synthesized final record field when the surrounding record style omits trailing semicolons.
    @param style Detected record formatting style.
    @param is_newly_added Whether the final field was newly synthesized in this sync pass.
    @param rf Final record field.
    @return Adjusted final [Cst.record_field]. *)
let finalize_last_record_field ~style ~is_newly_added (rf : Cst.record_field) =
  if (not is_newly_added) || style.trailing_semi then rf
  else
    Option.fold ~none:rf
      ~some:(fun (semi : Token.t) ->
        let trail = semi.trailing_trivia in
        match List.rev rf.rf_attrs with
        | last_attr :: rev_rest ->
            let updated_close =
              { last_attr.attr_close with trailing_trivia = trail }
            in
            {
              rf with
              rf_attrs =
                List.rev
                  ({ last_attr with attr_close = updated_close } :: rev_rest);
              rf_semi = None;
            }
        | [] ->
            {
              rf with
              rf_type = set_type_expr_trailing trail rf.rf_type;
              rf_semi = None;
            })
      rf.rf_semi

(** Surgically synchronizes an existing [Cst.type_decl] against target [Schema_ir.udt].
    @param json_type_ref OCaml type name for [T_any_json].
    @param default_newline File-level newline sequence.
    @param td Original CST type declaration.
    @param udt Desired target IR UDT.
    @return [Ok updated_td] or [Error err]. *)
let sync_record_decl ~json_type_ref ~default_newline (td : Cst.type_decl)
    (udt : Schema_ir.udt) =
  let style = detect_record_style ~default_newline td in
  match (td.td_kind, udt.fields) with
  | Cst.Other_type _, [] when Cst.has_attr_named "json.empty_object" td.td_attrs
    ->
      Ok td
  | _, [] ->
      let sp = Trivia.make_synthetic Trivia.Whitespace " " in
      let nl = Trivia.make_synthetic Trivia.Newline style.newline in
      let clean_name, eq_tok =
        match td.td_eq with
        | Some eq -> (td.td_name, eq)
        | None ->
            ( { td.td_name with trailing_trivia = [] },
              Token.make_synthetic ~leading:[ sp ] ~trailing:[ sp ] Token.Equal
                "=" )
      in
      let unit_tok = Token.make_synthetic (Token.Lident "unit") "unit" in
      let empty_attr =
        {
          Cst.attr_open =
            Token.make_synthetic ~leading:[ sp ] Token.Lbracket_atat "[@@";
          attr_payload =
            [
              Token.make_synthetic (Token.Lident "json") "json";
              Token.make_synthetic Token.Dot ".";
              Token.make_synthetic (Token.Lident "empty_object") "empty_object";
            ];
          attr_close =
            Token.make_synthetic ~trailing:[ nl ] Token.Rbracket "]";
        }
      in
      Ok
        {
          td with
          td_name = clean_name;
          td_eq = Some eq_tok;
          td_kind = Cst.Other_type [ unit_tok ];
          td_attrs = [ empty_attr ];
        }
  | Cst.Other_type _, _ :: _ ->
      (* Upgrading a [unit [@@json.empty_object]] declaration into a populated record. *)
      let* synth_fields =
        map_list
          (synthesize_record_field ~json_type_ref ~style)
          udt.fields
      in
      let sp = Trivia.make_synthetic Trivia.Whitespace " " in
      let nl = Trivia.make_synthetic Trivia.Newline style.newline in
      let lbrace =
        Token.make_synthetic ~trailing:[ nl ] Token.Lbrace "{"
      in
      let rbrace =
        Token.make_synthetic ~trailing:[ nl ] Token.Rbrace "}"
      in
      let clean_name, eq_tok =
        match td.td_eq with
        | Some eq -> (td.td_name, eq)
        | None ->
            ( { td.td_name with trailing_trivia = [] },
              Token.make_synthetic ~leading:[ sp ] ~trailing:[ sp ] Token.Equal
                "=" )
      in
      let kept_attrs =
        List.filter
          (fun a -> not (Cst.has_attr_named "json.empty_object" [ a ]))
          td.td_attrs
      in
      Ok
        {
          td with
          td_name = clean_name;
          td_eq = Some eq_tok;
          td_kind = Cst.Record_type { lbrace; fields = synth_fields; rbrace };
          td_attrs = kept_attrs;
        }
  | Cst.Record_type { lbrace; fields = old_fields; rbrace }, target_fields ->
      let eff_json_key (rf : Cst.record_field) =
        Option.value ~default:rf.rf_name.text
          (Cst.extract_json_key_attr rf.rf_attrs)
      in
      let find_existing (f : Schema_ir.field) =
        match
          List.find_opt
            (fun rf -> String.equal (eff_json_key rf) f.json_name)
            old_fields
        with
        | Some rf -> Some rf
        | None ->
            List.find_opt
              (fun (rf : Cst.record_field) ->
                String.equal rf.rf_name.text f.ocaml_name)
              old_fields
      in
      let* tagged_fields =
        map_list
          (fun (f : Schema_ir.field) ->
            match find_existing f with
            | None ->
                let+ fresh =
                  synthesize_record_field ~json_type_ref ~style f
                in
                (true, fresh)
            | Some old_rf ->
                let old_ir_opt =
                  Result.to_option (Udt_to_json.cst_type_to_ir old_rf.rf_type)
                in
                let same_type =
                  Option.equal Schema_ir.equal_typ old_ir_opt
                    (Some f.field_type)
                in
                let same_key =
                  String.equal (eff_json_key old_rf) f.json_name
                in
                let has_null_attr =
                  Cst.has_attr_named "json.nullable" old_rf.rf_attrs
                in
                let want_null_attr =
                  match (f.required, f.field_type) with
                  | true, Schema_ir.T_option _ -> true
                  | _ -> false
                in
                let need_mut_upgrade =
                  Option.is_none old_rf.rf_mutable && f.mutable_field
                in
                if
                  same_type && same_key
                  && Bool.equal has_null_attr want_null_attr
                  && not need_mut_upgrade
                then Ok (false, old_rf)
                else
                  let+ new_te_raw =
                    ir_type_to_cst ~json_type_ref f.field_type
                  in
                  let preserved_type_trail =
                    get_type_expr_trailing old_rf.rf_type
                  in
                  let new_te =
                    set_type_expr_trailing preserved_type_trail new_te_raw
                  in
                  let updated_attrs =
                    sync_field_attrs ~ocaml_name:old_rf.rf_name.text f
                      old_rf.rf_attrs
                  in
                  let upd_mutable, upd_name =
                    if need_mut_upgrade then
                      let sp = Trivia.make_synthetic Trivia.Whitespace " " in
                      ( Some
                          (Token.make_synthetic
                             ~leading:old_rf.rf_name.leading_trivia
                             ~trailing:[ sp ] Token.Kw_mutable "mutable"),
                        { old_rf.rf_name with leading_trivia = [] } )
                    else (old_rf.rf_mutable, old_rf.rf_name)
                  in
                  ( false,
                    {
                      old_rf with
                      rf_mutable = upd_mutable;
                      rf_name = upd_name;
                      rf_type = new_te;
                      rf_attrs = updated_attrs;
                    } ))
          target_fields
      in
      let total = List.length tagged_fields in
      let normalized_fields =
        List.mapi
          (fun idx (is_added, rf) ->
            if idx < total - 1 then
              ensure_field_has_semicolon ~nl:style.newline rf
            else finalize_last_record_field ~style ~is_newly_added:is_added rf)
          tagged_fields
      in
      let lbrace_fixed =
        let has_nl =
          List.exists
            (fun (tr : Trivia.t) ->
              match tr.kind with Trivia.Newline -> true | _ -> false)
            lbrace.trailing_trivia
        in
        if has_nl then lbrace
        else
          {
            lbrace with
            trailing_trivia =
              lbrace.trailing_trivia
              @ [ Trivia.make_synthetic Trivia.Newline style.newline ];
          }
      in
      Ok
        {
          td with
          td_kind =
            Cst.Record_type
              { lbrace = lbrace_fixed; fields = normalized_fields; rbrace };
        }

(** Synthesizes a labeled constructor parameter `~(<name> : <typ>)` as a [Cst.class_param].
    @param json_type_ref OCaml type name for [T_any_json].
    @param f Field specification.
    @return [Ok class_param] or [Error err]. *)
let make_class_param ~json_type_ref (f : Schema_ir.field) =
  let+ te = ir_type_to_cst ~json_type_ref f.field_type in
  let sp = Trivia.make_synthetic Trivia.Whitespace " " in
  let tilde = Token.make_synthetic Token.Tilde "~" in
  let lparen = Token.make_synthetic Token.Lparen "(" in
  let id_tok =
    Token.make_synthetic ~trailing:[ sp ] (Token.Lident f.ocaml_name)
      f.ocaml_name
  in
  let colon = Token.make_synthetic ~trailing:[ sp ] Token.Colon ":" in
  let rparen = Token.make_synthetic ~trailing:[ sp ] Token.Rparen ")" in
  {
    Cst.cp_label = Some f.ocaml_name;
    cp_tokens =
      [ tilde; lparen; id_tok; colon ] @ Cst.type_expr_tokens te @ [ rparen ];
  }

(** Synthesizes a `Cf_method` setter (`method set_<name>`) for a mutable class property in `.ml` or `.mli` mode.
    @param leading_override Optional leading trivia to preserve from an existing setter's `method` keyword.
    @param trailing_override Optional trailing trivia to preserve on the final token of an existing setter.
    @param is_mli Whether to emit a signature-only `method set_<name> : <t> -> unit` declaration.
    @param style Detected class formatting style.
    @param ocaml_name Property identifier name.
    @param backing Backing `val` variable identifier name.
    @param te Property CST type expression.
    @return Constructed setter [Cst.class_field]. *)
let synthesize_class_setter ?leading_override ?trailing_override ~is_mli ~style
    ~ocaml_name ~backing te =
  let pad = Trivia.make_synthetic Trivia.Whitespace style.indent in
  let nl = Trivia.make_synthetic Trivia.Newline style.newline in
  let sp = Trivia.make_synthetic Trivia.Whitespace " " in
  let default_leading =
    let set_doc =
      Trivia.make_synthetic Trivia.Doc_comment
        (Trivia.format_docstring ~indent:style.indent
           (Printf.sprintf
              "Updates [%s].\x0a@param v New [%s] value.\x0a@return Unit."
              ocaml_name ocaml_name))
    in
    [ nl; set_doc; nl; pad ]
  in
  let lead_triv = Option.value ~default:default_leading leading_override in
  let end_triv = Option.value ~default:[ nl ] trailing_override in
  let set_name_str = "set_" ^ ocaml_name in
  let method_kw =
    Token.make_synthetic ~leading:lead_triv ~trailing:[ sp ] Token.Kw_method
      "method"
  in
  let method_name =
    Token.make_synthetic ~trailing:[ sp ] (Token.Lident set_name_str)
      set_name_str
  in
  if is_mli then
    let col = Token.make_synthetic ~trailing:[ sp ] Token.Colon ":" in
    let te_sp = set_type_expr_trailing [ sp ] te in
    let arr = Token.make_synthetic ~trailing:[ sp ] Token.Arrow "->" in
    let unit_tok =
      Token.make_synthetic ~trailing:end_triv (Token.Lident "unit") "unit"
    in
    let arrow_te = Cst.Te_raw (Cst.type_expr_tokens te_sp @ [ arr; unit_tok ]) in
    Cst.Cf_method
      {
        method_kw;
        private_kw = None;
        method_name;
        method_params = [];
        method_colon_type = Some (col, arrow_te);
        method_rhs = None;
        method_attrs = [];
      }
  else
    let lp = Token.make_synthetic Token.Lparen "(" in
    let v_id =
      Token.make_synthetic ~trailing:[ sp ] (Token.Lident "v") "v"
    in
    let p_col = Token.make_synthetic ~trailing:[ sp ] Token.Colon ":" in
    let rp = Token.make_synthetic ~trailing:[ sp ] Token.Rparen ")" in
    let method_params =
      [ lp; v_id; p_col ] @ Cst.type_expr_tokens te @ [ rp ]
    in
    let ret_col = Token.make_synthetic ~trailing:[ sp ] Token.Colon ":" in
    let ret_te =
      Cst.Te_unit
        (Token.make_synthetic ~trailing:[ sp ] (Token.Lident "unit") "unit")
    in
    let eq = Token.make_synthetic ~trailing:[ sp ] Token.Equal "=" in
    let b_tok =
      Token.make_synthetic ~trailing:[ sp ] (Token.Lident backing) backing
    in
    let larrow =
      Token.make_synthetic ~trailing:[ sp ] (Token.Infix_op "<-") "<-"
    in
    let v_rhs =
      Token.make_synthetic ~trailing:end_triv (Token.Lident "v") "v"
    in
    Cst.Cf_method
      {
        method_kw;
        private_kw = None;
        method_name;
        method_params;
        method_colon_type = Some (ret_col, ret_te);
        method_rhs = Some (eq, [ b_tok; larrow; v_rhs ]);
        method_attrs = [];
      }

(** Synthesizes backing `Cf_val`, getter `Cf_method`, and optional `set_<f>` setter for a newly added class field in `.ml` or `.mli` mode.
    @param is_mli Whether to emit signature-only class items without `= expr` bodies.
    @param json_type_ref OCaml type name for [T_any_json].
    @param style Detected class formatting style.
    @param f Field specification.
    @return [Ok class_fields] or [Error err]. *)
let synthesize_class_member_pair ~is_mli ~json_type_ref ~style
    (f : Schema_ir.field) =
  let+ te = ir_type_to_cst ~json_type_ref f.field_type in
  let pad = Trivia.make_synthetic Trivia.Whitespace style.indent in
  let nl = Trivia.make_synthetic Trivia.Newline style.newline in
  let sp = Trivia.make_synthetic Trivia.Whitespace " " in
  let backing = f.ocaml_name ^ "_" in
  let val_doc =
    Trivia.make_synthetic Trivia.Doc_comment
      (Trivia.format_docstring
         (Printf.sprintf "Backing storage for [%s]." f.ocaml_name))
  in
  let val_kw =
    Token.make_synthetic ~leading:[ pad; val_doc; nl; pad ] ~trailing:[ sp ]
      Token.Kw_val "val"
  in
  let mutable_kw =
    if f.mutable_field then
      Some (Token.make_synthetic ~trailing:[ sp ] Token.Kw_mutable "mutable")
    else None
  in
  let val_name =
    Token.make_synthetic ~trailing:[ sp ] (Token.Lident backing) backing
  in
  let col1 = Token.make_synthetic ~trailing:[ sp ] Token.Colon ":" in
  let v_te_trail, val_rhs =
    if is_mli then ([ nl ], None)
    else
      let eq1 = Token.make_synthetic ~trailing:[ sp ] Token.Equal "=" in
      let val_init =
        Token.make_synthetic ~trailing:[ nl ] (Token.Lident f.ocaml_name)
          f.ocaml_name
      in
      ([ sp ], Some (eq1, [ val_init ]))
  in
  let v_te = set_type_expr_trailing v_te_trail te in
  let cf_val =
    Cst.Cf_val
      {
        val_kw;
        mutable_kw;
        val_name;
        val_colon_type = Some (col1, v_te);
        val_rhs;
        val_attrs = [];
      }
  in
  let fsum =
    match f.doc with
    | Some d when not (String.is_empty (String.trim d)) -> String.trim d
    | _ -> Printf.sprintf "JSON property [%s]." f.json_name
  in
  let m_doc =
    Trivia.make_synthetic Trivia.Doc_comment
      (Trivia.format_docstring ~indent:style.indent
         (Printf.sprintf "%s\x0a@return Current [%s] value." fsum f.ocaml_name))
  in
  let method_kw =
    Token.make_synthetic
      ~leading:[ nl; m_doc; nl; pad ]
      ~trailing:[ sp ] Token.Kw_method "method"
  in
  let method_name =
    Token.make_synthetic ~trailing:[ sp ] (Token.Lident f.ocaml_name)
      f.ocaml_name
  in
  let col2 = Token.make_synthetic ~trailing:[ sp ] Token.Colon ":" in
  let mattrs = sync_field_attrs ~ocaml_name:f.ocaml_name f [] in
  let mattrs_with_nl =
    match List.rev mattrs with
    | last_a :: rev_r ->
        List.rev
          ({
             last_a with
             attr_close = { last_a.attr_close with trailing_trivia = [ nl ] };
           }
          :: rev_r)
    | [] -> []
  in
  let m_te_trail, method_rhs =
    if is_mli then ((if List.is_empty mattrs then [ nl ] else []), None)
    else
      let eq2 = Token.make_synthetic ~trailing:[ sp ] Token.Equal "=" in
      let body_trail = if List.is_empty mattrs then [ nl ] else [] in
      let m_body_tok =
        Token.make_synthetic ~trailing:body_trail (Token.Lident backing) backing
      in
      ([ sp ], Some (eq2, [ m_body_tok ]))
  in
  let m_te = set_type_expr_trailing m_te_trail te in
  let cf_get =
    Cst.Cf_method
      {
        method_kw;
        private_kw = None;
        method_name;
        method_params = [];
        method_colon_type = Some (col2, m_te);
        method_rhs;
        method_attrs = mattrs_with_nl;
      }
  in
  let setter_list =
    if f.mutable_field then
      [
        synthesize_class_setter ~is_mli ~style ~ocaml_name:f.ocaml_name ~backing
          te;
      ]
    else []
  in
  [ cf_val; cf_get ] @ setter_list

(** Surgically synchronizes an existing [Cst.class_decl] against target [Schema_ir.udt].
    @param json_type_ref OCaml type name for [T_any_json].
    @param default_newline File-level newline sequence.
    @param cd Original CST class declaration.
    @param udt Desired target IR UDT.
    @return [Ok updated_cd] or [Error err]. *)
let sync_class_decl ~json_type_ref ~default_newline (cd : Cst.class_decl)
    (udt : Schema_ir.udt) =
  let style = detect_class_style ~default_newline cd in
  let is_class_sig =
    match cd.cd_sep.kind with Token.Colon -> true | _ -> false
  in
  (* Identify existing backed properties: methods that have a matching backing `val <m>_` or `val <m>`. *)
  let val_prop_map =
    List.filter_map
      (fun cf ->
        match cf with
        | Cst.Cf_val
            {
              val_kw;
              mutable_kw;
              val_name;
              val_colon_type;
              val_rhs;
              val_attrs;
            } ->
            let raw = val_name.text in
            let prop =
              if String.ends_with ~suffix:"_" raw && String.length raw > 1 then
                String.sub raw 0 (String.length raw - 1)
              else raw
            in
            Some
              ( prop,
                raw,
                (val_kw, mutable_kw, val_name, val_colon_type, val_rhs, val_attrs),
                cf )
        | _ -> None)
      cd.cd_fields
  in
  let is_backed_prop mname =
    List.exists (fun (p, _, _, _) -> String.equal p mname) val_prop_map
  in
  let existing_getters =
    List.filter_map
      (fun cf ->
        match cf with
        | Cst.Cf_method
            {
              method_kw;
              private_kw = None;
              method_name;
              method_params = [];
              method_colon_type = Some (col, te);
              method_rhs;
              method_attrs;
            }
          when is_backed_prop method_name.text ->
            let jkey =
              Option.value ~default:method_name.text
                (Cst.extract_json_key_attr method_attrs)
            in
            Some
              ( method_name.text,
                jkey,
                col,
                te,
                method_kw,
                method_name,
                method_rhs,
                method_attrs,
                cf )
        | _ -> None)
      cd.cd_fields
  in
  let find_old_prop (f : Schema_ir.field) =
    match
      List.find_opt
        (fun (_, jkey, _, _, _, _, _, _, _) -> String.equal jkey f.json_name)
        existing_getters
    with
    | Some x -> Some x
    | None ->
        List.find_opt
          (fun (oname, _, _, _, _, _, _, _, _) ->
            String.equal oname f.ocaml_name)
          existing_getters
  in
  (* 1. Synchronize constructor parameters (or `.mli` constructor arrows), keeping custom unlabeled params and trailing `()` intact. *)
  let old_prop_names =
    List.map (fun (oname, _, _, _, _, _, _, _, _) -> oname) existing_getters
  in
  let custom_tail_params =
    List.filter
      (fun (cp : Cst.class_param) ->
        match cp.cp_label with
        | Some lbl -> not (List.exists (String.equal lbl) old_prop_names)
        | None -> true)
      cd.cd_params
  in
  let* final_params, final_sep, final_pre_object, final_obj_kw =
    if is_class_sig then
      let sig_unchanged =
        Int.equal (List.length existing_getters) (List.length udt.fields)
        && List.for_all2
             (fun (oname, _, _, old_te, _, _, _, _, _) (f : Schema_ir.field) ->
               let old_ir =
                 Result.to_option (Udt_to_json.cst_type_to_ir old_te)
               in
               String.equal oname f.ocaml_name
               && Option.equal Schema_ir.equal_typ old_ir (Some f.field_type))
             existing_getters udt.fields
      in
      if sig_unchanged then
        Ok (cd.cd_params, cd.cd_sep, cd.cd_pre_object, cd.cd_object_kw)
      else
        let arrow_strs =
          List.map
            (fun (f : Schema_ir.field) ->
              Printf.sprintf "%s:%s ->" f.ocaml_name
                (Schema_ir.typ_to_ocaml_string ~json_type_ref f.field_type))
            udt.fields
          @ [ "unit ->" ]
        in
        let+ arrow_toks = Lexer.tokenize (String.concat " " arrow_strs) in
        let core_arrows =
          List.filter
            (fun (t : Token.t) ->
              match t.kind with Token.Eof -> false | _ -> true)
            arrow_toks
        in
        let sp = Trivia.make_synthetic Trivia.Whitespace " " in
        ( cd.cd_params,
          { cd.cd_sep with trailing_trivia = [ sp ] },
          set_last_tok_trailing [ sp ] core_arrows,
          { cd.cd_object_kw with leading_trivia = [] } )
    else
      let+ synced_prop_params =
        map_list
          (fun (f : Schema_ir.field) ->
            match find_old_prop f with
            | Some (old_oname, _, _, old_te, _, _, _, _, _) -> (
                let old_ir =
                  Result.to_option (Udt_to_json.cst_type_to_ir old_te)
                in
                let existing_cp_opt =
                  List.find_opt
                    (fun (cp : Cst.class_param) ->
                      Option.equal String.equal cp.cp_label (Some old_oname))
                    cd.cd_params
                in
                match
                  ( existing_cp_opt,
                    Option.equal Schema_ir.equal_typ old_ir (Some f.field_type)
                  )
                with
                | Some cp, true -> Ok cp
                | _ ->
                    make_class_param ~json_type_ref
                      { f with ocaml_name = old_oname })
            | None -> make_class_param ~json_type_ref f)
          udt.fields
      in
      ( synced_prop_params @ custom_tail_params,
        cd.cd_sep,
        cd.cd_pre_object,
        cd.cd_object_kw )
  in
  (* 2. Synchronize class body fields while keeping all custom methods / inherit / initializer 100% untouched. *)
  let custom_class_items =
    List.filter
      (fun cf ->
        match cf with
        | Cst.Cf_val { val_name; _ } ->
            let raw = val_name.text in
            let prop =
              if String.ends_with ~suffix:"_" raw && String.length raw > 1 then
                String.sub raw 0 (String.length raw - 1)
              else raw
            in
            not (List.exists (String.equal prop) old_prop_names)
        | Cst.Cf_method { method_name; _ } ->
            let m = method_name.text in
            let is_prop_getter = List.exists (String.equal m) old_prop_names in
            let is_prop_setter =
              String.starts_with ~prefix:"set_" m
              && List.exists
                   (String.equal (String.drop_first 4 m))
                   old_prop_names
            in
            not (is_prop_getter || is_prop_setter)
        | Cst.Cf_other _ -> true)
      cd.cd_fields
  in
  let* synced_prop_members =
    map_list
      (fun (f : Schema_ir.field) ->
        match find_old_prop f with
        | None ->
            synthesize_class_member_pair ~is_mli:is_class_sig ~json_type_ref
              ~style f
        | Some
            ( old_oname,
              old_jkey,
              m_col,
              old_te,
              m_kw,
              m_name,
              m_rhs,
              m_attrs,
              old_m_cf ) ->
            let old_val_entries =
              List.filter
                (fun (p, _, _, _) -> String.equal p old_oname)
                val_prop_map
            in
            let old_val_cf_list =
              List.map (fun (_, _, _, vcf) -> vcf) old_val_entries
            in
            let was_mutable =
              List.exists
                (fun (_, _, (_, mkw, _, _, _, _), _) -> Option.is_some mkw)
                old_val_entries
            in
            let old_setter_info =
              List.find_map
                (fun cf ->
                  match cf with
                  | Cst.Cf_method ({ method_kw = skw; method_name = sname; _ } as sr)
                    when String.equal sname.text ("set_" ^ old_oname) ->
                      let s_trail =
                        List.fold_left
                          (fun _ (t : Token.t) -> t.trailing_trivia)
                          []
                          (Cst.class_field_tokens (Cst.Cf_method sr))
                      in
                      Some (skw.leading_trivia, s_trail, cf)
                  | _ -> None)
                cd.cd_fields
            in
            let old_ir = Result.to_option (Udt_to_json.cst_type_to_ir old_te) in
            let same_type =
              Option.equal Schema_ir.equal_typ old_ir (Some f.field_type)
            in
            let same_key = String.equal old_jkey f.json_name in
            let has_null_attr = Cst.has_attr_named "json.nullable" m_attrs in
            let want_null_attr =
              match (f.required, f.field_type) with
              | true, Schema_ir.T_option _ -> true
              | _ -> false
            in
            let need_mut_upgrade = (not was_mutable) && f.mutable_field in
            if
              same_type && same_key
              && Bool.equal has_null_attr want_null_attr
              && not need_mut_upgrade
            then
              let kept_setter =
                match old_setter_info with
                | Some (_, _, scf) -> [ scf ]
                | None -> []
              in
              Ok (old_val_cf_list @ [ old_m_cf ] @ kept_setter)
            else
              let+ new_te_raw = ir_type_to_cst ~json_type_ref f.field_type in
              let sp = Trivia.make_synthetic Trivia.Whitespace " " in
              let upd_val =
                List.map
                  (fun (_, _, (vkw, mkw, vname, vct, vrhs, vattrs), _) ->
                    let new_mkw =
                      if Option.is_some mkw then mkw
                      else if f.mutable_field then
                        Some
                          (Token.make_synthetic ~trailing:[ sp ]
                             Token.Kw_mutable "mutable")
                      else None
                    in
                    let new_vct =
                      match vct with
                      | Some (col, old_vte) ->
                          let vte =
                            set_type_expr_trailing
                              (get_type_expr_trailing old_vte)
                              new_te_raw
                          in
                          Some (col, vte)
                      | None -> None
                    in
                    Cst.Cf_val
                      {
                        val_kw = vkw;
                        mutable_kw = new_mkw;
                        val_name = vname;
                        val_colon_type = new_vct;
                        val_rhs = vrhs;
                        val_attrs = vattrs;
                      })
                  old_val_entries
              in
              let backing_ident =
                List.fold_left
                  (fun _ (_, raw_b, _, _) -> raw_b)
                  (old_oname ^ "_") old_val_entries
              in
              let mte =
                set_type_expr_trailing
                  (get_type_expr_trailing old_te)
                  new_te_raw
              in
              let mattrs =
                sync_field_attrs ~ocaml_name:old_oname f m_attrs
              in
              let upd_getter =
                Cst.Cf_method
                  {
                    method_kw = m_kw;
                    private_kw = None;
                    method_name = m_name;
                    method_params = [];
                    method_colon_type = Some (m_col, mte);
                    method_rhs = m_rhs;
                    method_attrs = mattrs;
                  }
              in
              let upd_setter =
                match old_setter_info with
                | Some (s_lead, s_trail, _) ->
                    [
                      synthesize_class_setter ~leading_override:s_lead
                        ~trailing_override:s_trail ~is_mli:is_class_sig ~style
                        ~ocaml_name:old_oname ~backing:backing_ident new_te_raw;
                    ]
                | None ->
                    if f.mutable_field then
                      [
                        synthesize_class_setter ~is_mli:is_class_sig ~style
                          ~ocaml_name:old_oname ~backing:backing_ident
                          new_te_raw;
                      ]
                    else []
              in
              upd_val @ [ upd_getter ] @ upd_setter)
      udt.fields
  in
  let all_fields = List.concat synced_prop_members @ custom_class_items in
  Ok
    {
      cd with
      cd_params = final_params;
      cd_sep = final_sep;
      cd_pre_object = final_pre_object;
      cd_object_kw = final_obj_kw;
      cd_fields = all_fields;
    }

(** Replaces the body of an existing [Cst.codec_binding] while preserving 100% of leading trivia above `let`/`val` and trailing trivia below the binding.
    @param default_newline File-level newline sequence ([LF] or [CRLF]).
    @param codec_opts Active codec generation options.
    @param is_cyclic Whether the UDT bundle contains cycles.
    @param udt Updated UDT definition.
    @param old_cb Existing CST codec binding node.
    @return [Ok updated_cb] or [Error err]. *)
let sync_single_codec_binding ~default_newline ~codec_opts ~is_cyclic
    (udt : Schema_ir.udt) (old_cb : Cst.codec_binding) =
  let raw_snippet =
    if old_cb.cb_is_sig then
      Codec_gen.emit_single_sig ~options:codec_opts ~include_doc:false udt
        old_cb.cb_role
    else
      let is_rec =
        Option.is_some old_cb.cb_rec_kw
        || (is_cyclic
           && (match old_cb.cb_role with
              | Cst.To_json | Cst.Of_json -> true
              | _ -> false))
      in
      Codec_gen.emit_single_binding ~options:codec_opts ~include_doc:false
        ~is_rec ~lead_kw:old_cb.cb_lead_kw.text udt old_cb.cb_role
  in
  let snippet =
    if String.equal default_newline "\x0d\x0a" then
      String.replace_all ~sub:"\x0a" ~by:"\x0d\x0a" raw_snippet
    else raw_snippet
  in
  let+ toks = Lexer.tokenize snippet in
  let core_toks =
    List.filter
      (fun (t : Token.t) ->
        match t.kind with Token.Eof -> false | _ -> true)
      toks
  in
  let has_rec =
    List.exists
      (fun (t : Token.t) ->
        match t.kind with Token.Kw_rec -> true | _ -> false)
      (List.filteri (fun idx _ -> idx <= 1) core_toks)
  in
  let body_start_idx = if has_rec then 3 else 2 in
  let fresh_body =
    List.filteri (fun idx _ -> idx >= body_start_idx) core_toks
  in
  let old_bottom_trailing =
    List.fold_left
      (fun _ (t : Token.t) -> t.trailing_trivia)
      [] old_cb.cb_body_tokens
  in
  let updated_body = set_last_tok_trailing old_bottom_trailing fresh_body in
  let sp = Trivia.make_synthetic Trivia.Whitespace " " in
  let cb_rec_kw =
    if has_rec then
      Some (Token.make_synthetic ~trailing:[ sp ] Token.Kw_rec "rec")
    else None
  in
  let lead_kw_tok =
    { old_cb.cb_lead_kw with trailing_trivia = [ sp ] }
  in
  let name_tok =
    { old_cb.cb_name_tok with leading_trivia = []; trailing_trivia = [ sp ] }
  in
  {
    old_cb with
    cb_lead_kw = lead_kw_tok;
    cb_rec_kw;
    cb_name_tok = name_tok;
    cb_body_tokens = updated_body;
  }

(** Surgically synchronizes a parsed [Cst.source_file] against a resolved [Schema_ir.schema_bundle].
    @param options Optional synchronizer configuration.
    @param bundle Desired target UDT schema bundle.
    @param cst Original lossless OCaml CST.
    @return Updated lossless [Cst.source_file] preserving all comments, docstrings, whitespace, and unrelated code. *)
let sync_cst ?(options = default_options) (bundle : Schema_ir.schema_bundle)
    (cst : Cst.source_file) =
  let default_newline = detect_file_newline cst in
  let effective_is_mli =
    Option.value ~default:(detect_is_mli cst) options.is_mli
  in
  let find_bundle_udt name =
    List.find_opt
      (fun (u : Schema_ir.udt) -> String.equal u.ocaml_type_name name)
      bundle.definitions
  in
  let is_cyclic = Schema_ir.has_cycle bundle.definitions in
  let codec_opts =
    {
      Codec_gen.default_options with
      standalone = false;
      emit_docstrings = true;
    }
  in
  let seen_udts = ref [] in
  let seen_codecs = ref [] in
  let has_runtime = ref false in
  let mark_seen r name =
    if not (List.exists (String.equal name) !r) then r := name :: !r
  in
  let rec sync_items items =
    map_list
      (fun item ->
        match item with
        | Cst.Type_decl_group tds ->
            let+ upd_tds =
              map_list
                (fun (td : Cst.type_decl) ->
                  match find_bundle_udt td.td_name.text with
                  | None -> Ok td
                  | Some u ->
                      mark_seen seen_udts u.ocaml_type_name;
                      sync_record_decl ~json_type_ref:options.json_type_ref
                        ~default_newline td u)
                tds
            in
            Cst.Type_decl_group upd_tds
        | Cst.Class_decl_group cds ->
            let+ upd_cds =
              map_list
                (fun (cd : Cst.class_decl) ->
                  match find_bundle_udt cd.cd_name.text with
                  | None -> Ok cd
                  | Some u ->
                      mark_seen seen_udts u.ocaml_type_name;
                      sync_class_decl ~json_type_ref:options.json_type_ref
                        ~default_newline cd u)
                cds
            in
            Cst.Class_decl_group upd_cds
        | Cst.Codec_decl_group cbs ->
            if not options.sync_codecs then Ok item
            else
              let+ upd_cbs =
                map_list
                  (fun (cb : Cst.codec_binding) ->
                    match find_bundle_udt cb.cb_udt_name with
                    | None -> Ok cb
                    | Some u ->
                        mark_seen seen_codecs u.ocaml_type_name;
                        sync_single_codec_binding ~default_newline ~codec_opts
                          ~is_cyclic u cb)
                  cbs
              in
              Cst.Codec_decl_group upd_cbs
        | Cst.Module_decl md ->
            if String.equal md.mod_name.text "Json_runtime" then
              has_runtime := true;
            let+ inner = sync_items md.mod_items in
            Cst.Module_decl { md with mod_items = inner }
        | Cst.Raw_structure_item _ -> Ok item)
      items
  in
  let* updated_items = sync_items cst.items in
  (* Determine any UDTs from [bundle] that were not yet present in [cst] (e.g., newly introduced nested UDTs or empty file). *)
  let missing_udts =
    List.filter
      (fun (u : Schema_ir.udt) ->
        not (List.exists (String.equal u.ocaml_type_name) !seen_udts))
      bundle.definitions
  in
  let* prepended_helper_items, appended_root_items =
    if List.is_empty missing_udts then Ok ([], [])
    else
      let helpers, roots =
        List.partition
          (fun (u : Schema_ir.udt) ->
            (not (String.equal u.ocaml_type_name bundle.root))
            && List.exists (String.equal bundle.root) !seen_udts)
          missing_udts
      in
      let emit_udt_fn =
        if effective_is_mli then Json_to_udt.emit_mli else Json_to_udt.emit_ml
      in
      let parse_udt_list us =
        match us with
        | [] -> Ok []
        | (u0 : Schema_ir.udt) :: _ ->
            let flavor = Option.value ~default:u0.flavor options.flavor in
            let code =
              emit_udt_fn
                ~options:
                  {
                    Json_to_udt.default_options with
                    flavor;
                    json_type_ref = options.json_type_ref;
                  }
                { Schema_ir.root = bundle.root; definitions = us }
            in
            let code_nl =
              if String.equal default_newline "\x0d\x0a" then
                String.replace_all ~sub:"\x0a" ~by:"\x0d\x0a"
                  (default_newline ^ code)
              else if not (List.is_empty updated_items) then "\x0a" ^ code
              else code
            in
            let+ p = Cst_parser.parse code_nl in
            p.items
      in
      let* h_items = parse_udt_list helpers in
      let+ r_items = parse_udt_list roots in
      (h_items, r_items)
  in
  (* Place helper UDTs immediately before the root UDT item so dependencies precede dependents! *)
  let items_with_udts =
    if List.is_empty prepended_helper_items then
      updated_items @ appended_root_items
    else
      let inserted = ref false in
      let spliced =
        List.concat_map
          (fun it ->
            let is_root_decl =
              match it with
              | Cst.Type_decl_group tds ->
                  List.exists
                    (fun (td : Cst.type_decl) ->
                      String.equal td.td_name.text bundle.root)
                    tds
              | Cst.Class_decl_group cds ->
                  List.exists
                    (fun (cd : Cst.class_decl) ->
                      String.equal cd.cd_name.text bundle.root)
                    cds
              | _ -> false
            in
            if is_root_decl && not !inserted then (
              inserted := true;
              prepended_helper_items @ [ it ])
            else [ it ])
          updated_items
      in
      spliced @ appended_root_items
  in
  (* Append missing codecs when [options.sync_codecs = true]. *)
  let* items_with_codecs =
    if not options.sync_codecs then Ok items_with_udts
    else
      let missing_codec_udts =
        List.filter
          (fun (u : Schema_ir.udt) ->
            not (List.exists (String.equal u.ocaml_type_name) !seen_codecs))
          bundle.definitions
      in
      if List.is_empty missing_codec_udts then Ok items_with_udts
      else
        let sub_bundle =
          { Schema_ir.root = bundle.root; definitions = missing_codec_udts }
        in
        let emit_codecs_fn =
          if effective_is_mli then Codec_gen.emit_codecs_mli
          else Codec_gen.emit_codecs_ml
        in
        let raw_codecs = "\x0a" ^ emit_codecs_fn ~options:codec_opts sub_bundle in
        let codecs_nl =
          if String.equal default_newline "\x0d\x0a" then
            String.replace_all ~sub:"\x0a" ~by:"\x0d\x0a" raw_codecs
          else raw_codecs
        in
        let+ p = Cst_parser.parse codecs_nl in
        items_with_udts @ p.items
  in
  (* Prepend [Json_runtime] when [options.standalone && options.sync_codecs && not !has_runtime]. *)
  let+ final_items =
    if options.standalone && options.sync_codecs && not !has_runtime then
      let rt_src =
        (if effective_is_mli then Codec_runtime.emit_mli ()
         else Codec_runtime.emit_ml ())
        ^ "\x0a"
      in
      let rt_nl =
        if String.equal default_newline "\x0d\x0a" then
          String.replace_all ~sub:"\x0a" ~by:"\x0d\x0a" rt_src
        else rt_src
      in
      let+ rt_cst = Cst_parser.parse rt_nl in
      rt_cst.items @ items_with_codecs
    else Ok items_with_codecs
  in
  { cst with items = final_items }

(** Detects the root UDT flavor and name already present in [cst] when not explicitly overridden.
    @param cst Existing OCaml source CST.
    @return Pair [(existing_root_opt, existing_flavor_opt)]. *)
let inspect_existing_target (cst : Cst.source_file) =
  let found = ref None in
  let record_if_unset v =
    if Option.is_none !found then found := Some v
  in
  let rec scan items =
    List.iter
      (fun it ->
        match it with
        | Cst.Type_decl_group tds ->
            List.iter
              (fun (td : Cst.type_decl) ->
                match td.td_kind with
                | Cst.Record_type _ ->
                    record_if_unset (td.td_name.text, Schema_ir.Record)
                | Cst.Other_type _
                  when Cst.has_attr_named "json.empty_object" td.td_attrs ->
                    record_if_unset (td.td_name.text, Schema_ir.Record)
                | Cst.Other_type _ -> ())
              tds
        | Cst.Class_decl_group (cd :: _) ->
            record_if_unset (cd.cd_name.text, Schema_ir.Class)
        | Cst.Module_decl { mod_name; mod_items; _ }
          when not (String.equal mod_name.text "Json_runtime") ->
            scan mod_items
        | _ -> ())
      items
  in
  scan cst.items;
  match !found with
  | Some (n, fl) -> (Some n, Some fl)
  | None -> (None, None)

(** Synchronizes an OCaml 5.5 [.ml] (or [.mli]) source string in place against a JSON Schema or Sample JSON string.
    @param options Optional synchronizer configuration.
    @param json_source Raw JSON Schema or Sample JSON document string.
    @param ocaml_source Existing OCaml source string (may be empty when bootstrapping a new file).
    @return [Ok updated_ocaml_source] (idempotent on repeated runs) or [Error err]. *)
let sync ?(options = default_options) ~json_source ocaml_source =
  let* cst = Cst_parser.parse ocaml_source in
  let* json = Json.parse json_source in
  let existing_name_opt, existing_flavor_opt = inspect_existing_target cst in
  let root_name =
    match (options.target_name, existing_name_opt) with
    | Some explicit, _ -> explicit
    | None, Some existing -> existing
    | None, None -> "root"
  in
  let flavor =
    match (options.flavor, existing_flavor_opt) with
    | Some explicit_fl, _ -> explicit_fl
    | None, Some existing_fl -> existing_fl
    | None, None -> Schema_ir.Record
  in
  let* raw_bundle =
    Json_infer.parse_json_input ~mode:options.mode ~root_name ~flavor json
  in
  (* If [target_name] or existing UDT name was specified, align root's [ocaml_type_name] even when JSON Schema had a different ["title"]. *)
  let aligned_root = Naming.sanitize_ocaml_ident root_name in
  let bundle =
    if String.equal raw_bundle.root aligned_root then raw_bundle
    else
      let rename_ref r =
        if String.equal r raw_bundle.root then aligned_root else r
      in
      let rec map_typ t =
        match t with
        | Schema_ir.T_ref r -> Schema_ir.T_ref (rename_ref r)
        | Schema_ir.T_option inner -> Schema_ir.T_option (map_typ inner)
        | Schema_ir.T_list elem -> Schema_ir.T_list (map_typ elem)
        | other -> other
      in
      let defs =
        List.map
          (fun (u : Schema_ir.udt) ->
            let oname =
              if String.equal u.ocaml_type_name raw_bundle.root then
                aligned_root
              else u.ocaml_type_name
            in
            let fields =
              List.map
                (fun (f : Schema_ir.field) ->
                  { f with field_type = map_typ f.field_type })
                u.fields
            in
            { u with ocaml_type_name = oname; fields })
          raw_bundle.definitions
      in
      { Schema_ir.root = aligned_root; definitions = defs }
  in
  let+ synced_cst = sync_cst ~options bundle cst in
  Cst_printer.print synced_cst
