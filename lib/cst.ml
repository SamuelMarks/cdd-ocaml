(** Lossless full-fidelity Concrete Syntax Tree (CST) for OCaml 5.5 UDTs, codecs, modules, and raw items. *)

(** OCaml attribute node ([[@...]] or [[@@...]]) retaining exact delimiter and payload tokens. *)
type attribute = {
  attr_open : Token.t;  (** Opening item or declaration attribute token. *)
  attr_payload : Token.t list;  (** Balanced tokens inside the attribute payload. *)
  attr_close : Token.t;  (** Closing right-bracket token. *)
}

(** Structured lossless representation of OCaml type expressions in records and classes. *)
type type_expr =
  | Te_bool of Token.t  (** Primitive [bool] token. *)
  | Te_int of Token.t  (** Primitive [int] token. *)
  | Te_float of Token.t  (** Primitive [float] token. *)
  | Te_string of Token.t  (** Primitive [string] token. *)
  | Te_unit of Token.t  (** Primitive [unit] token. *)
  | Te_json of Token.t list  (** Dynamic JSON AST type ([json], [Json.t], [Json_runtime.json], [Cdd_ocaml.Json.t]). *)
  | Te_ref of Token.t list * string  (** Sibling UDT reference tokens paired with unqualified target name. *)
  | Te_option of {
      inner : type_expr;  (** Element type preceding [option]. *)
      option_kw : Token.t;  (** Trailing [option] identifier token. *)
    }  (** Postfix ['a option] type constructor. *)
  | Te_list of {
      inner : type_expr;  (** Element type preceding [list]. *)
      list_kw : Token.t;  (** Trailing [list] identifier token. *)
    }  (** Postfix ['a list] type constructor. *)
  | Te_paren of {
      lparen : Token.t;  (** Opening [(] token. *)
      inner : type_expr;  (** Parenthesized inner type expression. *)
      rparen : Token.t;  (** Closing [)] token. *)
    }  (** Parenthesized type expression [(t)]. *)
  | Te_raw of Token.t list  (** Arbitrary non-UDT OCaml type expression preserved verbatim. *)

(** Single field inside an OCaml record type declaration [{ ... }]. *)
type record_field = {
  rf_mutable : Token.t option;  (** Optional [mutable] modifier token. *)
  rf_name : Token.t;  (** Lowercase field identifier token. *)
  rf_colon : Token.t;  (** Colon [:] separator token. *)
  rf_type : type_expr;  (** Structured field type expression. *)
  rf_attrs : attribute list;  (** Field-attached [[@...]] attributes (e.g., [[@json.key "..."]]). *)
  rf_semi : Token.t option;  (** Optional trailing semicolon [;] token (owning same-line inline comments). *)
}

(** Right-hand-side body of an OCaml [type] declaration. *)
type type_kind =
  | Record_type of {
      lbrace : Token.t;  (** Opening [{] token. *)
      fields : record_field list;  (** Ordered record fields. *)
      rbrace : Token.t;  (** Closing [}] token (owning leading comments before [}]). *)
    }  (** Record type definition. *)
  | Other_type of Token.t list  (** Variant, alias, abstract, or OCaml 5.5 [external "..."] type body. *)

(** Single [type] or [and] declaration within a type group. *)
type type_decl = {
  td_lead_kw : Token.t;  (** Leading [type] or [and] keyword token. *)
  td_nonrec : Token.t option;  (** Optional [nonrec] keyword token. *)
  td_params : Token.t list;  (** Optional type parameter tokens before [td_name]. *)
  td_name : Token.t;  (** Type constructor lowercase identifier token. *)
  td_eq : Token.t option;  (** Optional [=] token ([None] for abstract [.mli] types). *)
  td_kind : type_kind;  (** Record or raw/variant/external type body. *)
  td_attrs : attribute list;  (** Declaration-level [[@@...]] attributes. *)
}

(** Single constructor parameter on a [class] definition. *)
type class_param = {
  cp_label : string option;  (** Parameter label name ([Some "id"] for [~id:...] or [~(id : int)], [None] for [()]). *)
  cp_tokens : Token.t list;  (** Exact tokens comprising this parameter. *)
}

(** Member declaration inside a [class ... = object ... end] body. *)
type class_field =
  | Cf_val of {
      val_kw : Token.t;  (** [val] keyword token. *)
      mutable_kw : Token.t option;  (** Optional [mutable] keyword token. *)
      val_name : Token.t;  (** Instance variable identifier token. *)
      val_colon_type : (Token.t * type_expr) option;  (** Optional [: typ] annotation. *)
      val_rhs : (Token.t * Token.t list) option;  (** Optional [= expr] initializer ([None] in [.mli] class types). *)
      val_attrs : attribute list;  (** Attached attributes. *)
    }  (** Instance variable [val [mutable] x [: t] [= e]]. *)
  | Cf_method of {
      method_kw : Token.t;  (** [method] keyword token. *)
      private_kw : Token.t option;  (** Optional [private] modifier token. *)
      method_name : Token.t;  (** Method lowercase identifier token. *)
      method_params : Token.t list;  (** Method argument tokens before [:]/[=] (empty for property getters). *)
      method_colon_type : (Token.t * type_expr) option;  (** Optional [: typ] return type annotation. *)
      method_rhs : (Token.t * Token.t list) option;  (** Optional [= body] implementation ([None] in [.mli] signatures). *)
      method_attrs : attribute list;  (** Attached attributes (including [[@json.key "..."]]). *)
    }  (** Class method [method [private] m ...]. *)
  | Cf_other of Token.t list  (** [inherit], [initializer], [constraint], or custom items preserved verbatim. *)

(** Single [class] or [and] declaration with an [object ... end] body. *)
type class_decl = {
  cd_lead_kw : Token.t;  (** Leading [class] or [and] keyword token. *)
  cd_virtual : Token.t option;  (** Optional [virtual] modifier token. *)
  cd_name : Token.t;  (** Class lowercase identifier token. *)
  cd_params : class_param list;  (** Constructor parameters before [=] or [:]. *)
  cd_sep : Token.t;  (** [=] in [.ml] implementations or [:] in [.mli] specifications. *)
  cd_pre_object : Token.t list;  (** Any arrow/fun prefix tokens between [cd_sep] and [object]. *)
  cd_object_kw : Token.t;  (** [object] keyword token. *)
  cd_self_pat : Token.t list;  (** Optional self-pattern [(self)] tokens after [object]. *)
  cd_fields : class_field list;  (** Ordered fields/methods inside [object ... end]. *)
  cd_end_kw : Token.t;  (** Closing [end] keyword token. *)
  cd_attrs : attribute list;  (** Class-level [[@@...]] attributes. *)
}

(** Role of a recognized JSON <-> UDT codec subroutine. *)
type codec_role =
  | To_json  (** [<udt>_to_json] serializer to [json] AST. *)
  | Of_json  (** [<udt>_of_json] deserializer from [json] AST. *)
  | To_json_string  (** [<udt>_to_json_string] serializer to [string]. *)
  | Of_json_string  (** [<udt>_of_json_string] parser+deserializer from [string]. *)

(** Recognized codec function ([let]/[and] in [.ml] or [val] in [.mli]) preserving outer trivia. *)
type codec_binding = {
  cb_udt_name : string;  (** Target UDT prefix (e.g., ["user"] for [user_of_json]). *)
  cb_role : codec_role;  (** Specific codec role. *)
  cb_is_sig : bool;  (** [true] for [.mli] [val] declarations, [false] for [.ml] [let]/[and] bindings. *)
  cb_lead_kw : Token.t;  (** Leading [let], [and], or [val] token (owns trivia above subroutine). *)
  cb_rec_kw : Token.t option;  (** Optional [rec] keyword token. *)
  cb_name_tok : Token.t;  (** Function identifier token. *)
  cb_body_tokens : Token.t list;  (** Signature/body tokens; final token owns trivia immediately below subroutine. *)
}

(** Top-level or submodule-level OCaml 5.5 structure/signature item. *)
type structure_item =
  | Type_decl_group of type_decl list  (** [type ... and ...] declaration group. *)
  | Class_decl_group of class_decl list  (** [class ... and ...] declaration group. *)
  | Codec_decl_group of codec_binding list  (** Recognized JSON codec subroutine declaration(s). *)
  | Module_decl of {
      mod_kw : Token.t;  (** Leading [module] keyword token. *)
      mod_name : Token.t;  (** Capitalized module identifier token. *)
      mod_header_tokens : Token.t list;  (** Tokens between [mod_name] and [struct]/[sig]. *)
      mod_open_kw : Token.t;  (** [struct] or [sig] keyword token. *)
      mod_items : structure_item list;  (** Recursively parsed inner items. *)
      mod_end_kw : Token.t;  (** Matching [end] keyword token. *)
      mod_tail_tokens : Token.t list;  (** Trailing attributes or [;;] after [end]. *)
    }  (** Nested module block [module Name ... = struct ... end]. *)
  | Raw_structure_item of Token.t list  (** Any other OCaml 5.5 item preserved 100% verbatim. *)

(** Complete lossless Concrete Syntax Tree of an OCaml [.ml] or [.mli] file. *)
type source_file = {
  items : structure_item list;  (** Ordered structure or signature items. *)
  eof : Token.t;  (** Final [Token.Eof] sentinel holding trailing end-of-file trivia. *)
}

(** Flattens an [attribute] node back to its exact ordered [Token.t list].
    @param attr Attribute node.
    @return Exact token sequence. *)
let attribute_tokens attr =
  (attr.attr_open :: attr.attr_payload) @ [ attr.attr_close ]

(** Flattens a [type_expr] node back to its exact ordered [Token.t list].
    @param te Type expression node.
    @return Exact token sequence. *)
let rec type_expr_tokens te =
  match te with
  | Te_bool t | Te_int t | Te_float t | Te_string t | Te_unit t -> [ t ]
  | Te_json ts | Te_ref (ts, _) | Te_raw ts -> ts
  | Te_option { inner; option_kw } -> type_expr_tokens inner @ [ option_kw ]
  | Te_list { inner; list_kw } -> type_expr_tokens inner @ [ list_kw ]
  | Te_paren { lparen; inner; rparen } ->
      (lparen :: type_expr_tokens inner) @ [ rparen ]

(** Flattens a [record_field] node back to its exact ordered [Token.t list].
    @param rf Record field node.
    @return Exact token sequence. *)
let record_field_tokens rf =
  Option.to_list rf.rf_mutable
  @ [ rf.rf_name; rf.rf_colon ]
  @ type_expr_tokens rf.rf_type
  @ List.concat_map attribute_tokens rf.rf_attrs
  @ Option.to_list rf.rf_semi

(** Flattens a [type_decl] node back to its exact ordered [Token.t list].
    @param td Type declaration node.
    @return Exact token sequence. *)
let type_decl_tokens td =
  let kind_toks =
    match td.td_kind with
    | Record_type { lbrace; fields; rbrace } ->
        (lbrace :: List.concat_map record_field_tokens fields) @ [ rbrace ]
    | Other_type ts -> ts
  in
  [ td.td_lead_kw ]
  @ Option.to_list td.td_nonrec
  @ td.td_params
  @ [ td.td_name ]
  @ Option.to_list td.td_eq
  @ kind_toks
  @ List.concat_map attribute_tokens td.td_attrs

(** Flattens a [class_field] node back to its exact ordered [Token.t list].
    @param cf Class field node.
    @return Exact token sequence. *)
let class_field_tokens cf =
  match cf with
  | Cf_val { val_kw; mutable_kw; val_name; val_colon_type; val_rhs; val_attrs }
    ->
      let ct_toks =
        match val_colon_type with
        | None -> []
        | Some (col, te) -> col :: type_expr_tokens te
      in
      let rhs_toks =
        match val_rhs with None -> [] | Some (eq, ex) -> eq :: ex
      in
      [ val_kw ]
      @ Option.to_list mutable_kw
      @ [ val_name ]
      @ ct_toks
      @ rhs_toks
      @ List.concat_map attribute_tokens val_attrs
  | Cf_method
      {
        method_kw;
        private_kw;
        method_name;
        method_params;
        method_colon_type;
        method_rhs;
        method_attrs;
      } ->
      let ct_toks =
        match method_colon_type with
        | None -> []
        | Some (col, te) -> col :: type_expr_tokens te
      in
      let rhs_toks =
        match method_rhs with None -> [] | Some (eq, ex) -> eq :: ex
      in
      [ method_kw ]
      @ Option.to_list private_kw
      @ [ method_name ]
      @ method_params
      @ ct_toks
      @ rhs_toks
      @ List.concat_map attribute_tokens method_attrs
  | Cf_other ts -> ts

(** Flattens a [class_decl] node back to its exact ordered [Token.t list].
    @param cd Class declaration node.
    @return Exact token sequence. *)
let class_decl_tokens cd =
  [ cd.cd_lead_kw ]
  @ Option.to_list cd.cd_virtual
  @ [ cd.cd_name ]
  @ List.concat_map (fun cp -> cp.cp_tokens) cd.cd_params
  @ [ cd.cd_sep ]
  @ cd.cd_pre_object
  @ [ cd.cd_object_kw ]
  @ cd.cd_self_pat
  @ List.concat_map class_field_tokens cd.cd_fields
  @ [ cd.cd_end_kw ]
  @ List.concat_map attribute_tokens cd.cd_attrs

(** Flattens a [codec_binding] node back to its exact ordered [Token.t list].
    @param cb Codec binding node.
    @return Exact token sequence. *)
let codec_binding_tokens cb =
  [ cb.cb_lead_kw ]
  @ Option.to_list cb.cb_rec_kw
  @ (cb.cb_name_tok :: cb.cb_body_tokens)

(** Flattens a [structure_item] node back to its exact ordered [Token.t list].
    @param item Structure/signature item node.
    @return Exact token sequence. *)
let rec structure_item_tokens item =
  match item with
  | Type_decl_group tds -> List.concat_map type_decl_tokens tds
  | Class_decl_group cds -> List.concat_map class_decl_tokens cds
  | Codec_decl_group cbs -> List.concat_map codec_binding_tokens cbs
  | Module_decl
      {
        mod_kw;
        mod_name;
        mod_header_tokens;
        mod_open_kw;
        mod_items;
        mod_end_kw;
        mod_tail_tokens;
      } ->
      [ mod_kw; mod_name ]
      @ mod_header_tokens
      @ [ mod_open_kw ]
      @ List.concat_map structure_item_tokens mod_items
      @ [ mod_end_kw ]
      @ mod_tail_tokens
  | Raw_structure_item ts -> ts

(** Flattens an entire [source_file] CST back to its exact [Token.t list] (including [eof]).
    @param file Parsed CST source file.
    @return Complete lossless token stream. *)
let source_file_tokens file =
  List.concat_map structure_item_tokens file.items @ [ file.eof ]

(** Decodes basic OCaml string-literal escapes inside an attribute payload string `"..."`.
    @param raw Raw OCaml string token including surrounding double quotes.
    @return Unquoted string content. *)
let unquote_ocaml_string raw =
  let n = String.length raw in
  let inner = String.sub raw 1 (n - 2) in
  let ilen = String.length inner in
  let buf = Buffer.create ilen in
  let i = ref 0 in
  while !i < ilen do
    let c = inner.[!i] in
    if Char.equal c '\x5c' && !i + 1 < ilen then (
      let nxt = inner.[!i + 1] in
      (match nxt with
      | '\x22' -> Buffer.add_char buf '\x22'
      | '\x5c' -> Buffer.add_char buf '\x5c'
      | 'n' -> Buffer.add_char buf '\x0a'
      | 'r' -> Buffer.add_char buf '\x0d'
      | 't' -> Buffer.add_char buf '\x09'
      | other ->
          Buffer.add_char buf '\x5c';
          Buffer.add_char buf other);
      i := !i + 2)
    else (
      Buffer.add_char buf c;
      incr i)
  done;
  Buffer.contents buf

(** Extracts the dotted attribute name and trailing payload tokens from an [attribute].
    @param attr Attribute node.
    @return Pair [(dotted_name, remaining_payload_tokens)]. *)
let split_attr_name attr =
  let rec loop ts acc =
    match ts with
    | tok :: ({ Token.kind = Token.Dot; _ } :: next_tok :: rest) ->
        loop (next_tok :: rest) (acc ^ tok.Token.text ^ ".")
    | tok :: rest -> (acc ^ tok.Token.text, rest)
    | [] -> ("", [])
  in
  loop attr.attr_payload ""

(** Extracts the custom JSON property key from [[@json.key "..."]] or [[@key "..."]] if present.
    @param attrs Attribute list attached to a record field or class method.
    @return [Some decoded_key] if present, else [None]. *)
let extract_json_key_attr attrs =
  List.find_map
    (fun attr ->
      let aname, rest = split_attr_name attr in
      if String.equal aname "json.key" || String.equal aname "key" then
        match rest with
        | { Token.kind = Token.String_lit raw; _ } :: _ ->
            Some (unquote_ocaml_string raw)
        | _ -> None
      else None)
    attrs

(** Checks whether an attribute list contains an attribute with the given identifier name (e.g., ["json.empty_object"]).
    @param name Dotted attribute identifier to match.
    @param attrs Attribute list to inspect.
    @return [true] when found. *)
let has_attr_named name attrs =
  List.exists
    (fun attr ->
      let aname, _ = split_attr_name attr in
      String.equal aname name)
    attrs

(** Classifies a function/value name into [(udt_name, codec_role)] if it matches a codec naming suffix.
    @param ident Lowercase OCaml function name (e.g., ["user_to_json"]).
    @return [Some (udt_name, role)] when [ident] ends with [_to_json], [_of_json], [_to_json_string], or [_of_json_string]. *)
let classify_codec_ident ident =
  let try_suffix suf role =
    if
      String.ends_with ~suffix:suf ident
      && String.length ident > String.length suf
    then
      let prefix =
        String.sub ident 0 (String.length ident - String.length suf)
      in
      Some (prefix, role)
    else None
  in
  match try_suffix "_to_json_string" To_json_string with
  | Some _ as r -> r
  | None -> (
      match try_suffix "_of_json_string" Of_json_string with
      | Some _ as r -> r
      | None -> (
          match try_suffix "_to_json" To_json with
          | Some _ as r -> r
          | None -> try_suffix "_of_json" Of_json))
