(** Capability 1: Extracts [Schema_ir] definitions from OCaml 5.5 Record and Class CSTs and emits JSON Schema or Sample JSON. *)

open Result_syntax

(** Strips [@param ...] and [@return ...] metadata lines from an [odoc] docstring body,
    leaving clean prose suitable for JSON Schema [description] fields.
    @param raw Raw trimmed docstring body.
    @return [Some prose] when non-empty after tag stripping, else [None]. *)
let clean_doc_prose raw =
  let lines = String.split_on_char '\x0a' raw in
  let kept =
    List.filter_map
      (fun line ->
        let t = String.trim line in
        if
          String.is_empty t
          || String.starts_with ~prefix:"@param" t
          || String.starts_with ~prefix:"@return" t
        then None
        else Some t)
      lines
  in
  let joined = String.trim (String.concat " " kept) in
  if String.is_empty joined then None else Some joined

(** Converts a [Cst.type_expr] node into its canonical [Schema_ir.typ] representation.
    @param te Parsed OCaml CST type expression.
    @return [Ok ir_typ] or [Error Unsupported_udt_construct] for unmappable types (tuples, arrows, GADTs). *)
let rec cst_type_to_ir te =
  match te with
  | Cst.Te_bool _ -> Ok Schema_ir.T_bool
  | Cst.Te_int _ -> Ok Schema_ir.T_int
  | Cst.Te_float _ -> Ok Schema_ir.T_float
  | Cst.Te_string _ -> Ok Schema_ir.T_string
  | Cst.Te_json _ -> Ok Schema_ir.T_any_json
  | Cst.Te_ref (_, name) -> Ok (Schema_ir.T_ref name)
  | Cst.Te_option { inner; _ } ->
      let+ inner_ir = cst_type_to_ir inner in
      Schema_ir.T_option inner_ir
  | Cst.Te_list { inner; _ } ->
      let+ inner_ir = cst_type_to_ir inner in
      Schema_ir.T_list inner_ir
  | Cst.Te_paren { inner; _ } -> cst_type_to_ir inner
  | Cst.Te_unit tok ->
      Error
        (Error.make ~span:tok.Token.span
           (Error.Unsupported_udt_construct
              {
                construct = "unit field type";
                hint =
                  "Use bool, int, float, string, json, 'a option, 'a list, or another UDT";
              }))
  | Cst.Te_raw toks ->
      let txt = String.trim (Token.list_to_string toks) in
      Error
        (Error.make
           (Error.Unsupported_udt_construct
              {
                construct = txt;
                hint =
                  "Replace tuple/function/polymorphic type with a concrete record, class, list, or option";
              }))

(** Extracts documentation attached to a [Cst.record_field] (checking leading trivia first, then trailing trivia).
    @param rf Record field CST node.
    @return Cleaned optional docstring prose. *)
let record_field_doc (rf : Cst.record_field) =
  let lead_tok =
    match rf.rf_mutable with Some m -> m | None -> rf.rf_name
  in
  match Trivia.last_docstring_in_list lead_tok.leading_trivia with
  | Some d -> clean_doc_prose d
  | None -> (
      let trail_triv =
        match rf.rf_semi with
        | Some s -> s.trailing_trivia
        | None ->
            List.fold_left
              (fun _ (t : Token.t) -> t.trailing_trivia)
              rf.rf_colon.trailing_trivia
              (Cst.record_field_tokens rf)
      in
      match Trivia.last_docstring_in_list trail_triv with
      | Some d -> clean_doc_prose d
      | None -> None)

(** Validates that an extracted UDT contains no duplicate OCaml field names or duplicate effective JSON keys.
    @param udt_name Enclosing UDT name for diagnostics.
    @param fields Extracted ordered fields.
    @return [Ok ()] when all OCaml names and JSON keys are pairwise distinct, or [Error Duplicate_field]. *)
let check_unique_udt_fields ~udt_name (fields : Schema_ir.field list) =
  let rec loop rem seen_ocaml seen_json =
    match rem with
    | [] -> Ok ()
    | f :: rest ->
        if List.exists (String.equal f.Schema_ir.ocaml_name) seen_ocaml then
          Error
            (Error.make
               (Error.Duplicate_field
                  { udt_name; field_name = f.ocaml_name }))
        else if List.exists (String.equal f.json_name) seen_json then
          Error
            (Error.make
               (Error.Duplicate_field { udt_name; field_name = f.json_name }))
        else
          loop rest (f.ocaml_name :: seen_ocaml) (f.json_name :: seen_json)
  in
  loop fields [] []

(** Converts a [Cst.type_decl] into either [`Extracted udt], [`Unsupported (name, err)], or [`Ignored].
    @param td Type declaration CST node.
    @return Classification of [td] for schema extraction. *)
let classify_type_decl (td : Cst.type_decl) =
  let tname = td.td_name.text in
  let udt_doc =
    Option.bind
      (Trivia.last_docstring_in_list td.td_lead_kw.leading_trivia)
      clean_doc_prose
  in
  if not (List.is_empty td.td_params) then
    `Unsupported
      ( tname,
        Error.make ~span:td.td_name.span
          (Error.Unsupported_udt_construct
             {
               construct = "parameterized type '" ^ tname ^ "'";
               hint = "Instantiate type parameters to concrete types";
             }) )
  else
    match td.td_kind with
    | Cst.Record_type { fields; _ } -> (
        let field_res =
          let* raw_ir_fields =
            map_list
              (fun (rf : Cst.record_field) ->
                let* ir_t = cst_type_to_ir rf.rf_type in
                let ocaml_name = rf.rf_name.text in
                let json_name =
                  Option.value ~default:ocaml_name
                    (Cst.extract_json_key_attr rf.rf_attrs)
                in
                let is_nullable_attr =
                  Cst.has_attr_named "json.nullable" rf.rf_attrs
                in
                let required =
                  match ir_t with
                  | Schema_ir.T_option _ when not is_nullable_attr -> false
                  | _ -> true
                in
                Ok
                  {
                    Schema_ir.ocaml_name;
                    json_name;
                    field_type = ir_t;
                    required;
                    mutable_field = Option.is_some rf.rf_mutable;
                    doc = record_field_doc rf;
                  })
              fields
          in
          let+ () = check_unique_udt_fields ~udt_name:tname raw_ir_fields in
          raw_ir_fields
        in
        match field_res with
        | Ok ir_fields ->
            `Extracted
              {
                Schema_ir.ocaml_type_name = tname;
                json_title = tname;
                flavor = Schema_ir.Record;
                fields = ir_fields;
                doc = udt_doc;
              }
        | Error err -> `Unsupported (tname, err))
    | Cst.Other_type _ ->
        if Cst.has_attr_named "json.empty_object" td.td_attrs then
          `Extracted
            {
              Schema_ir.ocaml_type_name = tname;
              json_title = tname;
              flavor = Schema_ir.Record;
              fields = [];
              doc = udt_doc;
            }
        else `Ignored

(** Checks whether a [Cst.type_expr] represents an arrow/function signature (e.g., setter method in [.mli]).
    @param te CST type expression.
    @return [true] when [te] is a top-level function type. *)
let is_arrow_type te =
  match te with
  | Cst.Te_raw toks ->
      List.exists
        (fun t -> match t.Token.kind with Token.Arrow -> true | _ -> false)
        toks
  | _ -> false

(** Converts a [Cst.class_decl] into [`Extracted udt] or [`Unsupported (name, err)].
    @param cd Class declaration CST node.
    @return Extracted class UDT or unsupported error. *)
let classify_class_decl (cd : Cst.class_decl) =
  let cname = cd.cd_name.text in
  let udt_doc =
    Option.bind
      (Trivia.last_docstring_in_list cd.cd_lead_kw.leading_trivia)
      clean_doc_prose
  in
  let mutable_vals =
    List.filter_map
      (fun cf ->
        match cf with
        | Cst.Cf_val { mutable_kw = Some _; val_name; _ } ->
            let raw = val_name.text in
            let stripped =
              if String.ends_with ~suffix:"_" raw && String.length raw > 1 then
                String.sub raw 0 (String.length raw - 1)
              else raw
            in
            Some (raw, stripped)
        | _ -> None)
      cd.cd_fields
  in
  let getter_methods =
    List.filter_map
      (fun cf ->
        match cf with
        | Cst.Cf_method
            {
              private_kw = None;
              method_name;
              method_params = [];
              method_colon_type = Some (_, te);
              method_attrs;
              method_kw;
              _;
            }
          when not (is_arrow_type te) ->
            Some (method_name.text, te, method_attrs, method_kw)
        | _ -> None)
      cd.cd_fields
  in
  let fields_res =
    let* raw_ir_fields =
      map_list
        (fun (mname, te, mattrs, mkw) ->
          let* ir_t = cst_type_to_ir te in
          let json_name =
            Option.value ~default:mname (Cst.extract_json_key_attr mattrs)
          in
          let is_nullable_attr = Cst.has_attr_named "json.nullable" mattrs in
          let required =
            match ir_t with
            | Schema_ir.T_option _ when not is_nullable_attr -> false
            | _ -> true
          in
          let is_mut =
            List.exists
              (fun (raw_v, stripped_v) ->
                String.equal raw_v mname || String.equal stripped_v mname)
              mutable_vals
          in
          let fdoc =
            Option.bind
              (Trivia.last_docstring_in_list mkw.Token.leading_trivia)
              clean_doc_prose
          in
          Ok
            {
              Schema_ir.ocaml_name = mname;
              json_name;
              field_type = ir_t;
              required;
              mutable_field = is_mut;
              doc = fdoc;
            })
        getter_methods
    in
    let+ () = check_unique_udt_fields ~udt_name:cname raw_ir_fields in
    raw_ir_fields
  in
  match fields_res with
  | Ok ir_fields ->
      `Extracted
        {
          Schema_ir.ocaml_type_name = cname;
          json_title = cname;
          flavor = Schema_ir.Class;
          fields = ir_fields;
          doc = udt_doc;
        }
  | Error err -> `Unsupported (cname, err)

(** Filters [all_udts] to the transitive dependency closure reachable from [root_name], sorted topologically.
    @param root_name Selected root UDT name.
    @param all_udts All UDTs discovered in the CST.
    @return Topologically sorted subset reachable from [root_name]. *)
let reachable_closure ~root_name all_udts =
  let find_u name =
    List.find_opt
      (fun (u : Schema_ir.udt) -> String.equal u.ocaml_type_name name)
      all_udts
  in
  let visited = ref [] in
  let kept = ref [] in
  let rec dfs name =
    if not (List.exists (String.equal name) !visited) then (
      visited := name :: !visited;
      match find_u name with
      | None -> ()
      | Some u ->
          List.iter
            (fun (f : Schema_ir.field) ->
              List.iter dfs (Schema_ir.referenced_udts f.field_type))
            u.fields;
          kept := u :: !kept)
  in
  dfs root_name;
  Schema_ir.sort_definitions (List.rev !kept)

(** Extracts a topologically ordered [Schema_ir.schema_bundle] from a parsed OCaml [Cst.source_file].
    @param target_name Optional explicit UDT name to select as [bundle.root] (defaults to the last UDT in file order).
    @param file Lossless parsed OCaml CST.
    @return [Ok bundle] or [Error (Udt_not_found | Unsupported_udt_construct)]. *)
let extract_schema ?target_name (file : Cst.source_file) =
  let extracted = ref [] in
  let unsupported = ref [] in
  let rec walk_items items =
    List.iter
      (fun item ->
        match item with
        | Cst.Type_decl_group tds ->
            List.iter
              (fun td ->
                match classify_type_decl td with
                | `Extracted u -> extracted := u :: !extracted
                | `Unsupported pair -> unsupported := pair :: !unsupported
                | `Ignored -> ())
              tds
        | Cst.Class_decl_group cds ->
            List.iter
              (fun cd ->
                match classify_class_decl cd with
                | `Extracted u -> extracted := u :: !extracted
                | `Unsupported pair -> unsupported := pair :: !unsupported)
              cds
        | Cst.Module_decl { mod_items; _ } -> walk_items mod_items
        | Cst.Codec_decl_group _ | Cst.Raw_structure_item _ -> ())
      items
  in
  walk_items file.items;
  let all_udts = List.rev !extracted in
  let all_unsup = List.rev !unsupported in
  match target_name with
  | Some target -> (
      let clean_target = Naming.sanitize_ocaml_ident target in
      let find_in_udts name =
        List.find_opt
          (fun (u : Schema_ir.udt) -> String.equal u.ocaml_type_name name)
          all_udts
      in
      let matched_opt =
        match find_in_udts target with
        | Some u -> Some u
        | None -> find_in_udts clean_target
      in
      match matched_opt with
      | Some root_u ->
          let defs =
            reachable_closure ~root_name:root_u.ocaml_type_name all_udts
          in
          Ok { Schema_ir.root = root_u.ocaml_type_name; definitions = defs }
      | None -> (
          match
            List.find_opt
              (fun (n, _) ->
                String.equal n target || String.equal n clean_target)
              all_unsup
          with
          | Some (_, err) -> Error err
          | None -> Error (Error.make (Error.Udt_not_found { target_name = target }))))
  | None -> (
      match List.rev all_udts with
      | last_u :: _ ->
          let defs =
            reachable_closure ~root_name:last_u.ocaml_type_name all_udts
          in
          Ok { Schema_ir.root = last_u.ocaml_type_name; definitions = defs }
      | [] -> (
          match all_unsup with
          | (_, err) :: _ -> Error err
          | [] ->
              Error
                (Error.make
                   (Error.Udt_not_found { target_name = "<any record or class>" }))))

(** Parses OCaml 5.5 source code and emits a Draft 2020-12 JSON Schema string.
    @param target_name Optional explicit root UDT name.
    @param pretty Whether to indent the emitted JSON (defaults to [true]).
    @param ocaml_source Raw OCaml [.ml] or [.mli] source string.
    @return [Ok json_schema_string] or [Error err]. *)
let to_json_schema ?target_name ?(pretty = true) ocaml_source =
  let* cst = Cst_parser.parse ocaml_source in
  let+ bundle = extract_schema ?target_name cst in
  Json.to_string ~pretty (Json_schema.to_json bundle)

(** Parses OCaml 5.5 source code and emits a canonical Sample JSON string.
    @param target_name Optional explicit root UDT name.
    @param pretty Whether to indent the emitted JSON (defaults to [true]).
    @param ocaml_source Raw OCaml [.ml] or [.mli] source string.
    @return [Ok sample_json_string] or [Error err]. *)
let to_sample_json ?target_name ?(pretty = true) ocaml_source =
  let* cst = Cst_parser.parse ocaml_source in
  let+ bundle = extract_schema ?target_name cst in
  Json.to_string ~pretty (Json_infer.emit_sample bundle)
