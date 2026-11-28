(** JSON Schema (Draft 2020-12 and Draft-07) parser and emitter backed by [Schema_ir]. *)

open Result_syntax

(** Constructs a [Schema_validation_error] at [pointer] with [reason].
    @param pointer JSON Pointer string.
    @param reason Validation error explanation.
    @return [Error err] value. *)
let schema_err pointer reason =
  Error (Error.make (Error.Schema_validation_error { pointer; reason }))

(** Heuristically detects whether a parsed [Json.t] document represents a JSON Schema rather than sample data.
    @param json Root JSON value to inspect.
    @return [true] when [json] exhibits JSON Schema keywords ([$schema], [$ref], [$defs], or [type] with schema facets). *)
let is_json_schema json =
  match json with
  | Json.Object fields ->
      let has k = List.exists (fun (fk, _) -> String.equal fk k) fields in
      if has "$schema" || has "$ref" || has "$defs" then true
      else
        (match Json.member "type" json with
        | Some (Json.String ("object" | "array")) ->
            has "properties" || has "definitions" || has "items"
            || has "additionalProperties"
        | _ -> false)
  | _ -> false

(** Extracts a string list from the ["required"] property of an object schema.
    @param pointer JSON Pointer context for diagnostics.
    @param schema_obj Enclosing JSON Schema object.
    @return [Ok required_keys] or [Error err] if ["required"] is not an array of strings. *)
let parse_required_list ~pointer schema_obj =
  match Json.member "required" schema_obj with
  | None -> Ok []
  | Some (Json.Array items) ->
      map_list
        (fun item ->
          match item with
          | Json.String s -> Ok s
          | _ ->
              schema_err (pointer ^ "/required")
                "Elements of 'required' must be strings")
        items
  | Some _ ->
      schema_err (pointer ^ "/required") "'required' must be a JSON array"

(** Validates that an object schema's ["properties"] map contains no duplicate raw JSON keys.
    @param udt_name Enclosing OCaml UDT name for diagnostics.
    @param keys Ordered list of raw JSON property names.
    @return [Ok ()] when all keys are distinct, or [Error Duplicate_field]. *)
let check_unique_json_keys ~udt_name keys =
  let rec loop rem seen =
    match rem with
    | [] -> Ok ()
    | k :: rest ->
        if List.exists (String.equal k) seen then
          Error
            (Error.make
               (Error.Duplicate_field { udt_name; field_name = k }))
        else loop rest (k :: seen)
  in
  loop keys []

(** Decodes RFC 6901 JSON Pointer escape sequences (["~1"] -> ["/"] and ["~0"] -> ["~"]).
    @param token Escaped JSON Pointer reference segment.
    @return Unescaped definition key. *)
let unescape_json_pointer token =
  token
  |> String.replace_all ~sub:"~1" ~by:"/"
  |> String.replace_all ~sub:"~0" ~by:"~"

(** Resolves a local JSON Pointer reference (["#"], ["#/$defs/X"], ["#/definitions/X"]).
    @param pointer JSON Pointer where [$ref] appeared.
    @param root_ocaml_name OCaml type name of the root schema.
    @param defs Combined [($defs @ definitions)] association list.
    @param ref_str Raw [$ref] string value.
    @return [Ok (`Root rname | `Def (def_key, def_json))] or [Error err]. *)
let resolve_ref ~pointer ~root_ocaml_name ~defs ref_str =
  if String.equal ref_str "#" then Ok (`Root root_ocaml_name)
  else
    let def_name_opt =
      if String.starts_with ~prefix:"#/$defs/" ref_str then
        Some (unescape_json_pointer (String.drop_first 8 ref_str))
      else if String.starts_with ~prefix:"#/definitions/" ref_str then
        Some (unescape_json_pointer (String.drop_first 14 ref_str))
      else None
    in
    match def_name_opt with
    | None ->
        schema_err pointer ("Unsupported or external $ref '" ^ ref_str ^ "'")
    | Some dname -> (
        match List.find_opt (fun (k, _) -> String.equal k dname) defs with
        | Some (_, djson) -> Ok (`Def (dname, djson))
        | None ->
            schema_err pointer ("Unresolved local $ref '" ^ ref_str ^ "'"))

(** Parses a JSON Schema document into a topologically ordered [Schema_ir.schema_bundle].
    @param root_name Default UDT name when the root schema omits ["title"] (defaults to ["root"]).
    @param flavor Target UDT syntactic flavor ([Record] by default).
    @param json Parsed JSON Schema object.
    @return [Ok bundle] or [Error Schema_validation_error]. *)
let of_json ?(root_name = "root") ?(flavor = Schema_ir.Record) json =
  match json with
  | Json.Object _ ->
      let extract_defs key =
        match Json.member key json with
        | None -> Ok []
        | Some (Json.Object pairs) -> Ok pairs
        | Some _ ->
            schema_err ("/" ^ key) ("'" ^ key ^ "' must be a JSON object")
      in
      let* defs_2020 = extract_defs "$defs" in
      let* defs_07 = extract_defs "definitions" in
      let all_defs = defs_2020 @ defs_07 in
      let root_title =
        match Json.member "title" json with
        | Some (Json.String t) when not (String.is_empty (String.trim t)) -> t
        | _ -> root_name
      in
      let root_ocaml_name = Naming.sanitize_ocaml_ident root_title in
      let in_progress = ref [] in
      let completed = ref [] in
      let add_completed (u : Schema_ir.udt) =
        if
          not
            (List.exists
               (fun (x : Schema_ir.udt) ->
                 String.equal x.ocaml_type_name u.ocaml_type_name)
               !completed)
        then completed := u :: !completed
      in
      let rec parse_object_udt ~pointer ~ocaml_name ~title schema_obj =
        if List.exists (String.equal ocaml_name) !in_progress then Ok ()
        else (
          in_progress := ocaml_name :: !in_progress;
          let* req_keys = parse_required_list ~pointer schema_obj in
          let doc =
            Option.bind
              (Json.member "description" schema_obj)
              Json.to_string_opt
          in
          let* prop_pairs =
            match Json.member "properties" schema_obj with
            | None -> Ok []
            | Some (Json.Object ps) -> Ok ps
            | Some _ ->
                schema_err (pointer ^ "/properties")
                  "'properties' must be a JSON object"
          in
          let raw_keys = List.map fst prop_pairs in
          let* () = check_unique_json_keys ~udt_name:ocaml_name raw_keys in
          let name_map = Naming.deduplicate_field_names raw_keys in
          let combined =
            List.combine name_map (List.map snd prop_pairs)
          in
          let* fields =
            map_list
              (fun ((ocaml_fname, json_key), prop_schema) ->
                let child_hint = ocaml_name ^ "_" ^ ocaml_fname in
                let fptr = pointer ^ "/properties/" ^ json_key in
                let* base_typ =
                  parse_type_expr ~pointer:fptr ~child_hint prop_schema
                in
                let is_req = List.exists (String.equal json_key) req_keys in
                let final_typ =
                  if is_req then base_typ else Schema_ir.wrap_option base_typ
                in
                let fdoc =
                  Option.bind
                    (Json.member "description" prop_schema)
                    Json.to_string_opt
                in
                let mutable_field =
                  match Json.member "x-ocaml-mutable" prop_schema with
                  | Some (Json.Bool true) -> true
                  | _ -> false
                in
                Ok
                  {
                    Schema_ir.ocaml_name = ocaml_fname;
                    json_name = json_key;
                    field_type = final_typ;
                    required = is_req;
                    mutable_field;
                    doc = fdoc;
                  })
              combined
          in
          add_completed
            {
              Schema_ir.ocaml_type_name = ocaml_name;
              json_title = title;
              flavor;
              fields;
              doc;
            };
          Ok ())
      and parse_type_expr ~pointer ~child_hint schema_val =
        match schema_val with
        | Json.Object fields -> (
            match Json.member "$ref" schema_val with
            | Some (Json.String ref_str) -> (
                let* target =
                  resolve_ref ~pointer:(pointer ^ "/$ref") ~root_ocaml_name
                    ~defs:all_defs ref_str
                in
                match target with
                | `Root rname -> Ok (Schema_ir.T_ref rname)
                | `Def (dname, djson) ->
                    let def_ocaml = Naming.sanitize_ocaml_ident dname in
                    let def_title =
                      match Json.member "title" djson with
                      | Some (Json.String t) -> t
                      | _ -> dname
                    in
                    let* () =
                      parse_object_udt ~pointer:("#/$defs/" ^ dname)
                        ~ocaml_name:def_ocaml ~title:def_title djson
                    in
                    Ok (Schema_ir.T_ref def_ocaml))
            | Some _ ->
                schema_err (pointer ^ "/$ref") "'$ref' must be a string"
            | None -> (
                let union_opt =
                  match Json.member "anyOf" schema_val with
                  | Some u -> Some ("anyOf", u)
                  | None -> (
                      match Json.member "oneOf" schema_val with
                      | Some u -> Some ("oneOf", u)
                      | None -> None)
                in
                match union_opt with
                | Some (ukw, Json.Array branches) -> (
                    let is_null_branch b =
                      match Json.member "type" b with
                      | Some (Json.String "null") -> true
                      | _ -> false
                    in
                    let has_null = List.exists is_null_branch branches in
                    let non_null =
                      List.filter (fun b -> not (is_null_branch b)) branches
                    in
                    match (has_null, non_null) with
                    | true, [ single ] ->
                        let+ inner =
                          parse_type_expr ~pointer:(pointer ^ "/" ^ ukw)
                            ~child_hint single
                        in
                        Schema_ir.wrap_option inner
                    | _ -> Ok Schema_ir.T_any_json)
                | Some (ukw, _) ->
                    schema_err (pointer ^ "/" ^ ukw)
                      ("'" ^ ukw ^ "' must be a JSON array")
                | None -> (
                    match Json.member "type" schema_val with
                    | Some (Json.String "boolean") -> Ok Schema_ir.T_bool
                    | Some (Json.String "integer") -> Ok Schema_ir.T_int
                    | Some (Json.String "number") -> Ok Schema_ir.T_float
                    | Some (Json.String "string") -> Ok Schema_ir.T_string
                    | Some (Json.String "null") ->
                        Ok (Schema_ir.T_option Schema_ir.T_any_json)
                    | Some (Json.String "array") -> (
                        match Json.member "items" schema_val with
                        | None -> Ok (Schema_ir.T_list Schema_ir.T_any_json)
                        | Some item_schema ->
                            let+ elem_t =
                              parse_type_expr ~pointer:(pointer ^ "/items")
                                ~child_hint:(child_hint ^ "_item") item_schema
                            in
                            Schema_ir.T_list elem_t)
                    | Some (Json.String "object") ->
                        parse_inline_object ~pointer ~child_hint schema_val
                    | Some (Json.Array type_list) ->
                        parse_type_array ~pointer ~child_hint fields type_list
                    | Some (Json.String unknown) ->
                        schema_err (pointer ^ "/type")
                          ("Unknown JSON Schema type '" ^ unknown ^ "'")
                    | Some _ ->
                        schema_err (pointer ^ "/type")
                          "'type' must be a string or array of strings"
                    | None -> (
                        match Json.member "properties" schema_val with
                        | Some _ ->
                            parse_inline_object ~pointer ~child_hint schema_val
                        | None -> Ok Schema_ir.T_any_json))))
        | Json.Bool true -> Ok Schema_ir.T_any_json
        | _ ->
            schema_err pointer
              "Schema definition must be a JSON object or boolean true"
      and parse_inline_object ~pointer ~child_hint schema_val =
        match
          ( Json.member "properties" schema_val,
            Json.member "additionalProperties" schema_val )
        with
        | None, _ | Some (Json.Object []), Some (Json.Bool true) ->
            Ok Schema_ir.T_any_json
        | Some (Json.Object _), _ ->
            let inline_title =
              match Json.member "title" schema_val with
              | Some (Json.String t) when not (String.is_empty (String.trim t)) ->
                  t
              | _ -> child_hint
            in
            let inline_name = Naming.sanitize_ocaml_ident inline_title in
            let+ () =
              parse_object_udt ~pointer ~ocaml_name:inline_name
                ~title:inline_title schema_val
            in
            Schema_ir.T_ref inline_name
        | Some _, _ ->
            schema_err (pointer ^ "/properties")
              "'properties' must be a JSON object"
      and parse_type_array ~pointer ~child_hint fields type_list =
        let* strs =
          map_list
            (fun v ->
              match v with
              | Json.String s -> Ok s
              | _ ->
                  schema_err (pointer ^ "/type")
                    "Type union array elements must be strings")
            type_list
        in
        let has_null = List.exists (String.equal "null") strs in
        let non_null = List.filter (fun s -> not (String.equal s "null")) strs in
        match (has_null, non_null) with
        | true, [ single_type ] ->
            let rewritten =
              Json.Object
                (List.map
                   (fun (k, v) ->
                     if String.equal k "type" then (k, Json.String single_type)
                     else (k, v))
                   fields)
            in
            let+ base = parse_type_expr ~pointer ~child_hint rewritten in
            Schema_ir.wrap_option base
        | _ -> Ok Schema_ir.T_any_json
      in
      let root_type_ok =
        match Json.member "type" json with
        | None | Some (Json.String "object") -> true
        | _ -> false
      in
      if not root_type_ok then
        schema_err "/type" "Root JSON Schema must have type 'object'"
      else
        let* () =
          parse_object_udt ~pointer:"" ~ocaml_name:root_ocaml_name
            ~title:root_title json
        in
        let sorted = Schema_ir.sort_definitions (List.rev !completed) in
        Ok { Schema_ir.root = root_ocaml_name; definitions = sorted }
  | _ -> schema_err "" "Root JSON Schema must be a JSON object"

(** Serializes a [Schema_ir.typ] into its JSON Schema Draft 2020-12 key-value pairs.
    @param root_name [ocaml_type_name] of the root UDT (uses ["#"] vs ["#/$defs/..."]).
    @param nullable Whether to emit a nullable type representation.
    @param typ IR type to serialize.
    @return Association list of JSON Schema keywords for [typ]. *)
let rec typ_to_schema_fields ~root_name ~nullable typ =
  match typ with
  | Schema_ir.T_option inner ->
      typ_to_schema_fields ~root_name ~nullable:true inner
  | Schema_ir.T_bool ->
      if nullable then
        [ ("type", Json.Array [ Json.String "boolean"; Json.String "null" ]) ]
      else [ ("type", Json.String "boolean") ]
  | Schema_ir.T_int ->
      if nullable then
        [ ("type", Json.Array [ Json.String "integer"; Json.String "null" ]) ]
      else [ ("type", Json.String "integer") ]
  | Schema_ir.T_float ->
      if nullable then
        [ ("type", Json.Array [ Json.String "number"; Json.String "null" ]) ]
      else [ ("type", Json.String "number") ]
  | Schema_ir.T_string ->
      if nullable then
        [ ("type", Json.Array [ Json.String "string"; Json.String "null" ]) ]
      else [ ("type", Json.String "string") ]
  | Schema_ir.T_any_json -> []
  | Schema_ir.T_list elem ->
      let base =
        [
          ("type", Json.String "array");
          ( "items",
            Json.Object (typ_to_schema_fields ~root_name ~nullable:false elem)
          );
        ]
      in
      if nullable then
        [
          ( "anyOf",
            Json.Array
              [ Json.Object base; Json.Object [ ("type", Json.String "null") ] ]
          );
        ]
      else base
  | Schema_ir.T_ref target ->
      let ref_uri =
        if String.equal target root_name then "#" else "#/$defs/" ^ target
      in
      let ref_fields = [ ("$ref", Json.String ref_uri) ] in
      if nullable then
        [
          ( "anyOf",
            Json.Array
              [
                Json.Object ref_fields;
                Json.Object [ ("type", Json.String "null") ];
              ] );
        ]
      else ref_fields

(** Serializes a single [Schema_ir.udt] into a JSON Schema ["type": "object"] object.
    @param is_root Whether to prepend the Draft 2020-12 [$schema] URI.
    @param root_name [ocaml_type_name] of the bundle root.
    @param defs_field Optional [("$defs", ...)] pair for the root object.
    @param udt UDT definition to serialize.
    @return [Json.Object] representing [udt]. *)
let udt_to_schema_object ~is_root ~root_name ~defs_field (udt : Schema_ir.udt) =
  let props =
    List.map
      (fun (f : Schema_ir.field) ->
        let base_t =
          if f.required then f.field_type
          else Schema_ir.unwrap_option f.field_type
        in
        let prop_fields =
          typ_to_schema_fields ~root_name ~nullable:false base_t
        in
        let with_doc =
          match f.doc with
          | Some d -> ("description", Json.String d) :: prop_fields
          | None -> prop_fields
        in
        let with_mut =
          if f.mutable_field then
            with_doc @ [ ("x-ocaml-mutable", Json.Bool true) ]
          else with_doc
        in
        (f.json_name, Json.Object with_mut))
      udt.fields
  in
  let req_names =
    List.filter_map
      (fun (f : Schema_ir.field) ->
        if f.required then Some (Json.String f.json_name) else None)
      udt.fields
  in
  let header =
    (if is_root then
       [
         ( "$schema",
           Json.String "https://json-schema.org/draft/2020-12/schema" );
       ]
     else [])
    @ [ ("title", Json.String udt.json_title) ]
    @
    match udt.doc with
    | Some d -> [ ("description", Json.String d) ]
    | None -> []
  in
  let body =
    [ ("type", Json.String "object"); ("properties", Json.Object props) ]
    @ (if List.is_empty req_names then []
       else [ ("required", Json.Array req_names) ])
    @ [ ("additionalProperties", Json.Bool false) ]
    @ defs_field
  in
  Json.Object (header @ body)

(** Emits a canonical JSON Schema (Draft 2020-12) [Json.t] from a [Schema_ir.schema_bundle].
    @param bundle Source UDT schema bundle.
    @return Valid Draft 2020-12 JSON Schema AST. *)
let to_json (bundle : Schema_ir.schema_bundle) =
  let root_udt_opt =
    List.find_opt
      (fun (u : Schema_ir.udt) ->
        String.equal u.ocaml_type_name bundle.root)
      bundle.definitions
  in
  let helper_udts =
    List.filter
      (fun (u : Schema_ir.udt) ->
        not (String.equal u.ocaml_type_name bundle.root))
      bundle.definitions
  in
  let defs_field =
    if List.is_empty helper_udts then []
    else
      let entries =
        List.map
          (fun (u : Schema_ir.udt) ->
            ( u.ocaml_type_name,
              udt_to_schema_object ~is_root:false ~root_name:bundle.root
                ~defs_field:[] u ))
          helper_udts
      in
      [ ("$defs", Json.Object entries) ]
  in
  match root_udt_opt with
  | Some root_u ->
      udt_to_schema_object ~is_root:true ~root_name:bundle.root ~defs_field
        root_u
  | None ->
      Json.Object
        [
          ( "$schema",
            Json.String "https://json-schema.org/draft/2020-12/schema" );
          ("title", Json.String bundle.root);
          ("type", Json.String "object");
          ("properties", Json.Object []);
          ("additionalProperties", Json.Bool false);
        ]
