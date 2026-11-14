(** Sample JSON value type inference, canonical sample emission, and auto-dispatch input parsing. *)

(** Dispatch mode determining how an input [Json.t] document is interpreted. *)
type input_mode =
  | Auto  (** Automatically detect JSON Schema vs Sample JSON via [Json_schema.is_json_schema]. *)
  | Schema  (** Strictly interpret input as a JSON Schema document. *)
  | Sample  (** Strictly interpret input as an example Sample JSON payload. *)

(** Unifies two inferred [Schema_ir.typ] values across array elements or merged object properties.
    @param a First inferred type.
    @param b Second inferred type.
    @return Least upper bound [Schema_ir.typ] capable of representing both [a] and [b]. *)
let rec unify_types a b =
  if Schema_ir.equal_typ a b then a
  else
    match (a, b) with
    | Schema_ir.T_option Schema_ir.T_any_json, other
    | other, Schema_ir.T_option Schema_ir.T_any_json ->
        Schema_ir.wrap_option other
    | Schema_ir.T_option x, y ->
        Schema_ir.wrap_option (unify_types x (Schema_ir.unwrap_option y))
    | x, Schema_ir.T_option y -> Schema_ir.wrap_option (unify_types x y)
    | Schema_ir.T_int, Schema_ir.T_float | Schema_ir.T_float, Schema_ir.T_int ->
        Schema_ir.T_float
    | Schema_ir.T_list x, Schema_ir.T_list y ->
        Schema_ir.T_list (unify_types x y)
    | _, _ -> Schema_ir.T_any_json

(** Extracts object association lists when every element of [elems] is [Json.Object _].
    @param elems Candidate JSON array elements.
    @return [Some rows] when all elements are JSON objects, else [None]. *)
let extract_all_object_rows elems =
  let rec loop rem acc =
    match rem with
    | [] -> Some (List.rev acc)
    | Json.Object kv :: rest -> loop rest (kv :: acc)
    | _ :: _ -> None
  in
  loop elems []

(** Collects observed object properties across [rows] in first-seen key order,
    pairing each key with its first observed value, subsequent observed values, and observation count.
    @param rows Non-empty list of JSON object association lists.
    @return Ordered list of [(key, first_val, rest_vals, non_null_count)]. *)
let collect_key_observations rows =
  let update_entry k v entries =
    let is_non_null = match v with Json.Null -> 0 | _ -> 1 in
    let rec find rem acc =
      match rem with
      | [] -> List.rev ((k, v, [], is_non_null) :: acc)
      | (ek, first_v, rest_vs, nn_cnt) :: tl ->
          if String.equal ek k then
            List.rev_append acc
              ((ek, first_v, rest_vs @ [ v ], nn_cnt + is_non_null) :: tl)
          else find tl ((ek, first_v, rest_vs, nn_cnt) :: acc)
    in
    find entries []
  in
  List.fold_left
    (fun acc row ->
      List.fold_left (fun a (k, v) -> update_entry k v a) acc row)
    [] rows

(** Infers a [Schema_ir.schema_bundle] from a Sample JSON object (or non-empty array of objects).
    @param root_name Root UDT identifier name (defaults to ["root"]).
    @param flavor Target UDT syntactic flavor ([Record] by default).
    @param json Parsed Sample JSON value.
    @return [Ok bundle] or [Error Inference_error] if the root cannot represent a UDT. *)
let infer ?(root_name = "root") ?(flavor = Schema_ir.Record) json =
  let root_ocaml = Naming.sanitize_ocaml_ident root_name in
  let defs = ref [] in
  let register_udt (u : Schema_ir.udt) =
    let filtered =
      List.filter
        (fun (x : Schema_ir.udt) ->
          not (String.equal x.ocaml_type_name u.ocaml_type_name))
        !defs
    in
    defs := u :: filtered
  in
  let rec infer_value ~hint v =
    match v with
    | Json.Null -> Schema_ir.T_option Schema_ir.T_any_json
    | Json.Bool _ -> Schema_ir.T_bool
    | Json.Int _ -> Schema_ir.T_int
    | Json.Float _ -> Schema_ir.T_float
    | Json.String _ -> Schema_ir.T_string
    | Json.Object kv ->
        let udt_name = Naming.sanitize_ocaml_ident hint in
        infer_object_group ~ocaml_name:udt_name ~title:hint [ kv ];
        Schema_ir.T_ref udt_name
    | Json.Array [] -> Schema_ir.T_list Schema_ir.T_any_json
    | Json.Array (first_elem :: rest_elems as elems) -> (
        match extract_all_object_rows elems with
        | Some obj_rows ->
            let item_name = Naming.sanitize_ocaml_ident (hint ^ "_item") in
            infer_object_group ~ocaml_name:item_name ~title:(hint ^ "_item")
              obj_rows;
            Schema_ir.T_list (Schema_ir.T_ref item_name)
        | None ->
            let elem_hint = hint ^ "_item" in
            let first_t = infer_value ~hint:elem_hint first_elem in
            let rest_ts = List.map (infer_value ~hint:elem_hint) rest_elems in
            Schema_ir.T_list (List.fold_left unify_types first_t rest_ts))
  and infer_object_group ~ocaml_name ~title rows =
    let row_count = List.length rows in
    let observations = collect_key_observations rows in
    let ordered_keys = List.map (fun (k, _, _, _) -> k) observations in
    let name_pairs = Naming.deduplicate_field_names ordered_keys in
    let combined = List.combine name_pairs observations in
    let fields =
      List.map
        (fun ((ocaml_fname, json_key), (_, first_v, rest_vs, nn_cnt)) ->
          let child_hint = ocaml_name ^ "_" ^ ocaml_fname in
          let first_t = infer_value ~hint:child_hint first_v in
          let rest_ts = List.map (infer_value ~hint:child_hint) rest_vs in
          let merged_t = List.fold_left unify_types first_t rest_ts in
          let present_everywhere = Int.equal nn_cnt row_count in
          let final_t =
            if present_everywhere then merged_t
            else Schema_ir.wrap_option merged_t
          in
          {
            Schema_ir.ocaml_name = ocaml_fname;
            json_name = json_key;
            field_type = final_t;
            required = present_everywhere;
            mutable_field = false;
            doc = None;
          })
        combined
    in
    register_udt
      {
        Schema_ir.ocaml_type_name = ocaml_name;
        json_title = title;
        flavor;
        fields;
        doc = None;
      }
  in
  match json with
  | Json.Object kv ->
      infer_object_group ~ocaml_name:root_ocaml ~title:root_name [ kv ];
      let sorted = Schema_ir.sort_definitions (List.rev !defs) in
      Ok { Schema_ir.root = root_ocaml; definitions = sorted }
  | Json.Array (_ :: _ as elems) -> (
      match extract_all_object_rows elems with
      | Some rows ->
          infer_object_group ~ocaml_name:root_ocaml ~title:root_name rows;
          let sorted = Schema_ir.sort_definitions (List.rev !defs) in
          Ok { Schema_ir.root = root_ocaml; definitions = sorted }
      | None ->
          Error
            (Error.make
               (Error.Inference_error
                  {
                    pointer = "/";
                    reason =
                      "Root sample JSON array must contain only JSON objects";
                  })))
  | _ ->
      Error
        (Error.make
           (Error.Inference_error
              {
                pointer = "/";
                reason =
                  "Root sample JSON must be a JSON object or non-empty array of JSON objects";
              }))

(** Emits a deterministic canonical Sample JSON object from a [Schema_ir.schema_bundle].
    @param bundle Source UDT schema bundle.
    @return Canonical example [Json.t] object conforming to [bundle]. *)
let emit_sample (bundle : Schema_ir.schema_bundle) =
  let find_udt name =
    List.find_opt
      (fun (u : Schema_ir.udt) -> String.equal u.ocaml_type_name name)
      bundle.definitions
  in
  let rec sample_for_typ stack typ =
    match typ with
    | Schema_ir.T_bool -> Json.Bool false
    | Schema_ir.T_int -> Json.Int 0
    | Schema_ir.T_float -> Json.Float 0.0
    | Schema_ir.T_string -> Json.String ""
    | Schema_ir.T_any_json -> Json.Object []
    | Schema_ir.T_option _ -> Json.Null
    | Schema_ir.T_list _ -> Json.Array []
    | Schema_ir.T_ref target ->
        if List.exists (String.equal target) stack then Json.Object []
        else
          (match find_udt target with
          | Some u -> sample_for_udt (target :: stack) u
          | None -> Json.Object [])
  and sample_for_udt stack (udt : Schema_ir.udt) =
    let pairs =
      List.map
        (fun (f : Schema_ir.field) ->
          (f.json_name, sample_for_typ stack f.field_type))
        udt.fields
    in
    Json.Object pairs
  in
  match find_udt bundle.root with
  | Some root_u -> sample_for_udt [ bundle.root ] root_u
  | None -> Json.Object []

(** Parses a JSON document in [Auto], [Schema], or [Sample] mode into a [Schema_ir.schema_bundle].
    @param mode Input interpretation mode (defaults to [Auto]).
    @param root_name Default root UDT name (defaults to ["root"]).
    @param flavor Target UDT syntactic flavor (defaults to [Record]).
    @param json Parsed JSON AST.
    @return [Ok bundle] or [Error err]. *)
let parse_json_input ?(mode = Auto) ?(root_name = "root")
    ?(flavor = Schema_ir.Record) json =
  match mode with
  | Schema -> Json_schema.of_json ~root_name ~flavor json
  | Sample -> infer ~root_name ~flavor json
  | Auto ->
      if Json_schema.is_json_schema json then
        Json_schema.of_json ~root_name ~flavor json
      else infer ~root_name ~flavor json
