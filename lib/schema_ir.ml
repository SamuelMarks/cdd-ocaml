(** Canonical intermediate representation (IR) bridging JSON Schema / Sample JSON and OCaml UDTs. *)

(** Strongly-typed IR for primitive, container, optional, dynamic, and named-UDT types. *)
type typ =
  | T_bool  (** Boolean primitive ([bool]). *)
  | T_int  (** 63-bit integer primitive ([int]). *)
  | T_float  (** IEEE-754 floating-point primitive ([float]). *)
  | T_string  (** UTF-8 string primitive ([string]). *)
  | T_any_json  (** Dynamic arbitrary JSON value ([Json.t] / [json]). *)
  | T_option of typ  (** Nullable or optional field/element (['a option]). *)
  | T_list of typ  (** Homogeneous JSON array (['a list]). *)
  | T_ref of string  (** Reference to a sibling UDT by its [ocaml_type_name]. *)

(** Syntactic target flavor for an OCaml user-defined type. *)
type udt_flavor =
  | Record  (** Idiomatic OCaml record declaration ([type name = { ... }]). *)
  | Class  (** OCaml object/class declaration ([class name ... = object ... end]). *)

(** Specification of a single field/property on a record or class UDT. *)
type field = {
  ocaml_name : string;  (** Validated snake_case OCaml identifier (keyword-escaped). *)
  json_name : string;  (** Exact original JSON property key. *)
  field_type : typ;  (** Strongly-typed field representation. *)
  required : bool;  (** Whether the JSON property is required to appear on objects. *)
  mutable_field : bool;  (** Whether the OCaml field/instance variable is [mutable]. *)
  doc : string option;  (** Optional documentation mapped to/from JSON [description] and [(** ... *)]. *)
}

(** Complete specification of a named OCaml record or class UDT. *)
type udt = {
  ocaml_type_name : string;  (** Valid lowercase OCaml type/class name. *)
  json_title : string;  (** Original schema title or root JSON name. *)
  flavor : udt_flavor;  (** Target syntactic flavor ([Record] or [Class]). *)
  fields : field list;  (** Ordered list of fields/properties. *)
  doc : string option;  (** Optional top-level UDT documentation. *)
}

(** Self-contained collection of UDT definitions with a designated root UDT name. *)
type schema_bundle = {
  root : string;  (** [ocaml_type_name] of the primary root UDT. *)
  definitions : udt list;  (** Topologically ordered list of all UDTs (including [root]). *)
}

(** Wraps [t] in [T_option] unless it is already [T_option _].
    @param t Type to make optional.
    @return [T_option t] or [t] if already optional. *)
let wrap_option t =
  match t with T_option _ -> t | other -> T_option other

(** Unwraps one outer [T_option] layer if present.
    @param t Type to unwrap.
    @return Inner type when [t] is [T_option inner], else [t]. *)
let unwrap_option t =
  match t with T_option inner -> inner | other -> other

(** Checks structural equality of two [typ] values.
    @param a First type.
    @param b Second type.
    @return [true] when structurally identical. *)
let rec equal_typ a b =
  match (a, b) with
  | T_bool, T_bool
  | T_int, T_int
  | T_float, T_float
  | T_string, T_string
  | T_any_json, T_any_json ->
      true
  | T_option x, T_option y -> equal_typ x y
  | T_list x, T_list y -> equal_typ x y
  | T_ref x, T_ref y -> String.equal x y
  | _, _ -> false

(** Checks structural equality of two [udt_flavor] values.
    @param a First flavor.
    @param b Second flavor.
    @return [true] when equal. *)
let equal_flavor a b =
  match (a, b) with Record, Record | Class, Class -> true | _, _ -> false

(** Checks structural equality of two [field] values.
    @param a First field.
    @param b Second field.
    @return [true] when all fields and metadata match. *)
let equal_field a b =
  String.equal a.ocaml_name b.ocaml_name
  && String.equal a.json_name b.json_name
  && equal_typ a.field_type b.field_type
  && Bool.equal a.required b.required
  && Bool.equal a.mutable_field b.mutable_field
  && Option.equal String.equal a.doc b.doc

(** Checks structural equality of two [udt] definitions.
    @param a First UDT.
    @param b Second UDT.
    @return [true] when name, title, flavor, fields, and doc match. *)
let equal_udt a b =
  String.equal a.ocaml_type_name b.ocaml_type_name
  && String.equal a.json_title b.json_title
  && equal_flavor a.flavor b.flavor
  && List.equal equal_field a.fields b.fields
  && Option.equal String.equal a.doc b.doc

(** Renders a [typ] to its OCaml type syntax string.
    @param json_type_ref OCaml type name to use for [T_any_json] (defaults to ["json"]).
    @param t Type to render.
    @return Valid OCaml type expression string. *)
let rec typ_to_ocaml_string ?(json_type_ref = "json") t =
  match t with
  | T_bool -> "bool"
  | T_int -> "int"
  | T_float -> "float"
  | T_string -> "string"
  | T_any_json -> json_type_ref
  | T_ref name -> name
  | T_option inner ->
      let s = typ_to_ocaml_string ~json_type_ref inner in
      (match inner with T_option _ -> "(" ^ s ^ ") option" | _ -> s ^ " option")
  | T_list inner ->
      let s = typ_to_ocaml_string ~json_type_ref inner in
      (match inner with T_option _ -> "(" ^ s ^ ") list" | _ -> s ^ " list")

(** Pretty-prints a [typ] to a [Format.formatter].
    @param fmt Destination formatter.
    @param t Type to print.
    @return Unit. *)
let pp_typ fmt t = Format.pp_print_string fmt (typ_to_ocaml_string t)

(** Collects distinct referenced UDT names inside [t] in encounter order.
    @param t Type expression to inspect.
    @return Ordered list of [T_ref] target names. *)
let rec referenced_udts t =
  match t with
  | T_bool | T_int | T_float | T_string | T_any_json -> []
  | T_option inner | T_list inner -> referenced_udts inner
  | T_ref name -> [ name ]

(** Collects all distinct UDT names referenced across all fields of [u].
    @param u UDT definition to inspect.
    @return Ordered list of referenced UDT names. *)
let udt_deps u =
  List.fold_left
    (fun acc f ->
      List.fold_left
        (fun a dep ->
          if List.exists (String.equal dep) a then a else dep :: a)
        acc
        (referenced_udts f.field_type))
    [] u.fields
  |> List.rev

(** Topologically sorts UDT definitions so dependencies precede dependents (breaking cycles deterministically).
    @param udts Unordered or discovery-ordered UDT list.
    @return Topologically ordered UDT list. *)
let sort_definitions udts =
  let find_udt name =
    List.find_opt (fun u -> String.equal u.ocaml_type_name name) udts
  in
  let visited = ref [] in
  let ordered_rev = ref [] in
  let rec visit u =
    if not (List.exists (String.equal u.ocaml_type_name) !visited) then (
      visited := u.ocaml_type_name :: !visited;
      List.iter
        (fun dep_name ->
          match find_udt dep_name with
          | Some dep_u -> visit dep_u
          | None -> ())
        (udt_deps u);
      ordered_rev := u :: !ordered_rev)
  in
  List.iter visit udts;
  List.rev !ordered_rev

(** Checks whether any UDT in [udts] participates in a self- or mutual-recursion cycle.
    @param udts List of UDT definitions.
    @return [true] if a recursive reference cycle exists among [udts]. *)
let has_cycle udts =
  let find_udt name =
    List.find_opt (fun u -> String.equal u.ocaml_type_name name) udts
  in
  let perm = ref [] in
  let temp = ref [] in
  let cycle_found = ref false in
  let rec dfs u =
    let name = u.ocaml_type_name in
    if List.exists (String.equal name) !temp then cycle_found := true
    else if not (List.exists (String.equal name) !perm) then (
      temp := name :: !temp;
      List.iter
        (fun dep_name ->
          match find_udt dep_name with Some du -> dfs du | None -> ())
        (udt_deps u);
      temp := List.filter (fun x -> not (String.equal x name)) !temp;
      perm := name :: !perm)
  in
  List.iter dfs udts;
  !cycle_found
