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
val wrap_option : typ -> typ

(** Unwraps one outer [T_option] layer if present.
    @param t Type to unwrap.
    @return Inner type when [t] is [T_option inner], else [t]. *)
val unwrap_option : typ -> typ

(** Checks structural equality of two [typ] values.
    @param a First type.
    @param b Second type.
    @return [true] when structurally identical. *)
val equal_typ : typ -> typ -> bool

(** Checks structural equality of two [udt_flavor] values.
    @param a First flavor.
    @param b Second flavor.
    @return [true] when equal. *)
val equal_flavor : udt_flavor -> udt_flavor -> bool

(** Checks structural equality of two [field] values.
    @param a First field.
    @param b Second field.
    @return [true] when all fields and metadata match. *)
val equal_field : field -> field -> bool

(** Checks structural equality of two [udt] definitions.
    @param a First UDT.
    @param b Second UDT.
    @return [true] when name, title, flavor, fields, and doc match. *)
val equal_udt : udt -> udt -> bool

(** Renders a [typ] to its OCaml type syntax string.
    @param json_type_ref OCaml type name to use for [T_any_json] (defaults to ["json"]).
    @param t Type to render.
    @return Valid OCaml type expression string. *)
val typ_to_ocaml_string : ?json_type_ref:string -> typ -> string

(** Pretty-prints a [typ] to a [Format.formatter].
    @param fmt Destination formatter.
    @param t Type to print.
    @return Unit. *)
val pp_typ : Format.formatter -> typ -> unit

(** Collects distinct referenced UDT names inside [t] in encounter order.
    @param t Type expression to inspect.
    @return Ordered list of [T_ref] target names. *)
val referenced_udts : typ -> string list

(** Topologically sorts UDT definitions so dependencies precede dependents (breaking cycles deterministically).
    @param udts Unordered or discovery-ordered UDT list.
    @return Topologically ordered UDT list. *)
val sort_definitions : udt list -> udt list

(** Checks whether any UDT in [udts] participates in a self- or mutual-recursion cycle.
    @param udts List of UDT definitions.
    @return [true] if a recursive reference cycle exists among [udts]. *)
val has_cycle : udt list -> bool
