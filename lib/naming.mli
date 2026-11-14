(** Identifier normalization, snake_case conversion, and OCaml 5.5 reserved-keyword sanitization. *)

(** Checks whether a raw identifier exactly matches an OCaml 5.5 reserved keyword.
    @param ident Candidate lowercase or operator identifier string.
    @return [true] when [ident] is an OCaml 5.5 reserved word. *)
val is_ocaml_keyword : string -> bool

(** Converts an arbitrary JSON property or schema title into a normalized [snake_case] stem.
    @param raw Arbitrary JSON key or title (e.g., ["firstName"], ["HTTPResponseCode"], ["$id"], ["0abc"]).
    @return Non-empty lowercase [snake_case] identifier stem (prior to keyword escaping). *)
val to_snake_case : string -> string

(** Converts a raw JSON property or type name into a valid OCaml 5.5 value/field/type/class identifier.
    @param raw Raw JSON key or UDT name.
    @return Valid OCaml lowercase identifier with trailing ['_'] appended if [to_snake_case raw] is a keyword. *)
val sanitize_ocaml_ident : string -> string

(** Converts a raw UDT name into an idiomatic OCaml module identifier ([Upper_snake] / [Capitalized]).
    @param raw Raw JSON title or UDT name.
    @return Valid capitalized OCaml module name. *)
val sanitize_module_name : string -> string

(** Deduplicates candidate OCaml field names while preserving exact original JSON keys.
    @param json_keys Ordered list of raw JSON property names within a single object/UDT.
    @return Ordered list of pairs [(ocaml_ident, json_key)] guaranteed to have pairwise-distinct [ocaml_ident]s. *)
val deduplicate_field_names : string list -> (string * string) list
