(** Capability 1: Extracts [Schema_ir] definitions from OCaml 5.5 Record and Class CSTs and emits JSON Schema or Sample JSON. *)

(** Converts a [Cst.type_expr] node into its canonical [Schema_ir.typ] representation.
    @param te Parsed OCaml CST type expression.
    @return [Ok ir_typ] or [Error Unsupported_udt_construct] for unmappable types (tuples, arrows, GADTs). *)
val cst_type_to_ir : Cst.type_expr -> (Schema_ir.typ, Error.t) result

(** Extracts a topologically ordered [Schema_ir.schema_bundle] from a parsed OCaml [Cst.source_file].
    @param target_name Optional explicit UDT name to select as [bundle.root] (defaults to the last UDT in file order).
    @param file Lossless parsed OCaml CST.
    @return [Ok bundle] or [Error (Udt_not_found | Unsupported_udt_construct | Duplicate_field)]. *)
val extract_schema :
  ?target_name:string -> Cst.source_file -> (Schema_ir.schema_bundle, Error.t) result

(** Parses OCaml 5.5 source code and emits a Draft 2020-12 JSON Schema string.
    @param target_name Optional explicit root UDT name.
    @param pretty Whether to indent the emitted JSON (defaults to [true]).
    @param ocaml_source Raw OCaml [.ml] or [.mli] source string.
    @return [Ok json_schema_string] or [Error err]. *)
val to_json_schema :
  ?target_name:string -> ?pretty:bool -> string -> (string, Error.t) result

(** Parses OCaml 5.5 source code and emits a canonical Sample JSON string.
    @param target_name Optional explicit root UDT name.
    @param pretty Whether to indent the emitted JSON (defaults to [true]).
    @param ocaml_source Raw OCaml [.ml] or [.mli] source string.
    @return [Ok sample_json_string] or [Error err]. *)
val to_sample_json :
  ?target_name:string -> ?pretty:bool -> string -> (string, Error.t) result
