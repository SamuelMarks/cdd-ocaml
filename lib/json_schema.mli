(** JSON Schema (Draft 2020-12 and Draft-07) parser and emitter backed by [Schema_ir]. *)

(** Heuristically detects whether a parsed [Json.t] document represents a JSON Schema rather than sample data.
    @param json Root JSON value to inspect.
    @return [true] when [json] exhibits JSON Schema keywords ([$schema], [$ref], [$defs], or [type] with schema facets). *)
val is_json_schema : Json.t -> bool

(** Parses a JSON Schema document into a topologically ordered [Schema_ir.schema_bundle].
    @param root_name Default UDT name when the root schema omits ["title"] (defaults to ["root"]).
    @param flavor Target UDT syntactic flavor ([Record] by default).
    @param json Parsed JSON Schema object.
    @return [Ok bundle] or [Error Schema_validation_error]. *)
val of_json :
  ?root_name:string ->
  ?flavor:Schema_ir.udt_flavor ->
  Json.t ->
  (Schema_ir.schema_bundle, Error.t) result

(** Emits a canonical JSON Schema (Draft 2020-12) [Json.t] from a [Schema_ir.schema_bundle].
    @param bundle Source UDT schema bundle.
    @return Valid Draft 2020-12 JSON Schema AST. *)
val to_json : Schema_ir.schema_bundle -> Json.t
