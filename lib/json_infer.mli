(** Sample JSON value type inference, canonical sample emission, and auto-dispatch input parsing. *)

(** Dispatch mode determining how an input [Json.t] document is interpreted. *)
type input_mode =
  | Auto  (** Automatically detect JSON Schema vs Sample JSON via [Json_schema.is_json_schema]. *)
  | Schema  (** Strictly interpret input as a JSON Schema document. *)
  | Sample  (** Strictly interpret input as an example Sample JSON payload. *)

(** Infers a [Schema_ir.schema_bundle] from a Sample JSON object (or non-empty array of objects).
    @param root_name Root UDT identifier name (defaults to ["root"]).
    @param flavor Target UDT syntactic flavor ([Record] by default).
    @param json Parsed Sample JSON value.
    @return [Ok bundle] or [Error Inference_error] if the root cannot represent a UDT. *)
val infer :
  ?root_name:string ->
  ?flavor:Schema_ir.udt_flavor ->
  Json.t ->
  (Schema_ir.schema_bundle, Error.t) result

(** Emits a deterministic canonical Sample JSON object from a [Schema_ir.schema_bundle].
    @param bundle Source UDT schema bundle.
    @return Canonical example [Json.t] object conforming to [bundle]. *)
val emit_sample : Schema_ir.schema_bundle -> Json.t

(** Parses a JSON document in [Auto], [Schema], or [Sample] mode into a [Schema_ir.schema_bundle].
    @param mode Input interpretation mode (defaults to [Auto]).
    @param root_name Default root UDT name (defaults to ["root"]).
    @param flavor Target UDT syntactic flavor (defaults to [Record]).
    @param json Parsed JSON AST.
    @return [Ok bundle] or [Error err]. *)
val parse_json_input :
  ?mode:input_mode ->
  ?root_name:string ->
  ?flavor:Schema_ir.udt_flavor ->
  Json.t ->
  (Schema_ir.schema_bundle, Error.t) result
