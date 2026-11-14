(** Capability 0: Emits idiomatic OCaml 5.5 Record and Class declarations from JSON Schema or Sample JSON. *)

(** Code generation configuration controlling target UDT syntax and formatting. *)
type options = {
  flavor : Schema_ir.udt_flavor;  (** Whether to emit OCaml [Record]s or [Class]es. *)
  root_name : string;  (** Default name for the root UDT when untitled (defaults to ["root"]). *)
  indent : int;  (** Number of spaces per indentation level (defaults to [2]). *)
  emit_docstrings : bool;  (** Whether to emit [odoc]-compliant [(** ... *)] docstrings on all items. *)
  json_type_ref : string;  (** OCaml type expression used for dynamic [T_any_json] fields (defaults to ["Json_runtime.json"]). *)
}

(** Default code-generation options ([Record], [root_name = "root"], [indent = 2], [emit_docstrings = true], [json_type_ref = "Json_runtime.json"]). *)
val default_options : options

(** Emits OCaml 5.5 [.ml] UDT declarations for a resolved [Schema_ir.schema_bundle].
    @param options Optional emitter configuration (defaults to [default_options]).
    @param bundle Resolved UDT schema bundle.
    @return Formatted OCaml 5.5 [.ml] declaration snippet. *)
val emit_ml : ?options:options -> Schema_ir.schema_bundle -> string

(** Emits companion OCaml 5.5 [.mli] UDT interface declarations for a [Schema_ir.schema_bundle].
    @param options Optional emitter configuration (defaults to [default_options]).
    @param bundle Resolved UDT schema bundle.
    @return Formatted OCaml 5.5 [.mli] interface snippet. *)
val emit_mli : ?options:options -> Schema_ir.schema_bundle -> string

(** Parses raw JSON text (auto-detecting Schema vs Sample unless [mode] is given) and emits OCaml 5.5 UDT [.ml] code.
    @param mode Optional input dispatch mode (defaults to [Json_infer.Auto]).
    @param options Optional emitter configuration (defaults to [default_options]).
    @param json_str Raw JSON Schema or Sample JSON text.
    @return [Ok ocaml_ml_code] or [Error err]. *)
val of_json_string :
  ?mode:Json_infer.input_mode ->
  ?options:options ->
  string ->
  (string, Error.t) result
