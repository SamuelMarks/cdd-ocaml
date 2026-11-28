(** Capability 2: Generates zero-dependency strongly-typed JSON <-> UDT codec subroutines for Records and Classes. *)

(** Configuration options for codec code generation. *)
type options = {
  standalone : bool;  (** When [true], prepends [Codec_runtime.emit_ml]/[emit_mli] so generated code has zero external dependencies. *)
  emit_docstrings : bool;  (** Whether to attach [odoc]-compliant [@param]/[@return] docstrings to every generated subroutine. *)
  runtime_module : string;  (** Module path providing [json], [decode_error], and decoder helpers (defaults to ["Json_runtime"]). *)
}

(** Default codec options ([standalone = false], [emit_docstrings = true], [runtime_module = "Json_runtime"]). *)
val default_options : options

(** Emits a single [.ml] codec subroutine binding ([to_json], [of_json], [to_json_string], or [of_json_string]) for [udt].
    @param options Optional codec configuration (defaults to [default_options]).
    @param include_doc Whether to prepend a docstring before [lead_kw] (set [false] when preserving existing CST leading trivia).
    @param is_rec Whether to include [rec] after [let].
    @param lead_kw Leading keyword (["let"] or ["and"]).
    @param udt UDT specification.
    @param role Specific codec subroutine role to emit.
    @return Formatted OCaml 5.5 function definition snippet. *)
val emit_single_binding :
  ?options:options ->
  include_doc:bool ->
  is_rec:bool ->
  lead_kw:string ->
  Schema_ir.udt ->
  Cst.codec_role ->
  string

(** Emits a single [.mli] codec [val] signature item for [udt] and [role].
    @param options Optional codec configuration (defaults to [default_options]).
    @param include_doc Whether to prepend a docstring before [val].
    @param udt UDT specification.
    @param role Specific codec subroutine role to emit.
    @return Formatted OCaml 5.5 [val] signature snippet. *)
val emit_single_sig :
  ?options:options ->
  include_doc:bool ->
  Schema_ir.udt ->
  Cst.codec_role ->
  string

(** Emits all [.ml] codec subroutines (and optional [Json_runtime]) for a [Schema_ir.schema_bundle].
    @param options Optional codec configuration (defaults to [default_options]).
    @param bundle UDT schema bundle.
    @return Formatted OCaml 5.5 [.ml] codec definitions. *)
val emit_codecs_ml : ?options:options -> Schema_ir.schema_bundle -> string

(** Emits all [.mli] codec signatures (and optional [Json_runtime] sig) for a [Schema_ir.schema_bundle].
    @param options Optional codec configuration (defaults to [default_options]).
    @param bundle UDT schema bundle.
    @return Formatted OCaml 5.5 [.mli] codec signatures. *)
val emit_codecs_mli : ?options:options -> Schema_ir.schema_bundle -> string

(** Parses existing OCaml UDT source code and emits [.ml] or [.mli] codec subroutines for its UDT(s).
    @param is_mli When [true], emits [.mli] [val] signature items instead of [.ml] [let] bindings (defaults to [false]).
    @param target_name Optional target root UDT name.
    @param options Optional codec configuration (defaults to [default_options]).
    @param ocaml_source Existing OCaml [.ml] or [.mli] source containing Record/Class definitions.
    @return [Ok codecs_code] or [Error err]. *)
val from_ocaml_source :
  ?is_mli:bool ->
  ?target_name:string ->
  ?options:options ->
  string ->
  (string, Error.t) result
