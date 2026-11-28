(** Capability 3: Lossless trivia-preserving surgical in-place synchronizer for OCaml 5.5 Records, Classes, and JSON Codecs. *)

(** Detected formatting conventions of an existing OCaml UDT in a source file. *)
type udt_style = {
  indent : string;  (** Indentation string preceding record/class members (2 spaces, 4 spaces, or tab). *)
  newline : string;  (** Line-ending sequence ([LF] or [CRLF]). *)
  colon_prefix : string;  (** Horizontal spacing immediately before [:] (e.g., [" "] or [""]). *)
  colon_suffix : string;  (** Horizontal spacing immediately after [:] (e.g., [" "]). *)
  trailing_semi : bool;  (** Whether the final field of a record uses a trailing semicolon [;]. *)
}

(** Configuration options for [sync] and [sync_cst]. *)
type options = {
  is_mli : bool option;  (** Optional [.mli] interface mode override ([None] auto-detects from signature constructs in the CST). *)
  flavor : Schema_ir.udt_flavor option;  (** Optional flavor override when appending new UDTs ([None] preserves existing UDT flavor or defaults to [Record]). *)
  mode : Json_infer.input_mode;  (** JSON input mode ([Auto], [Schema], or [Sample]). *)
  target_name : string option;  (** Optional target root UDT name ([None] uses schema title or existing root UDT). *)
  sync_codecs : bool;  (** When [true], updates existing [<udt>_to_json]/[<udt>_of_json] subroutines preserving trivia above/below (and appends missing codecs). *)
  standalone : bool;  (** When [true] and [sync_codecs = true], ensures [module Json_runtime] is present. *)
  json_type_ref : string;  (** OCaml type expression used for dynamic [T_any_json] fields (defaults to ["Json_runtime.json"]). *)
}

(** Default synchronization options ([is_mli = None], [flavor = None], [mode = Auto], [target_name = None], [sync_codecs = true], [standalone = false], [json_type_ref = "Json_runtime.json"]). *)
val default_options : options

(** Detects the indentation, newline, colon spacing, and trailing-semicolon style of a Record CST declaration.
    @param default_newline Fallback newline sequence detected from the enclosing file.
    @param td Record [Cst.type_decl] node to inspect.
    @return Detected [udt_style]. *)
val detect_record_style : default_newline:string -> Cst.type_decl -> udt_style

(** Detects the indentation and newline style of a Class CST declaration.
    @param default_newline Fallback newline sequence detected from the enclosing file.
    @param cd Class [Cst.class_decl] node to inspect.
    @return Detected [udt_style]. *)
val detect_class_style : default_newline:string -> Cst.class_decl -> udt_style

(** Surgically synchronizes a parsed [Cst.source_file] against a resolved [Schema_ir.schema_bundle].
    @param options Optional synchronizer configuration.
    @param bundle Desired target UDT schema bundle.
    @param cst Original lossless OCaml CST.
    @return Updated lossless [Cst.source_file] preserving all comments, docstrings, whitespace, and unrelated code. *)
val sync_cst :
  ?options:options ->
  Schema_ir.schema_bundle ->
  Cst.source_file ->
  (Cst.source_file, Error.t) result

(** Synchronizes an OCaml 5.5 [.ml] (or [.mli]) source string in place against a JSON Schema or Sample JSON string.
    @param options Optional synchronizer configuration.
    @param json_source Raw JSON Schema or Sample JSON document string.
    @param ocaml_source Existing OCaml source string (may be empty when bootstrapping a new file).
    @return [Ok updated_ocaml_source] (idempotent on repeated runs) or [Error err]. *)
val sync :
  ?options:options ->
  json_source:string ->
  string ->
  (string, Error.t) result
