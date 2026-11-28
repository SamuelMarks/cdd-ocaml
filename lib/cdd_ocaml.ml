(** Public OCaml 5.5 SDK facade for [cdd-ocaml]: bidirectional JSON Schema / Sample JSON <-> OCaml Record & Class conversion, zero-dependency JSON codecs, and surgical trivia-preserving source synchronization. *)

(** Source byte-offset and line/column span tracking. *)
module Span = Span

(** Unified strongly-typed error type across all SDK and CLI operations. *)
module Error = Error

(** Total monadic and applicative [Result] combinators over [Error.t]. *)
module Result_syntax = Result_syntax

(** Identifier snake_case conversion, OCaml 5.5 keyword escaping, and field deduplication. *)
module Naming = Naming

(** Zero-dependency RFC 8259 JSON AST, parser, serializer, and typed lookup helpers. *)
module Json = Json

(** Canonical intermediate representation (IR) for UDT schemas and fields. *)
module Schema_ir = Schema_ir

(** JSON Schema (Draft 2020-12 / Draft-07) parser and emitter. *)
module Json_schema = Json_schema

(** Sample JSON type inference, canonical sample emission, and auto-dispatch input parser. *)
module Json_infer = Json_infer

(** Lossless whitespace, newline, comment, docstring, and directive trivia representation. *)
module Trivia = Trivia

(** Full-fidelity OCaml 5.5 lexical token representation with attached trivia. *)
module Token = Token

(** Lossless OCaml 5.5 lexer reconstructing exact source text byte-for-byte. *)
module Lexer = Lexer

(** Lossless Concrete Syntax Tree (CST) nodes for Records, Classes, Codecs, and Modules. *)
module Cst = Cst

(** Lossless OCaml 5.5 CST parser. *)
module Cst_parser = Cst_parser

(** Lossless OCaml 5.5 CST printer. *)
module Cst_printer = Cst_printer

(** Capability 0: JSON Schema / Sample JSON -> OCaml 5.5 Record & Class generator. *)
module Json_to_udt = Json_to_udt

(** Capability 1: OCaml 5.5 Record & Class -> JSON Schema / Sample JSON extractor. *)
module Udt_to_json = Udt_to_json

(** Embeddable zero-dependency [Json_runtime] module emitter. *)
module Codec_runtime = Codec_runtime

(** Capability 2: Strongly-typed JSON <-> UDT codec subroutine generator. *)
module Codec_gen = Codec_gen

(** Capability 3: Surgical trivia-preserving in-place UDT and codec synchronizer. *)
module Patcher = Patcher

(** Current semantic version string of [cdd-ocaml]. *)
let version = "0.1.0"

(** Target JSON output format when converting OCaml UDTs to JSON. *)
type json_output_format =
  | Schema_format  (** Emit JSON Schema Draft 2020-12. *)
  | Sample_format  (** Emit canonical Sample JSON payload. *)

(** Converts a JSON Schema or Sample JSON document into OCaml 5.5 Record or Class declarations (optionally including codec subroutines and standalone runtime).
    @param is_mli When [true], emits [.mli] interface declarations and [val] signatures instead of [.ml] implementations (defaults to [false]).
    @param mode Optional input mode ([Auto], [Schema], or [Sample]; defaults to [Auto]).
    @param flavor Optional target UDT flavor ([Record] by default).
    @param root_name Optional root UDT name when untitled (defaults to ["root"]).
    @param with_codecs When [true], emits [<udt>_to_json]/[<udt>_of_json] subroutines (defaults to [false]).
    @param standalone When [true] and [with_codecs = true], prepends [Json_runtime] (defaults to [false]).
    @param json_source Raw JSON Schema or Sample JSON input string.
    @return [Ok ocaml_code] or [Error err]. *)
let json_to_ocaml ?(is_mli = false) ?(mode = Json_infer.Auto)
    ?(flavor = Schema_ir.Record) ?(root_name = "root") ?(with_codecs = false)
    ?(standalone = false) json_source =
  let open Result_syntax in
  let* json = Json.parse json_source in
  let+ bundle =
    Json_infer.parse_json_input ~mode ~root_name ~flavor json
  in
  let udt_opts = { Json_to_udt.default_options with flavor; root_name } in
  let udt_code =
    if is_mli then Json_to_udt.emit_mli ~options:udt_opts bundle
    else Json_to_udt.emit_ml ~options:udt_opts bundle
  in
  if not with_codecs then udt_code
  else
    let rt_prefix =
      if standalone then
        (if is_mli then Codec_runtime.emit_mli () else Codec_runtime.emit_ml ())
        ^ "\x0a"
      else ""
    in
    let c_opts = { Codec_gen.default_options with standalone = false } in
    let codec_code =
      if is_mli then Codec_gen.emit_codecs_mli ~options:c_opts bundle
      else Codec_gen.emit_codecs_ml ~options:c_opts bundle
    in
    rt_prefix ^ udt_code ^ "\x0a" ^ codec_code

(** Converts OCaml 5.5 Record or Class declarations into either Draft 2020-12 JSON Schema or Sample JSON.
    @param format Output format ([Schema_format] by default).
    @param target_name Optional root UDT name to extract.
    @param pretty Whether to indent emitted JSON (defaults to [true]).
    @param ocaml_source Raw OCaml [.ml] or [.mli] source string.
    @return [Ok json_text] or [Error err]. *)
let ocaml_to_json ?(format = Schema_format) ?target_name ?(pretty = true)
    ocaml_source =
  match format with
  | Schema_format -> Udt_to_json.to_json_schema ?target_name ~pretty ocaml_source
  | Sample_format -> Udt_to_json.to_sample_json ?target_name ~pretty ocaml_source

(** Generates JSON <-> UDT codec subroutines from existing OCaml 5.5 Record or Class source code.
    @param is_mli When [true], emits [.mli] [val] signature items instead of [.ml] [let] bindings (defaults to [false]).
    @param target_name Optional target root UDT name.
    @param standalone Whether to prepend the zero-dependency [Json_runtime] module (defaults to [false]).
    @param ocaml_source Existing OCaml [.ml] or [.mli] source string.
    @return [Ok codecs_code] or [Error err]. *)
let generate_codecs ?(is_mli = false) ?target_name ?(standalone = false)
    ocaml_source =
  Codec_gen.from_ocaml_source ~is_mli ?target_name
    ~options:{ Codec_gen.default_options with standalone }
    ocaml_source

(** Surgically synchronizes existing OCaml 5.5 source code in place against a JSON Schema or Sample JSON document while preserving 100% of comments, docstrings, and formatting trivia.
    @param is_mli Optional [.mli] interface mode override ([None] auto-detects from signature constructs).
    @param mode Optional JSON input mode (defaults to [Auto]).
    @param flavor Optional UDT flavor override for newly created UDTs.
    @param target_name Optional target UDT name.
    @param sync_codecs Whether to synchronize/append [<udt>_to_json]/[<udt>_of_json] subroutines (defaults to [true]).
    @param standalone Whether to ensure [Json_runtime] is present when [sync_codecs = true] (defaults to [false]).
    @param json_source Raw JSON Schema or Sample JSON input string.
    @param ocaml_source Existing OCaml [.ml] or [.mli] source string.
    @return [Ok synchronized_ocaml_source] or [Error err]. *)
let sync_ocaml ?is_mli ?(mode = Json_infer.Auto) ?flavor ?target_name
    ?(sync_codecs = true) ?(standalone = false) ~json_source ocaml_source =
  let opts =
    {
      Patcher.default_options with
      is_mli;
      mode;
      flavor;
      target_name;
      sync_codecs;
      standalone;
    }
  in
  Patcher.sync ~options:opts ~json_source ocaml_source
