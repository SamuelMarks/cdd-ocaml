(** Unified strongly-typed error sum type across all [Cdd_ocaml] SDK and CLI subsystems. *)

(** Concrete domain error classifications without exceptions or untyped strings. *)
type kind =
  | Json_lex_error of {
      message : string;  (** Lexical failure reason while scanning JSON text. *)
    }  (** Malformed JSON token or escape sequence. *)
  | Json_parse_error of {
      expected : string;  (** Expected JSON grammar construct. *)
      found : string;  (** Actual token or EOF encountered. *)
    }  (** Syntactic error while parsing RFC 8259 JSON. *)
  | Schema_validation_error of {
      pointer : string;  (** JSON Pointer path within the JSON Schema document. *)
      reason : string;  (** Explanation of the invalid or unsupported schema construct. *)
    }  (** Invalid or unresolvable JSON Schema (Draft 2020-12 / Draft-07) definition. *)
  | Inference_error of {
      pointer : string;  (** JSON Pointer path within the sample JSON payload. *)
      reason : string;  (** Reason sample JSON schema inference could not proceed. *)
    }  (** Top-level or structural failure during sample JSON schema inference. *)
  | Ocaml_lex_error of {
      reason : string;  (** Reason OCaml tokenization failed (e.g., unclosed comment/string). *)
    }  (** Lexical error in OCaml source input. *)
  | Ocaml_parse_error of {
      expected : string;  (** Expected OCaml CST grammar token or construct. *)
      found : string;  (** Actual OCaml token encountered. *)
    }  (** Syntactic error while constructing the lossless OCaml CST. *)
  | Unsupported_udt_construct of {
      construct : string;  (** Description of the unsupported OCaml type/class construct. *)
      hint : string;  (** Actionable remediation hint for the user. *)
    }  (** Encountered an OCaml type expression outside the supported JSON-mappable subset. *)
  | Udt_not_found of {
      target_name : string;  (** Requested OCaml record or class identifier. *)
    }  (** Target UDT name was not found in the supplied OCaml source. *)
  | Duplicate_field of {
      udt_name : string;  (** Enclosing UDT name. *)
      field_name : string;  (** Conflicting field name. *)
    }  (** Duplicate JSON or OCaml field detected within a single UDT. *)
  | Cli_usage_error of {
      message : string;  (** Explanation of the invalid CLI flag or subcommand. *)
    }  (** Invalid command-line invocation. *)
  | Drift_detected of {
      path : string;  (** Path to the OCaml file whose UDT/codecs are out of sync with JSON. *)
    }  (** Non-zero check failure when running [sync --check] on out-of-date source. *)
  | File_io_error of {
      path : string;  (** Target file path or stream label. *)
      detail : string;  (** Operating-system error detail. *)
    }  (** Filesystem or stdio read/write failure. *)

(** Structured diagnostic pairing an error [kind] with an optional source [Span.t]. *)
type t = {
  kind : kind;  (** Domain-specific error payload. *)
  span : Span.t option;  (** Optional byte/line/column location in input text. *)
}

(** Constructs an error with an optional [Span.t].
    @param span Optional source span where the error originated.
    @param kind Concrete error classification.
    @return Constructed [t] value. *)
let make ?span kind = { kind; span }

(** Checks structural equality of two [kind] values.
    @param a First error kind.
    @param b Second error kind.
    @return [true] when both variants and payloads match. *)
let equal_kind a b =
  match (a, b) with
  | Json_lex_error x, Json_lex_error y -> String.equal x.message y.message
  | Json_parse_error x, Json_parse_error y ->
      String.equal x.expected y.expected && String.equal x.found y.found
  | Schema_validation_error x, Schema_validation_error y ->
      String.equal x.pointer y.pointer && String.equal x.reason y.reason
  | Inference_error x, Inference_error y ->
      String.equal x.pointer y.pointer && String.equal x.reason y.reason
  | Ocaml_lex_error x, Ocaml_lex_error y -> String.equal x.reason y.reason
  | Ocaml_parse_error x, Ocaml_parse_error y ->
      String.equal x.expected y.expected && String.equal x.found y.found
  | Unsupported_udt_construct x, Unsupported_udt_construct y ->
      String.equal x.construct y.construct && String.equal x.hint y.hint
  | Udt_not_found x, Udt_not_found y ->
      String.equal x.target_name y.target_name
  | Duplicate_field x, Duplicate_field y ->
      String.equal x.udt_name y.udt_name
      && String.equal x.field_name y.field_name
  | Cli_usage_error x, Cli_usage_error y -> String.equal x.message y.message
  | Drift_detected x, Drift_detected y -> String.equal x.path y.path
  | File_io_error x, File_io_error y ->
      String.equal x.path y.path && String.equal x.detail y.detail
  | _, _ -> false

(** Checks structural equality of two [t] errors.
    @param a First error.
    @param b Second error.
    @return [true] when [kind] and [span] are equal. *)
let equal a b =
  equal_kind a.kind b.kind && Option.equal Span.equal a.span b.span

(** Formats an error [kind] without span prefix.
    @param k Error kind to describe.
    @return Human-readable description of [k]. *)
let kind_to_string k =
  match k with
  | Json_lex_error { message } -> Printf.sprintf "JSON lex error: %s" message
  | Json_parse_error { expected; found } ->
      Printf.sprintf "JSON parse error: expected %s, found %s" expected found
  | Schema_validation_error { pointer; reason } ->
      Printf.sprintf "JSON Schema error at '%s': %s" pointer reason
  | Inference_error { pointer; reason } ->
      Printf.sprintf "JSON inference error at '%s': %s" pointer reason
  | Ocaml_lex_error { reason } -> Printf.sprintf "OCaml lex error: %s" reason
  | Ocaml_parse_error { expected; found } ->
      Printf.sprintf "OCaml parse error: expected %s, found %s" expected found
  | Unsupported_udt_construct { construct; hint } ->
      Printf.sprintf "Unsupported OCaml UDT construct (%s): %s" construct hint
  | Udt_not_found { target_name } ->
      Printf.sprintf "Target UDT '%s' was not found" target_name
  | Duplicate_field { udt_name; field_name } ->
      Printf.sprintf "Duplicate field '%s' in UDT '%s'" field_name udt_name
  | Cli_usage_error { message } -> Printf.sprintf "CLI usage error: %s" message
  | Drift_detected { path } ->
      Printf.sprintf "Out-of-sync drift detected in '%s'" path
  | File_io_error { path; detail } ->
      Printf.sprintf "File I/O error on '%s': %s" path detail

(** Formats a structured error into a deterministic diagnostic string.
    @param err Error value to format.
    @return Formatted diagnostic including [span] prefix when available. *)
let to_string err =
  match err.span with
  | None -> kind_to_string err.kind
  | Some sp -> Printf.sprintf "%s: %s" (Span.to_string sp) (kind_to_string err.kind)

(** Pretty-prints a structured error to a [Format.formatter].
    @param fmt Destination formatter.
    @param err Error value to print.
    @return Unit. *)
let pp fmt err = Format.pp_print_string fmt (to_string err)
