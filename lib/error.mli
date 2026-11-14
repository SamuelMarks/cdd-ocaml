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
      reason : string;  (** Reason sample UDT inference could not proceed. *)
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
val make : ?span:Span.t -> kind -> t

(** Checks structural equality of two [kind] values.
    @param a First error kind.
    @param b Second error kind.
    @return [true] when both variants and payloads match. *)
val equal_kind : kind -> kind -> bool

(** Checks structural equality of two [t] errors.
    @param a First error.
    @param b Second error.
    @return [true] when [kind] and [span] are equal. *)
val equal : t -> t -> bool

(** Formats an error [kind] without span prefix.
    @param k Error kind to describe.
    @return Human-readable description of [k]. *)
val kind_to_string : kind -> string

(** Formats a structured error into a deterministic diagnostic string.
    @param err Error value to format.
    @return Formatted diagnostic including [span] prefix when available. *)
val to_string : t -> string

(** Pretty-prints a structured error to a [Format.formatter].
    @param fmt Destination formatter.
    @param err Error value to print.
    @return Unit. *)
val pp : Format.formatter -> t -> unit
