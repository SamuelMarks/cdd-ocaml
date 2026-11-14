(** Zero-dependency RFC 8259 JSON abstract syntax tree, parser, serializer, and typed accessors. *)

(** Strongly-typed RFC 8259 JSON value preserving exact object member order. *)
type t =
  | Null  (** JSON [null] literal. *)
  | Bool of bool  (** JSON [true] or [false] boolean. *)
  | Int of int  (** Exact 63-bit signed integer JSON number without fractional/exponent part. *)
  | Float of float  (** Floating-point JSON number (or integer overflowing 63-bit [int]). *)
  | String of string  (** UTF-8 decoded JSON string. *)
  | Array of t list  (** Ordered JSON array. *)
  | Object of (string * t) list  (** Ordered JSON object association list. *)

(** Checks structural equality of two JSON values (preserving member order).
    @param a First JSON value.
    @param b Second JSON value.
    @return [true] when [a] and [b] are structurally identical. *)
val equal : t -> t -> bool

(** Parses an RFC 8259 JSON document string into [t].
    @param source_name Optional stream label for [Span.t] diagnostics (defaults to ["<json>"]).
    @param input Raw UTF-8 JSON text.
    @return [Ok value] on valid JSON or [Error err] with exact byte/line/column span. *)
val parse : ?source_name:string -> string -> (t, Error.t) result

(** Serializes a JSON value into compact or indented RFC 8259 text.
    @param pretty When [true], emits multi-line indented JSON (defaults to [false]).
    @param indent Spaces per indentation level when [pretty] is [true] (defaults to [2]).
    @param value JSON value to serialize.
    @return Valid RFC 8259 JSON string. *)
val to_string : ?pretty:bool -> ?indent:int -> t -> string

(** Pretty-prints compact JSON to a [Format.formatter].
    @param fmt Destination formatter.
    @param value JSON value to print.
    @return Unit. *)
val pp : Format.formatter -> t -> unit

(** Looks up the first property matching [key] inside a JSON [Object].
    @param key Property name to locate.
    @param value Candidate JSON value.
    @return [Some field_val] when [value] is [Object fields] containing [key], else [None]. *)
val member : string -> t -> t option

(** Extracts a string payload when the JSON value is [String s].
    @param value Candidate JSON value.
    @return [Some s] for [String s], else [None]. *)
val to_string_opt : t -> string option

(** Extracts a boolean payload when the JSON value is [Bool b].
    @param value Candidate JSON value.
    @return [Some b] for [Bool b], else [None]. *)
val to_bool_opt : t -> bool option

(** Extracts an integer payload when the JSON value is [Int n].
    @param value Candidate JSON value.
    @return [Some n] for [Int n], else [None]. *)
val to_int_opt : t -> int option

(** Extracts a float payload from either [Float f] or [Int n].
    @param value Candidate JSON value.
    @return [Some f] for numeric JSON values, else [None]. *)
val to_float_opt : t -> float option

(** Extracts an array list when the JSON value is [Array xs].
    @param value Candidate JSON value.
    @return [Some xs] for [Array xs], else [None]. *)
val to_list_opt : t -> t list option

(** Extracts an association list when the JSON value is [Object fields].
    @param value Candidate JSON value.
    @return [Some fields] for [Object fields], else [None]. *)
val to_assoc_opt : t -> (string * t) list option
