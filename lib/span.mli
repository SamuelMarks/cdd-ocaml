(** Source byte-offset and 1-based line/column span tracking for diagnostics and CST tokens. *)

(** Exact byte and 1-based line/column cursor within an input stream. *)
type position = {
  offset : int;  (** 0-based byte offset from the start of the input string. *)
  line : int;  (** 1-based line number. *)
  column : int;  (** 1-based column number within [line]. *)
}

(** Half-open byte/position interval from [start_pos] (inclusive) to [end_pos] (exclusive) inside [source_name]. *)
type t = {
  source_name : string;  (** Logical filename or label of the input source. *)
  start_pos : position;  (** Inclusive starting position of the span. *)
  end_pos : position;  (** Exclusive ending position of the span. *)
}

(** Initial cursor at byte offset [0], line [1], column [1]. *)
val initial_position : position

(** Checks structural equality of two [position] values.
    @param a First position.
    @param b Second position.
    @return [true] when offset, line, and column all match. *)
val equal_position : position -> position -> bool

(** Checks structural equality of two [t] spans.
    @param a First span.
    @param b Second span.
    @return [true] when [source_name], [start_pos], and [end_pos] match. *)
val equal : t -> t -> bool

(** Constructs an empty zero-width span at the start of [source_name].
    @param source_name Logical filename or stream identifier.
    @return Zero-width [t] at line 1, column 1. *)
val empty : string -> t

(** Constructs a span from explicit start and end positions.
    @param source_name Logical filename or stream identifier.
    @param start_pos Inclusive starting cursor.
    @param end_pos Exclusive ending cursor.
    @return Constructed [t] span. *)
val make : source_name:string -> start_pos:position -> end_pos:position -> t

(** Merges two spans from the earliest start position to the latest end position.
    @param a First span (provides [source_name]).
    @param b Second span.
    @return Combined bounding span. *)
val merge : t -> t -> t

(** Advances a [position] cursor across a single character.
    @param pos Current cursor position.
    @param ch Character consumed (LF increments [line] and resets [column] to [1]).
    @return Updated [position] after consuming [ch]. *)
val advance_char : position -> char -> position

(** Advances a [position] cursor across every character of a string slice.
    @param pos Current cursor position.
    @param str Substring consumed.
    @return Updated [position] after consuming all bytes of [str]. *)
val advance_string : position -> string -> position

(** Pretty-prints a span to a [Format.formatter].
    @param fmt Destination formatter.
    @param span Span to render as [source:line:col-line:col].
    @return Unit. *)
val pp : Format.formatter -> t -> unit

(** Formats a span into a human-readable location string.
    @param span Span to format.
    @return Formatted string such as ["input.json:3:5-3:12"]. *)
val to_string : t -> string
