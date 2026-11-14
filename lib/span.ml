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
let initial_position = { offset = 0; line = 1; column = 1 }

(** Checks structural equality of two [position] values.
    @param a First position.
    @param b Second position.
    @return [true] when offset, line, and column all match. *)
let equal_position a b =
  Int.equal a.offset b.offset
  && Int.equal a.line b.line
  && Int.equal a.column b.column

(** Checks structural equality of two [t] spans.
    @param a First span.
    @param b Second span.
    @return [true] when [source_name], [start_pos], and [end_pos] match. *)
let equal a b =
  String.equal a.source_name b.source_name
  && equal_position a.start_pos b.start_pos
  && equal_position a.end_pos b.end_pos

(** Constructs an empty zero-width span at the start of [source_name].
    @param source_name Logical filename or stream identifier.
    @return Zero-width [t] at line 1, column 1. *)
let empty source_name =
  { source_name; start_pos = initial_position; end_pos = initial_position }

(** Constructs a span from explicit start and end positions.
    @param source_name Logical filename or stream identifier.
    @param start_pos Inclusive starting cursor.
    @param end_pos Exclusive ending cursor.
    @return Constructed [t] span. *)
let make ~source_name ~start_pos ~end_pos = { source_name; start_pos; end_pos }

(** Merges two spans from the earliest start position to the latest end position.
    @param a First span (provides [source_name]).
    @param b Second span.
    @return Combined bounding span. *)
let merge a b =
  let start_pos =
    if a.start_pos.offset <= b.start_pos.offset then a.start_pos else b.start_pos
  in
  let end_pos =
    if a.end_pos.offset >= b.end_pos.offset then a.end_pos else b.end_pos
  in
  { source_name = a.source_name; start_pos; end_pos }

(** Advances a [position] cursor across a single character.
    @param pos Current cursor position.
    @param ch Character consumed (LF increments [line] and resets [column] to [1]).
    @return Updated [position] after consuming [ch]. *)
let advance_char pos ch =
  if Char.equal ch '\x0a' then
    { offset = pos.offset + 1; line = pos.line + 1; column = 1 }
  else { offset = pos.offset + 1; line = pos.line; column = pos.column + 1 }

(** Advances a [position] cursor across every character of a string slice.
    @param pos Current cursor position.
    @param str Substring consumed.
    @return Updated [position] after consuming all bytes of [str]. *)
let advance_string pos str = String.fold_left advance_char pos str

(** Formats a span into a human-readable location string.
    @param span Span to format.
    @return Formatted string such as ["input.json:3:5-3:12"]. *)
let to_string span =
  Printf.sprintf "%s:%d:%d-%d:%d" span.source_name span.start_pos.line
    span.start_pos.column span.end_pos.line span.end_pos.column

(** Pretty-prints a span to a [Format.formatter].
    @param fmt Destination formatter.
    @param span Span to render as [source:line:col-line:col].
    @return Unit. *)
let pp fmt span = Format.pp_print_string fmt (to_string span)
