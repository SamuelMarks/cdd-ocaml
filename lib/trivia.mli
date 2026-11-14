(** Lossless whitespace, newline, comment, docstring, and directive trivia representation. *)

(** Syntactic classification of non-token OCaml trivia. *)
type kind =
  | Whitespace  (** Horizontal spaces, tabs, and form-feed characters. *)
  | Newline  (** Exact line-ending sequence ([LF] or [CRLF]). *)
  | Block_comment  (** Regular OCaml comment [(* ... *)] (including empty [(**)] and nested comments). *)
  | Doc_comment  (** OCaml documentation comment [(** ... *)]. *)
  | Line_directive  (** Preprocessor/lexer line directive ([#!...] or [# 42 "file.ml"]). *)

(** Full-fidelity trivia piece retaining its exact raw text and source [Span.t]. *)
type t = {
  kind : kind;  (** Category of trivia. *)
  text : string;  (** Exact verbatim substring from input source. *)
  span : Span.t;  (** Byte and line/column span in input source. *)
}

(** Checks structural equality of two trivia [kind] values.
    @param a First trivia kind.
    @param b Second trivia kind.
    @return [true] when equal. *)
val equal_kind : kind -> kind -> bool

(** Checks structural equality of two [t] trivia items.
    @param a First trivia item.
    @param b Second trivia item.
    @return [true] when [kind], [text], and [span] match. *)
val equal : t -> t -> bool

(** Constructs a synthetic trivia item (with an empty synthetic span) for code generation/patching.
    @param kind Trivia classification.
    @param text Verbatim text of the trivia piece.
    @return Synthetic [t] item. *)
val make_synthetic : kind -> string -> t

(** Renders a single trivia item back to its exact verbatim string.
    @param tr Trivia item to render.
    @return [tr.text]. *)
val to_string : t -> string

(** Concatenates a list of trivia items into their exact combined string.
    @param items Ordered list of trivia items.
    @return Combined verbatim string. *)
val list_to_string : t list -> string

(** Extracts the trimmed inner body of a [Doc_comment] item.
    @param tr Trivia item to inspect.
    @return [Some body] when [tr.kind = Doc_comment], else [None]. *)
val extract_docstring_body : t -> string option

(** Extracts the last [Doc_comment] body from a trivia list (ignoring trailing `@param`/`@return` tags if desired by callers).
    @param items Trivia list attached to a token.
    @return [Some trimmed_body] of the closest doc comment if present, else [None]. *)
val last_docstring_in_list : t list -> string option

(** Formats a human-readable description string into an OCaml [(** ... *)] docstring literal.
    @param indent Indentation prefix for continuation lines (defaults to [""]).
    @param body Documentation text to wrap (escapes any accidental ["*)"] sequences safely).
    @return Valid OCaml [(** ... *)] docstring literal. *)
val format_docstring : ?indent:string -> string -> string
