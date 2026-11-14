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
let equal_kind a b =
  match (a, b) with
  | Whitespace, Whitespace
  | Newline, Newline
  | Block_comment, Block_comment
  | Doc_comment, Doc_comment
  | Line_directive, Line_directive ->
      true
  | _, _ -> false

(** Checks structural equality of two [t] trivia items.
    @param a First trivia item.
    @param b Second trivia item.
    @return [true] when [kind], [text], and [span] match. *)
let equal a b =
  equal_kind a.kind b.kind
  && String.equal a.text b.text
  && Span.equal a.span b.span

(** Constructs a synthetic trivia item (with an empty synthetic span) for code generation/patching.
    @param kind Trivia classification.
    @param text Verbatim text of the trivia piece.
    @return Synthetic [t] item. *)
let make_synthetic kind text =
  { kind; text; span = Span.empty "<synthetic>" }

(** Renders a single trivia item back to its exact verbatim string.
    @param tr Trivia item to render.
    @return [tr.text]. *)
let to_string tr = tr.text

(** Concatenates a list of trivia items into their exact combined string.
    @param items Ordered list of trivia items.
    @return Combined verbatim string. *)
let list_to_string items =
  let buf = Buffer.create 32 in
  List.iter (fun tr -> Buffer.add_string buf tr.text) items;
  Buffer.contents buf

(** Extracts the trimmed inner body of a [Doc_comment] item.
    @param tr Trivia item to inspect.
    @return [Some body] when [tr.kind = Doc_comment], else [None]. *)
let extract_docstring_body tr =
  match tr.kind with
  | Doc_comment ->
      let len = String.length tr.text in
      let inner =
        if len >= 5 then String.sub tr.text 3 (len - 5) else ""
      in
      Some (String.trim inner)
  | _ -> None

(** Extracts the last [Doc_comment] body from a trivia list (ignoring trailing `@param`/`@return` tags if desired by callers).
    @param items Trivia list attached to a token.
    @return [Some trimmed_body] of the closest doc comment if present, else [None]. *)
let last_docstring_in_list items =
  List.fold_left
    (fun acc tr ->
      match extract_docstring_body tr with
      | Some b when not (String.is_empty b) -> Some b
      | _ -> acc)
    None items

(** Formats a human-readable description string into an OCaml [(** ... *)] docstring literal.
    @param indent Indentation prefix for continuation lines (defaults to [""]).
    @param body Documentation text to wrap (escapes any accidental ["*)"] sequences safely).
    @return Valid OCaml [(** ... *)] docstring literal. *)
let format_docstring ?(indent = "") body =
  let s1 =
    body |> String.trim
    |> String.replace_all ~sub:"*)" ~by:"* )"
    |> String.replace_all ~sub:"(*" ~by:"( *"
    |> String.replace_all ~sub:"{|" ~by:"{ |"
  in
  let quote_count =
    String.fold_left
      (fun acc c -> if Char.equal c '\x22' then acc + 1 else acc)
      0 s1
  in
  let safe =
    if quote_count mod 2 = 1 then
      String.replace_all ~sub:"\x22" ~by:"\x27" s1
    else s1
  in
  if String.is_empty safe then Printf.sprintf "%s(** *)" indent
  else
    match String.split_on_char '\x0a' safe with
    | first :: (_ :: _ as rest) ->
        let cont =
          List.map (fun l -> Printf.sprintf "%s    %s" indent l) rest
        in
        Printf.sprintf "%s(** %s\x0a%s *)" indent first
          (String.concat "\x0a" cont)
    | _ -> Printf.sprintf "%s(** %s *)" indent safe
