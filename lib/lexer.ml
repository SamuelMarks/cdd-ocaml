(** Lossless full-fidelity OCaml 5.5 lexer preserving every byte of trivia and source text. *)

open Result_syntax

(** Raw stream element prior to deterministic leading/trailing trivia attachment. *)
type raw_elem =
  | Raw_trivia of Trivia.t  (** Standalone trivia piece. *)
  | Raw_token of Token.kind * string * Span.t  (** Core token prior to trivia attachment. *)

(** Mutable byte/line/column scanner state for OCaml 5.5 input. *)
type scanner = {
  source_name : string;  (** Logical filename for diagnostics. *)
  src : string;  (** Full source string. *)
  len : int;  (** Byte length of [src]. *)
  mutable pos : Span.position;  (** Current cursor position. *)
}

(** Checks whether [sub] matches [s] starting at byte index [off].
    @param s Source string.
    @param off Starting byte offset.
    @param sub Expected prefix at [off].
    @return [true] when [sub] matches. *)
let has_prefix_at s off sub =
  let slen = String.length s in
  let plen = String.length sub in
  if off + plen > slen then false
  else String.equal (String.sub s off plen) sub

(** Advances [sc] across [n] bytes and returns the consumed slice and span.
    @param sc Active scanner.
    @param n Number of bytes to consume.
    @return Pair [(slice, span)]. *)
let take_bytes sc n =
  let start_pos = sc.pos in
  let slice = String.sub sc.src start_pos.offset n in
  let end_pos = Span.advance_string start_pos slice in
  sc.pos <- end_pos;
  (slice, Span.make ~source_name:sc.source_name ~start_pos ~end_pos)

(** Checks whether [c] starts a lowercase OCaml identifier.
    @param c Character to inspect.
    @return [true] for ['a'..'z'] or ['_']. *)
let is_lower_start c = (c >= 'a' && c <= 'z') || Char.equal c '_'

(** Checks whether [c] starts an uppercase OCaml identifier.
    @param c Character to inspect.
    @return [true] for ['A'..'Z']. *)
let is_upper_start c = c >= 'A' && c <= 'Z'

(** Checks whether [c] continues an OCaml identifier.
    @param c Character to inspect.
    @return [true] for ASCII letters, digits, ['_'], and single-quote primes. *)
let is_ident_cont c =
  is_lower_start c || is_upper_start c || (c >= '0' && c <= '9')
  || Char.equal c '\x27'

(** Checks whether [c] belongs to the OCaml operator symbol class.
    @param c Character to inspect.
    @return [true] for operator punctuation characters. *)
let is_symbol_char c = String.contains "!$%&*+-./:<=>?@^|~" c

(** Checks if a quoted-string opener ([{delim|...|delim}]) begins at [off], returning the delimiter string.
    @param src Full source text.
    @param off Offset of ['{'].
    @return [Some (delim, body_offset)] if valid quoted string start, else [None]. *)
let match_quoted_opener src off =
  let len = String.length src in
  let rec scan p =
    if p >= len then None
    else
      let c = src.[p] in
      if Char.equal c '|' then
        Some (String.sub src (off + 1) (p - off - 1), p + 1)
      else if (c >= 'a' && c <= 'z') || Char.equal c '_' then scan (p + 1)
      else None
  in
  scan (off + 1)

(** Finds the end byte offset of a double-quoted OCaml string starting after the opening quote.
    @param src Full source text.
    @param off Byte offset immediately after opening double-quote.
    @return [Some end_offset] past closing double-quote, or [None] if unterminated. *)
let rec find_string_end src off =
  let len = String.length src in
  if off >= len then None
  else
    match src.[off] with
    | '\x22' -> Some (off + 1)
    | '\x5c' ->
        if off + 1 >= len then None else find_string_end src (off + 2)
    | _ -> find_string_end src (off + 1)

(** Finds the end byte offset of a quoted string [{delim|...|delim}].
    @param src Full source text.
    @param delim Quoted string delimiter identifier.
    @param body_off Byte offset immediately after ['|'].
    @return [Some end_offset] past closing ['}'], or [None] if unterminated. *)
let find_quoted_end src delim body_off =
  let closing = "|" ^ delim ^ "}" in
  let clen = String.length closing in
  let len = String.length src in
  let rec scan p =
    if p + clen > len then None
    else if has_prefix_at src p closing then Some (p + clen)
    else scan (p + 1)
  in
  scan body_off

(** Finds the end byte offset of a nested OCaml comment starting after ["(*"].
    @param src Full source text.
    @param off Byte offset immediately after ["(*"].
    @param depth Current nesting depth (starts at [1]).
    @return [Some end_offset] past final ["*)"], or [None] if unterminated. *)
let rec find_comment_end src off depth =
  let len = String.length src in
  if off >= len then None
  else if has_prefix_at src off "*)" then
    if Int.equal depth 1 then Some (off + 2)
    else find_comment_end src (off + 2) (depth - 1)
  else if has_prefix_at src off "(*" then
    find_comment_end src (off + 2) (depth + 1)
  else if Char.equal src.[off] '\x22' then
    match find_string_end src (off + 1) with
    | Some p2 -> find_comment_end src p2 depth
    | None -> None
  else if Char.equal src.[off] '{' then
    match match_quoted_opener src off with
    | Some (delim, b_off) -> (
        match find_quoted_end src delim b_off with
        | Some p2 -> find_comment_end src p2 depth
        | None -> None)
    | None -> find_comment_end src (off + 1) depth
  else find_comment_end src (off + 1) depth

(** Checks whether a single-quoted sequence at [off] is a character literal, returning its end offset if so.
    @param src Full source text.
    @param off Byte offset of opening quote.
    @return [Some end_offset] past closing quote for character literals, else [None] (type variable/quote). *)
let try_char_literal src off =
  let len = String.length src in
  if off + 2 < len && not (Char.equal src.[off + 1] '\x5c') && Char.equal src.[off + 2] '\x27'
  then Some (off + 3)
  else if off + 3 < len && Char.equal src.[off + 1] '\x5c' then
    let rec find_close p limit =
      if p >= len || limit <= 0 then None
      else if Char.equal src.[p] '\x27' then Some (p + 1)
      else find_close (p + 1) (limit - 1)
    in
    find_close (off + 3) 5
  else None

(** Scans numeric literal length (int or float, hex/bin/oct/dec, scientific notation).
    @param src Full source text.
    @param off Starting byte offset of leading digit.
    @return Pair [(byte_len, is_float)]. *)
let scan_number src off =
  let len = String.length src in
  let is_hex =
    off + 1 < len
    && Char.equal src.[off] '0'
    && (Char.equal src.[off + 1] 'x' || Char.equal src.[off + 1] 'X')
  in
  let is_mantissa_char c =
    if is_hex then
      (c >= '0' && c <= '9')
      || (c >= 'a' && c <= 'f')
      || (c >= 'A' && c <= 'F')
      || Char.equal c '_'
    else (c >= '0' && c <= '9') || Char.equal c '_'
  in
  let p = ref (if is_hex then off + 2 else off + 1) in
  let is_float = ref false in
  while !p < len && is_mantissa_char src.[!p] do
    incr p
  done;
  if
    !p < len
    && Char.equal src.[!p] '.'
    && not (!p + 1 < len && Char.equal src.[!p + 1] '.')
  then (
    is_float := true;
    incr p;
    while !p < len && is_mantissa_char src.[!p] do
      incr p
    done);
  if !p < len then (
    let ch = src.[!p] in
    let is_exp =
      if is_hex then Char.equal ch 'p' || Char.equal ch 'P'
      else Char.equal ch 'e' || Char.equal ch 'E'
    in
    if is_exp && !p + 1 < len then (
      let nxt = src.[!p + 1] in
      let has_exp =
        (nxt >= '0' && nxt <= '9')
        || ((Char.equal nxt '+' || Char.equal nxt '-')
           && !p + 2 < len
           && src.[!p + 2] >= '0'
           && src.[!p + 2] <= '9')
      in
      if has_exp then (
        is_float := true;
        incr p;
        if Char.equal src.[!p] '+' || Char.equal src.[!p] '-' then incr p;
        while !p < len && is_ident_cont src.[!p] do
          incr p
        done)));
  while !p < len && is_ident_cont src.[!p] do
    incr p
  done;
  (!p - off, !is_float)

(** Scans a single raw trivia or token element starting at [sc.pos].
    @param sc Active scanner.
    @param at_line_start Whether no core tokens have been emitted on the current line.
    @return [Ok (elem, next_at_line_start)] or [Error Ocaml_lex_error]. *)
let scan_next sc ~at_line_start =
  let off = sc.pos.offset in
  let ch = sc.src.[off] in
  if Char.equal ch ' ' || Char.equal ch '\x09' || Char.equal ch '\x0c' then (
    let p = ref (off + 1) in
    while
      !p < sc.len
      && (Char.equal sc.src.[!p] ' '
         || Char.equal sc.src.[!p] '\x09'
         || Char.equal sc.src.[!p] '\x0c')
    do
      incr p
    done;
    let text, span = take_bytes sc (!p - off) in
    Ok (Raw_trivia { Trivia.kind = Whitespace; text; span }, at_line_start))
  else if Char.equal ch '\x0a' then
    let text, span = take_bytes sc 1 in
    Ok (Raw_trivia { Trivia.kind = Newline; text; span }, true)
  else if Char.equal ch '\x0d' && off + 1 < sc.len && Char.equal sc.src.[off + 1] '\x0a'
  then
    let text, span = take_bytes sc 2 in
    Ok (Raw_trivia { Trivia.kind = Newline; text; span }, true)
  else if Char.equal ch '\x0d' then
    let text, span = take_bytes sc 1 in
    Ok (Raw_trivia { Trivia.kind = Whitespace; text; span }, at_line_start)
  else if
    Char.equal ch '#' && at_line_start
    && (has_prefix_at sc.src off "#!"
       || (off + 1 < sc.len
          && (Char.equal sc.src.[off + 1] ' '
             || (sc.src.[off + 1] >= '0' && sc.src.[off + 1] <= '9'))))
  then (
    let p = ref (off + 1) in
    while
      !p < sc.len
      && not (Char.equal sc.src.[!p] '\x0a')
      && not (Char.equal sc.src.[!p] '\x0d')
    do
      incr p
    done;
    let text, span = take_bytes sc (!p - off) in
    Ok (Raw_trivia { Trivia.kind = Line_directive; text; span }, false))
  else if has_prefix_at sc.src off "(**)" then
    let text, span = take_bytes sc 4 in
    Ok (Raw_trivia { Trivia.kind = Block_comment; text; span }, at_line_start)
  else if has_prefix_at sc.src off "(*" then
    let start_pos = sc.pos in
    match find_comment_end sc.src (off + 2) 1 with
    | None ->
        let err_span =
          Span.make ~source_name:sc.source_name ~start_pos ~end_pos:sc.pos
        in
        Error
          (Error.make ~span:err_span
             (Error.Ocaml_lex_error { reason = "Unterminated OCaml comment" }))
    | Some end_off ->
        let text, span = take_bytes sc (end_off - off) in
        let is_doc =
          String.length text >= 5
          && Char.equal text.[2] '*'
          && not (Char.equal text.[3] '*')
        in
        let kind = if is_doc then Trivia.Doc_comment else Trivia.Block_comment in
        Ok (Raw_trivia { Trivia.kind; text; span }, at_line_start)
  else if Char.equal ch '\x22' then
    let start_pos = sc.pos in
    match find_string_end sc.src (off + 1) with
    | None ->
        let err_span =
          Span.make ~source_name:sc.source_name ~start_pos ~end_pos:sc.pos
        in
        Error
          (Error.make ~span:err_span
             (Error.Ocaml_lex_error
                { reason = "Unterminated OCaml string literal" }))
    | Some end_off ->
        let text, span = take_bytes sc (end_off - off) in
        Ok (Raw_token (Token.String_lit text, text, span), false)
  else if Char.equal ch '{' then
    match match_quoted_opener sc.src off with
    | Some (delim, body_off) -> (
        let start_pos = sc.pos in
        match find_quoted_end sc.src delim body_off with
        | None ->
            let err_span =
              Span.make ~source_name:sc.source_name ~start_pos ~end_pos:sc.pos
            in
            Error
              (Error.make ~span:err_span
                 (Error.Ocaml_lex_error
                    { reason = "Unterminated OCaml quoted string literal" }))
        | Some end_off ->
            let text, span = take_bytes sc (end_off - off) in
            Ok (Raw_token (Token.Quoted_string_lit text, text, span), false))
    | None ->
        let text, span = take_bytes sc 1 in
        Ok (Raw_token (Token.Lbrace, text, span), false)
  else if Char.equal ch '\x27' then
    match try_char_literal sc.src off with
    | Some end_off ->
        let text, span = take_bytes sc (end_off - off) in
        Ok (Raw_token (Token.Char_lit text, text, span), false)
    | None ->
        let text, span = take_bytes sc 1 in
        Ok (Raw_token (Token.Quote, text, span), false)
  else if Char.equal ch '`' && off + 1 < sc.len && (is_upper_start sc.src.[off + 1] || is_lower_start sc.src.[off + 1])
  then (
    let p = ref (off + 2) in
    while !p < sc.len && is_ident_cont sc.src.[!p] do
      incr p
    done;
    let name = String.sub sc.src (off + 1) (!p - off - 1) in
    let text, span = take_bytes sc (!p - off) in
    Ok (Raw_token (Token.Polymorphic_variant name, text, span), false))
  else if
    (Char.equal ch '~' || Char.equal ch '?')
    && off + 1 < sc.len
    && is_lower_start sc.src.[off + 1]
  then (
    let p = ref (off + 2) in
    while !p < sc.len && is_ident_cont sc.src.[!p] do
      incr p
    done;
    if !p < sc.len && Char.equal sc.src.[!p] ':' && not (!p + 1 < sc.len && Char.equal sc.src.[!p + 1] '>')
    then (
      let lbl = String.sub sc.src (off + 1) (!p - off - 1) in
      let text, span = take_bytes sc (!p + 1 - off) in
      let kind =
        if Char.equal ch '~' then Token.Label lbl else Token.Opt_label lbl
      in
      Ok (Raw_token (kind, text, span), false))
    else
      let text, span = take_bytes sc 1 in
      let kind = if Char.equal ch '~' then Token.Tilde else Token.Question in
      Ok (Raw_token (kind, text, span), false))
  else if is_lower_start ch then (
    let p = ref (off + 1) in
    while !p < sc.len && is_ident_cont sc.src.[!p] do
      incr p
    done;
    let word = String.sub sc.src off (!p - off) in
    if
      (String.equal word "let" || String.equal word "and")
      && !p < sc.len && is_symbol_char sc.src.[!p]
    then (
      while !p < sc.len && is_symbol_char sc.src.[!p] do
        incr p
      done;
      let text, span = take_bytes sc (!p - off) in
      Ok (Raw_token (Token.Binding_op text, text, span), false))
    else
      let text, span = take_bytes sc (!p - off) in
      Ok (Raw_token (Token.classify_word word, text, span), false))
  else if is_upper_start ch then (
    let p = ref (off + 1) in
    while !p < sc.len && is_ident_cont sc.src.[!p] do
      incr p
    done;
    let text, span = take_bytes sc (!p - off) in
    Ok (Raw_token (Token.Uident text, text, span), false))
  else if ch >= '0' && ch <= '9' then
    let nlen, is_fl = scan_number sc.src off in
    let text, span = take_bytes sc nlen in
    let kind = if is_fl then Token.Float_lit text else Token.Int_lit text in
    Ok (Raw_token (kind, text, span), false)
  else if has_prefix_at sc.src off "[@@@" then
    let text, span = take_bytes sc 4 in
    Ok (Raw_token (Token.Lbracket_atatat, text, span), false)
  else if has_prefix_at sc.src off "[@@" then
    let text, span = take_bytes sc 3 in
    Ok (Raw_token (Token.Lbracket_atat, text, span), false)
  else if has_prefix_at sc.src off "[@" then
    let text, span = take_bytes sc 2 in
    Ok (Raw_token (Token.Lbracket_at, text, span), false)
  else if has_prefix_at sc.src off ";;" then
    let text, span = take_bytes sc 2 in
    Ok (Raw_token (Token.Double_semicolon, text, span), false)
  else if has_prefix_at sc.src off "->" then
    let text, span = take_bytes sc 2 in
    Ok (Raw_token (Token.Arrow, text, span), false)
  else
    match ch with
    | '}' ->
        let text, span = take_bytes sc 1 in
        Ok (Raw_token (Token.Rbrace, text, span), false)
    | '(' ->
        let text, span = take_bytes sc 1 in
        Ok (Raw_token (Token.Lparen, text, span), false)
    | ')' ->
        let text, span = take_bytes sc 1 in
        Ok (Raw_token (Token.Rparen, text, span), false)
    | '[' ->
        let text, span = take_bytes sc 1 in
        Ok (Raw_token (Token.Lbracket, text, span), false)
    | ']' ->
        let text, span = take_bytes sc 1 in
        Ok (Raw_token (Token.Rbracket, text, span), false)
    | ';' ->
        let text, span = take_bytes sc 1 in
        Ok (Raw_token (Token.Semicolon, text, span), false)
    | ',' ->
        let text, span = take_bytes sc 1 in
        Ok (Raw_token (Token.Comma, text, span), false)
    | '#' ->
        let text, span = take_bytes sc 1 in
        Ok (Raw_token (Token.Hash, text, span), false)
    | _ when is_symbol_char ch -> (
        let p = ref (off + 1) in
        while !p < sc.len && is_symbol_char sc.src.[!p] do
          incr p
        done;
        let text, span = take_bytes sc (!p - off) in
        let kind =
          match text with
          | ":" -> Token.Colon
          | "." -> Token.Dot
          | "=" -> Token.Equal
          | "|" -> Token.Bar
          | "*" -> Token.Star
          | "?" -> Token.Question
          | "~" -> Token.Tilde
          | s when Char.equal s.[0] '!' || Char.equal s.[0] '~' || Char.equal s.[0] '?' ->
              Token.Prefix_op s
          | s -> Token.Infix_op s
        in
        Ok (Raw_token (kind, text, span), false))
    | _ ->
        let text, span = take_bytes sc 1 in
        Ok (Raw_token (Token.Infix_op text, text, span), false)

(** Splits an inter-token trivia list at the first [Trivia.Newline] (inclusive).
    @param trs Trivia sequence immediately following a core token.
    @return Pair [(same_line_trailing, next_token_leading)]. *)
let split_after_first_newline trs =
  let rec loop rem same_rev =
    match rem with
    | [] -> (List.rev same_rev, [])
    | ({ Trivia.kind = Trivia.Newline; _ } as nl) :: rest ->
        (List.rev (nl :: same_rev), rest)
    | item :: rest -> loop rest (item :: same_rev)
  in
  loop trs []

(** Attaches raw trivia items to core tokens and appends the final [Token.Eof] sentinel.
    @param source_name Stream name for the [Eof] span.
    @param end_pos Final cursor position at the end of the source.
    @param elems Ordered raw scanner elements.
    @return Lossless [Token.t list] ending with [Token.Eof]. *)
let attach_trivia ~source_name ~end_pos elems =
  let eof_span =
    Span.make ~source_name ~start_pos:end_pos ~end_pos
  in
  let rec collect_trivia rem acc =
    match rem with
    | Raw_trivia tr :: rest -> collect_trivia rest (tr :: acc)
    | _ -> (List.rev acc, rem)
  in
  let initial_leading, after_init = collect_trivia elems [] in
  let rec build cur_leading rem acc =
    match rem with
    | Raw_token (kind, text, span) :: rest ->
        let between_triv, next_rem = collect_trivia rest [] in
        let trailing, next_leading = split_after_first_newline between_triv in
        let tok =
          {
            Token.kind;
            text;
            span;
            leading_trivia = cur_leading;
            trailing_trivia = trailing;
          }
        in
        build next_leading next_rem (tok :: acc)
    | _ ->
        let eof_tok =
          {
            Token.kind = Token.Eof;
            text = "";
            span = eof_span;
            leading_trivia = cur_leading;
            trailing_trivia = [];
          }
        in
        List.rev (eof_tok :: acc)
  in
  build initial_leading after_init []

(** Tokenizes an OCaml 5.5 implementation or interface string into a lossless [Token.t list] ending with [Token.Eof].
    @param source_name Optional stream label for [Span.t] diagnostics (defaults to ["<ocaml>"]).
    @param input Full raw OCaml source string.
    @return [Ok tokens] (always non-empty, ending with [Token.Eof]) or [Error Ocaml_lex_error]. *)
let tokenize ?(source_name = "<ocaml>") input =
  let sc =
    {
      source_name;
      src = input;
      len = String.length input;
      pos = Span.initial_position;
    }
  in
  let rec loop at_line_start acc =
    if sc.pos.offset >= sc.len then
      Ok (attach_trivia ~source_name ~end_pos:sc.pos (List.rev acc))
    else
      let* elem, next_line_start = scan_next sc ~at_line_start in
      loop next_line_start (elem :: acc)
  in
  loop true []

(** Reconstructs the exact original source text from a lossless [Token.t list].
    @param tokens Token list produced by [tokenize].
    @return Verbatim source text. *)
let reconstruct tokens = Token.list_to_string tokens
