(** Command-line verifier enforcing 100% OCaml documentation coverage across files,
    modules, types, fields, constructors, classes, methods, functions, and arguments,
    while banning unsafe type/coverage/warning escape hatches. *)

(** Diagnostic violation reported for a source file. *)
type violation = {
  file : string;  (** Path to the offending [.ml] or [.mli] file. *)
  line : int;  (** 1-based line number of the offending construct. *)
  col : int;  (** 1-based column number of the offending construct. *)
  message : string;  (** Human-readable explanation of the violation. *)
}

(** Aggregated documentation coverage metrics across audited OCaml files. *)
type stats = {
  files_checked : int;  (** Number of [.ml] and [.mli] files audited. *)
  total_items : int;  (** Total documentable constructs discovered. *)
  documented_items : int;  (** Number of constructs fully compliant with doc and safety rules. *)
  violations : violation list;  (** Ordered list of all violations discovered. *)
  percentage : float;  (** Documentation coverage percentage in [0.0 .. 100.0]. *)
}

(** Simplified lexical token classification for documentation coverage analysis. *)
type tok_kind =
  | Doc of string  (** Attached or floating [(** ... *)] documentation comment body. *)
  | Comment of string  (** Regular [(* ... *)] block comment body. *)
  | Attr of string  (** Attribute payload inside [[@...]], [[@@...]], or [[@@@...]]. *)
  | Lident of string  (** Lowercase identifier or keyword. *)
  | Uident of string  (** Uppercase module or constructor identifier. *)
  | Label of string  (** Labeled parameter token [~name:] or [~name]. *)
  | Opt_label of string  (** Optional parameter token [?name:] or [?name]. *)
  | Binding_op of string  (** Monadic binding operator such as [let*] or [and+]. *)
  | String_lit  (** String or quoted-string literal. *)
  | Char_lit  (** Character literal. *)
  | Tyvar of string  (** Type variable ['a]. *)
  | Punct of string  (** Operator or punctuation delimiter. *)

(** Positioned lexical token. *)
type tok = {
  kind : tok_kind;  (** Token syntactic category. *)
  line : int;  (** 1-based starting line number. *)
  col : int;  (** 1-based starting column number. *)
  end_line : int;  (** 1-based ending line number. *)
}

(** Checks whether a character can start a lowercase OCaml identifier.
    @param c Character to inspect.
    @return [true] when [c] is ['a'..'z'] or ['_']. *)
let is_ident_start_lower c = (c >= 'a' && c <= 'z') || c = '_'

(** Checks whether a character can start an uppercase OCaml identifier.
    @param c Character to inspect.
    @return [true] when [c] is ['A'..'Z']. *)
let is_ident_start_upper c = c >= 'A' && c <= 'Z'

(** Checks whether a character can continue an OCaml identifier.
    @param c Character to inspect.
    @return [true] for alphanumeric characters, ['_'], and ['\'']. *)
let is_ident_char c =
  is_ident_start_lower c || is_ident_start_upper c || (c >= '0' && c <= '9')
  || c = '\x27'

(** Checks whether a character is an OCaml operator symbol.
    @param c Character to inspect.
    @return [true] when [c] belongs to the OCaml operator character class. *)
let is_op_char c =
  match c with
  | '!' | '$' | '%' | '&' | '*' | '+' | '-' | '.' | '/' | ':' | '<' | '='
  | '>' | '?' | '@' | '^' | '|' | '~' ->
      true
  | _ -> false

(** Checks if substring [sub] matches [src] starting at byte offset [pos].
    @param src Source string.
    @param pos Starting byte index in [src].
    @param sub Expected prefix at [pos].
    @return [true] when [sub] matches at [pos]. *)
let starts_with_at src pos sub =
  let slen = String.length src in
  let sublen = String.length sub in
  if pos + sublen > slen then false
  else
    let rec loop k =
      if k = sublen then true
      else if src.[pos + k] <> sub.[k] then false
      else loop (k + 1)
    in
    loop 0

(** Attempts to scan a quoted string [{delim|...|delim}] starting at [pos].
    @param src Full input source string.
    @param pos Index of the opening ['{'] character.
    @param line Current 1-based line number.
    @param col Current 1-based column number.
    @return [Some (next_pos, end_line, end_col)] if a quoted string starts at [pos], else [None]. *)
let scan_quoted_string src pos line col =
  let len = String.length src in
  let rec read_delim p =
    if p >= len then None
    else
      let c = src.[p] in
      if c = '|' then Some (String.sub src (pos + 1) (p - pos - 1), p + 1)
      else if (c >= 'a' && c <= 'z') || c = '_' then read_delim (p + 1)
      else None
  in
  match read_delim (pos + 1) with
  | None -> None
  | Some (delim, body_start) ->
      let closing = "|" ^ delim ^ "}" in
      let clen = String.length closing in
      let rec find_end p ln cl =
        if p >= len then Some (len, ln, cl)
        else if starts_with_at src p closing then
          Some (p + clen, ln, cl + clen)
        else if src.[p] = '\x0a' then find_end (p + 1) (ln + 1) 1
        else find_end (p + 1) ln (cl + 1)
      in
      find_end body_start line (col + (body_start - pos))

(** Scans a regular string literal starting right after the opening quote.
    @param src Full input source string.
    @param pos Byte index immediately after the opening double quote.
    @param line Current 1-based line number.
    @param col Current 1-based column number.
    @return Tuple [(next_pos, end_line, end_col)]. *)
let rec scan_string src pos line col =
  let len = String.length src in
  if pos >= len then (len, line, col)
  else
    match src.[pos] with
    | '\x22' -> (pos + 1, line, col + 1)
    | '\x5c' ->
        if pos + 1 >= len then (len, line, col + 1)
        else if src.[pos + 1] = '\x0a' then scan_string src (pos + 2) (line + 1) 1
        else scan_string src (pos + 2) line (col + 2)
    | '\x0a' -> scan_string src (pos + 1) (line + 1) 1
    | _ -> scan_string src (pos + 1) line (col + 1)

(** Scans a nested OCaml comment starting right after the opening ["(*"].
    @param src Full input source string.
    @param pos Byte index immediately after ["(*"].
    @param line Current 1-based line number.
    @param col Current 1-based column number.
    @param depth Current comment nesting depth (starts at [1]).
    @return Tuple [(next_pos, end_line, end_col)]. *)
let rec scan_comment src pos line col depth =
  let len = String.length src in
  if pos >= len then (len, line, col)
  else if starts_with_at src pos "*)" then
    if depth = 1 then (pos + 2, line, col + 2)
    else scan_comment src (pos + 2) line (col + 2) (depth - 1)
  else if starts_with_at src pos "(*" then
    scan_comment src (pos + 2) line (col + 2) (depth + 1)
  else if src.[pos] = '\x22' then
    let p2, l2, c2 = scan_string src (pos + 1) line (col + 1) in
    scan_comment src p2 l2 c2 depth
  else if src.[pos] = '{' then
    match scan_quoted_string src pos line col with
    | Some (p2, l2, c2) -> scan_comment src p2 l2 c2 depth
    | None -> scan_comment src (pos + 1) line (col + 1) depth
  else if src.[pos] = '\x0a' then
    scan_comment src (pos + 1) (line + 1) 1 depth
  else scan_comment src (pos + 1) line (col + 1) depth

(** Scans an attribute block [[@...]] starting right after the opening ['['].
    @param src Full input source string.
    @param pos Byte index immediately after ['['].
    @param line Current 1-based line number.
    @param col Current 1-based column number.
    @param depth Bracket nesting depth (starts at [1]).
    @return Tuple [(next_pos, end_line, end_col)]. *)
let rec scan_attr src pos line col depth =
  let len = String.length src in
  if pos >= len then (len, line, col)
  else
    match src.[pos] with
    | ']' ->
        if depth = 1 then (pos + 1, line, col + 1)
        else scan_attr src (pos + 1) line (col + 1) (depth - 1)
    | '[' -> scan_attr src (pos + 1) line (col + 1) (depth + 1)
    | '\x22' ->
        let p2, l2, c2 = scan_string src (pos + 1) line (col + 1) in
        scan_attr src p2 l2 c2 depth
    | '(' when starts_with_at src pos "(*" ->
        let p2, l2, c2 = scan_comment src (pos + 2) line (col + 2) 1 in
        scan_attr src p2 l2 c2 depth
    | '\x0a' -> scan_attr src (pos + 1) (line + 1) 1 depth
    | _ -> scan_attr src (pos + 1) line (col + 1) depth

(** Tokenizes an OCaml source string into positioned [tok] records.
    @param src Full UTF-8 source text.
    @return Ordered list of lexical tokens. *)
let lex_source src =
  let len = String.length src in
  let rec loop pos line col acc =
    if pos >= len then List.rev acc
    else
      let c = src.[pos] in
      if c = ' ' || c = '\x09' || c = '\x0d' || c = '\x0c' then
        loop (pos + 1) line (col + 1) acc
      else if c = '\x0a' then loop (pos + 1) (line + 1) 1 acc
      else if pos = 0 && starts_with_at src 0 "#!" then
        let rec skip_line p =
          if p >= len || src.[p] = '\x0a' then p else skip_line (p + 1)
        in
        let p2 = skip_line pos in
        loop p2 line (col + (p2 - pos)) acc
      else if starts_with_at src pos "(**)" then
        let t = { kind = Comment ""; line; col; end_line = line } in
        loop (pos + 4) line (col + 4) (t :: acc)
      else if starts_with_at src pos "(*" then
        let p2, l2, c2 = scan_comment src (pos + 2) line (col + 2) 1 in
        let inner_len = max 0 (p2 - pos - 4) in
        let raw_inner = String.sub src (pos + 2) inner_len in
        let is_doc =
          String.length raw_inner >= 1
          && raw_inner.[0] = '*'
          && (String.length raw_inner = 1 || raw_inner.[1] <> '*')
        in
        let kind =
          if is_doc then
            Doc (String.sub raw_inner 1 (String.length raw_inner - 1))
          else Comment raw_inner
        in
        loop p2 l2 c2 ({ kind; line; col; end_line = l2 } :: acc)
      else if starts_with_at src pos "[@" then
        let p2, l2, c2 = scan_attr src (pos + 1) line (col + 1) 1 in
        let body = String.sub src (pos + 1) (max 0 (p2 - pos - 2)) in
        loop p2 l2 c2 ({ kind = Attr body; line; col; end_line = l2 } :: acc)
      else if c = '\x22' then
        let p2, l2, c2 = scan_string src (pos + 1) line (col + 1) in
        loop p2 l2 c2 ({ kind = String_lit; line; col; end_line = l2 } :: acc)
      else if c = '{' then
        match scan_quoted_string src pos line col with
        | Some (p2, l2, c2) ->
            loop p2 l2 c2
              ({ kind = String_lit; line; col; end_line = l2 } :: acc)
        | None ->
            loop (pos + 1) line (col + 1)
              ({ kind = Punct "{"; line; col; end_line = line } :: acc)
      else if c = '\x27' then
        if pos + 2 < len && src.[pos + 1] <> '\x5c' && src.[pos + 2] = '\x27' then
          loop (pos + 3) line (col + 3)
            ({ kind = Char_lit; line; col; end_line = line } :: acc)
        else if pos + 2 < len && src.[pos + 1] = '\x5c' then
          let rec end_char p =
            if p >= len then p
            else if src.[p] = '\x27' then p + 1
            else end_char (p + 1)
          in
          let p2 = end_char (pos + 3) in
          loop p2 line (col + (p2 - pos))
            ({ kind = Char_lit; line; col; end_line = line } :: acc)
        else
          let rec end_id p =
            if p < len && is_ident_char src.[p] then end_id (p + 1) else p
          in
          let p2 = end_id (pos + 1) in
          if p2 > pos + 1 then
            let v = String.sub src (pos + 1) (p2 - pos - 1) in
            loop p2 line (col + (p2 - pos))
              ({ kind = Tyvar v; line; col; end_line = line } :: acc)
          else
            loop (pos + 1) line (col + 1)
              ({ kind = Punct "'"; line; col; end_line = line } :: acc)
      else if (c = '~' || c = '?') && pos + 1 < len && is_ident_start_lower src.[pos + 1] then
        let rec end_id p =
          if p < len && is_ident_char src.[p] then end_id (p + 1) else p
        in
        let p2 = end_id (pos + 1) in
        let name = String.sub src (pos + 1) (p2 - pos - 1) in
        let p3 = if p2 < len && src.[p2] = ':' then p2 + 1 else p2 in
        let kind = if c = '~' then Label name else Opt_label name in
        loop p3 line (col + (p3 - pos))
          ({ kind; line; col; end_line = line } :: acc)
      else if is_ident_start_lower c then
        let rec end_id p =
          if p < len && is_ident_char src.[p] then end_id (p + 1) else p
        in
        let p2 = end_id (pos + 1) in
        let word = String.sub src pos (p2 - pos) in
        if (word = "let" || word = "and") && p2 < len && is_op_char src.[p2] then
          let rec end_op p =
            if p < len && is_op_char src.[p] then end_op (p + 1) else p
          in
          let p3 = end_op p2 in
          let bop = String.sub src pos (p3 - pos) in
          loop p3 line (col + (p3 - pos))
            ({ kind = Binding_op bop; line; col; end_line = line } :: acc)
        else
          loop p2 line (col + (p2 - pos))
            ({ kind = Lident word; line; col; end_line = line } :: acc)
      else if is_ident_start_upper c then
        let rec end_id p =
          if p < len && is_ident_char src.[p] then end_id (p + 1) else p
        in
        let p2 = end_id (pos + 1) in
        let word = String.sub src pos (p2 - pos) in
        loop p2 line (col + (p2 - pos))
          ({ kind = Uident word; line; col; end_line = line } :: acc)
      else if c >= '0' && c <= '9' then
        let rec end_num p =
          if p < len && (is_ident_char src.[p] || src.[p] = '.') then
            end_num (p + 1)
          else p
        in
        let p2 = end_num (pos + 1) in
        loop p2 line (col + (p2 - pos))
          ({ kind = Punct "NUM"; line; col; end_line = line } :: acc)
      else if starts_with_at src pos ";;" then
        loop (pos + 2) line (col + 2)
          ({ kind = Punct ";;"; line; col; end_line = line } :: acc)
      else if starts_with_at src pos "->" then
        loop (pos + 2) line (col + 2)
          ({ kind = Punct "->"; line; col; end_line = line } :: acc)
      else if is_op_char c then
        let rec end_op p =
          if p < len && is_op_char src.[p] then end_op (p + 1) else p
        in
        let p2 = end_op (pos + 1) in
        let op = String.sub src pos (p2 - pos) in
        loop p2 line (col + (p2 - pos))
          ({ kind = Punct op; line; col; end_line = line } :: acc)
      else
        let s = String.make 1 c in
        loop (pos + 1) line (col + 1)
          ({ kind = Punct s; line; col; end_line = line } :: acc)
  in
  loop 0 1 1 []

(** Scans tokens for banned unsafe constructs, partial functions, and suppression attributes.
    @param file Logical file path for diagnostics.
    @param toks Token stream of the file.
    @return List of violations detected. *)
let check_forbidden ~file toks =
  let non_trivia =
    List.filter
      (fun t ->
        match t.kind with Comment _ | Doc _ -> false | _ -> true)
      toks
  in
  let attr_and_comment_errs =
    List.filter_map
      (fun t ->
        match t.kind with
        | Comment body
          when String.includes ~affix:"BISECT-IGNORE" body ->
            Some
              {
                file;
                line = t.line;
                col = t.col;
                message = "Forbidden BISECT-IGNORE coverage suppression";
              }
        | Attr body
          when String.includes ~affix:"coverage" body
               && String.includes ~affix:"off" body ->
            Some
              {
                file;
                line = t.line;
                col = t.col;
                message = "Forbidden [@coverage off] attribute";
              }
        | Attr body
          when String.includes ~affix:"warning" body
               && String.includes ~affix:"\x22-" body ->
            Some
              {
                file;
                line = t.line;
                col = t.col;
                message = "Forbidden warning suppression attribute";
              }
        | _ -> None)
      toks
  in
  let rec scan_pairs ts acc =
    match ts with
    | { kind = Uident ("Obj" | "Stdlib"); line; col; _ }
      :: { kind = Punct "."; _ }
      :: { kind = Lident "magic"; _ }
      :: rest ->
        scan_pairs rest
          ({ file; line; col; message = "Forbidden unsafe Obj.magic" } :: acc)
    | { kind = Uident "Option"; line; col; _ }
      :: { kind = Punct "."; _ }
      :: { kind = Lident "get"; _ }
      :: rest ->
        scan_pairs rest
          ({ file; line; col; message = "Forbidden partial Option.get" } :: acc)
    | { kind = Uident "Result"; line; col; _ }
      :: { kind = Punct "."; _ }
      :: { kind = Lident (("get_ok" | "get_error") as fn_name); _ }
      :: rest ->
        scan_pairs rest
          ({
             file;
             line;
             col;
             message = Printf.sprintf "Forbidden partial Result.%s" fn_name;
           }
          :: acc)
    | { kind = Uident "Stdlib"; line; col; _ }
      :: { kind = Punct "."; _ }
      :: { kind = Lident (("failwith" | "invalid_arg") as fn_name); _ }
      :: rest ->
        scan_pairs rest
          ({
             file;
             line;
             col;
             message =
               Printf.sprintf "Forbidden exception helper Stdlib.%s" fn_name;
           }
          :: acc)
    | { kind = Lident (("failwith" | "invalid_arg") as fn_name); line; col; _ }
      :: rest ->
        scan_pairs rest
          ({
             file;
             line;
             col;
             message = Printf.sprintf "Forbidden exception helper %s" fn_name;
           }
          :: acc)
    | { kind = Uident "List"; line; col; _ }
      :: { kind = Punct "."; _ }
      :: { kind = Lident (("hd" | "tl") as fn_name); _ }
      :: rest ->
        scan_pairs rest
          ({
             file;
             line;
             col;
             message = Printf.sprintf "Forbidden partial List.%s" fn_name;
           }
          :: acc)
    | _ :: rest -> scan_pairs rest acc
    | [] -> List.rev acc
  in
  attr_and_comment_errs @ scan_pairs non_trivia []

(** Splits a string into non-empty whitespace-separated words.
    @param s Input string to split.
    @return Ordered list of non-empty words. *)
let split_whitespace s =
  let norm =
    String.map
      (fun c ->
        match c with '\x09' | '\x0a' | '\x0d' -> ' ' | _ -> c)
      s
  in
  String.split_on_char ' ' norm |> List.filter (fun w -> not (String.is_empty w))

(** Extracts all [@param <name>] parameter names from a docstring body.
    @param doc Raw docstring body text.
    @return Ordered list of parameter names documented via [@param]. *)
let extract_doc_params doc =
  let words = split_whitespace doc in
  let rec collect ws acc =
    match ws with
    | "@param" :: name :: rest -> collect rest (name :: acc)
    | _ :: rest -> collect rest acc
    | [] -> List.rev acc
  in
  collect words []

(** Checks whether a docstring body contains an [@return] tag.
    @param doc Raw docstring body text.
    @return [true] when [@return] is present. *)
let has_return_tag doc =
  let words = split_whitespace doc in
  List.exists (fun w -> String.equal w "@return") words

(** Checks whether a token starts a top-level structure or signature item.
    @param k Token kind to inspect.
    @return [true] when [k] introduces a new declaration item at depth 0. *)
let is_item_start k =
  match k with
  | Lident
      ( "type" | "val" | "let" | "module" | "class" | "open" | "include"
      | "exception" | "external" ) ->
      true
  | _ -> false

(** Checks whether the most recent non-doc token requires an expression continuation,
    meaning a following [let], [open], [module], or [type] is a local expression rather than a new top-level item.
    @param cur_rev Reversed tokens accumulated for the current item.
    @return [true] when the previous token cannot end a top-level declaration. *)
let prev_expects_expr cur_rev =
  let rec find_prev ts =
    match ts with
    | { kind = (Comment _ | Doc _); _ } :: r -> find_prev r
    | prev :: _ -> (
        match prev.kind with
        | Lident
            ( "in" | "then" | "else" | "try" | "do" | "when" | "lazy"
            | "assert" | "fun" | "function" | "match" | "with" | "of" ) ->
            true
        | Binding_op _ -> true
        | Punct (")" | "]" | "}" | ";;" | "NUM" | "'") -> false
        | Punct _ -> true
        | _ -> false)
    | [] -> false
  in
  find_prev cur_rev

(** Splits a flat module-level token list into [(leading_doc, item_tokens)] pairs.
    @param toks Token list inside a file or [struct]/[sig] body.
    @return List of pairs associating each declaration item with its attached leading docstring. *)
let split_items toks =
  let rec loop ts pending_doc cur_doc cur_rev p_depth b_depth let_in_depth in_rhs acc =
    let flush acc_in =
      match List.rev cur_rev with
      | [] -> acc_in
      | items -> (cur_doc, items) :: acc_in
    in
    match ts with
    | [] -> List.rev (flush acc)
    | { kind = Comment _; _ } :: rest ->
        loop rest pending_doc cur_doc cur_rev p_depth b_depth let_in_depth in_rhs acc
    | ({ kind = Punct ";;"; _ } as t) :: rest
      when p_depth = 0 && b_depth = 0 && let_in_depth = 0 ->
        let acc2 =
          match List.rev (t :: cur_rev) with
          | [ { kind = Punct ";;"; _ } ] -> acc
          | items -> (cur_doc, items) :: acc
        in
        loop rest None None [] 0 0 0 false acc2
    | ({ kind = Doc d; _ } as dt) :: rest
      when p_depth = 0 && b_depth = 0 && let_in_depth = 0
           && not (prev_expects_expr cur_rev) ->
        let rec peek_next rs =
          match rs with
          | { kind = Comment _; _ } :: r -> peek_next r
          | { kind = Attr _; _ } :: r -> peek_next r
          | next_t :: _ -> Some next_t
          | [] -> None
        in
        (match peek_next rest with
        | Some nt
          when (is_item_start nt.kind || nt.kind = Doc "")
               && (match cur_rev with [] -> true | h :: _ -> dt.line > h.end_line) ->
            let acc2 = flush acc in
            loop rest (Some d) None [] 0 0 0 false acc2
        | Some { kind = Doc _; _ } when cur_rev = [] ->
            loop rest (Some d) None [] 0 0 0 false acc
        | Some { kind = Doc _; _ }
          when dt.line > (match cur_rev with h :: _ -> h.end_line | [] -> 0) ->
            let acc2 = flush acc in
            loop rest (Some d) None [] 0 0 0 false acc2
        | _ ->
            if cur_rev = [] then
              loop rest (Some d) None [] 0 0 0 false acc
            else
              loop rest pending_doc cur_doc (dt :: cur_rev) p_depth b_depth
                let_in_depth in_rhs acc)
    | t :: rest
      when p_depth = 0 && b_depth = 0 && let_in_depth = 0 && is_item_start t.kind
           && not (prev_expects_expr cur_rev)
           && not
                ((t.kind = Lident "type"
                 && match cur_rev with
                    | [ { kind = Lident ("module" | "class"); _ } ] -> true
                    | _ -> false)
                || (t.kind = Lident "open"
                   && match cur_rev with
                      | [ { kind = Lident "let"; _ } ] -> true
                      | _ -> false)) ->
        let acc2 = flush acc in
        loop rest None pending_doc [ t ] 0 0 0 false acc2
    | t :: rest ->
        let p_depth2 =
          match t.kind with
          | Punct ("(" | "[" | "{") -> p_depth + 1
          | Punct (")" | "]" | "}") -> max 0 (p_depth - 1)
          | _ -> p_depth
        in
        let b_depth2 =
          match t.kind with
          | Lident ("struct" | "sig" | "object" | "begin") -> b_depth + 1
          | Lident "end" -> max 0 (b_depth - 1)
          | _ -> b_depth
        in
        let in_rhs2, let_in_depth2 =
          match t.kind with
          | Punct "=" when p_depth = 0 && b_depth = 0 && not in_rhs ->
              (true, 0)
          | Lident "let" | Binding_op ("let*" | "let+")
            when (in_rhs || p_depth > 0 || b_depth > 0)
                 && (match rest with { kind = Punct ")"; _ } :: _ -> false | _ -> true) ->
              (in_rhs, let_in_depth + 1)
          | Lident "in" when let_in_depth > 0 -> (in_rhs, let_in_depth - 1)
          | _ -> (in_rhs, let_in_depth)
        in
        loop rest pending_doc cur_doc (t :: cur_rev) p_depth2 b_depth2
          let_in_depth2 in_rhs2 acc
  in
  loop toks None None [] 0 0 0 false []

(** Splits a token list on a top-level delimiter predicate (depth 0).
    @param pred Predicate identifying separator tokens at depth 0.
    @param toks Token slice to split.
    @return List of sub-slices between matching separators. *)
let split_top_level pred toks =
  let rec loop ts p_depth b_depth cur acc =
    match ts with
    | [] -> List.rev (List.rev cur :: acc)
    | t :: rest when p_depth = 0 && b_depth = 0 && pred t ->
        loop rest 0 0 [] (List.rev cur :: acc)
    | t :: rest ->
        let p2 =
          match t.kind with
          | Punct ("(" | "[" | "{") -> p_depth + 1
          | Punct (")" | "]" | "}") -> max 0 (p_depth - 1)
          | _ -> p_depth
        in
        let b2 =
          match t.kind with
          | Lident ("struct" | "sig" | "object" | "begin") -> b_depth + 1
          | Lident "end" -> max 0 (b_depth - 1)
          | _ -> b_depth
        in
        loop rest p2 b2 (t :: cur) acc
  in
  loop toks 0 0 [] []

(** Checks record field documentation inside [{ ... }] braces.
    @param file File path for diagnostics.
    @param type_name Enclosing type or constructor name.
    @param inside_toks Tokens strictly inside [{ ... }].
    @return Violations for any undocumented record fields. *)
let check_record_fields ~file ~type_name inside_toks =
  let rec attach_trailing_docs ts cur all =
    match ts with
    | [] ->
        let final = List.rev cur in
        List.rev (if final = [] then all else final :: all)
    | ({ kind = Punct ";"; end_line; _ } as semi)
      :: ({ kind = Doc _; line; _ } as doc_t)
      :: rest
      when line = end_line ->
        attach_trailing_docs rest [] (List.rev (doc_t :: semi :: cur) :: all)
    | ({ kind = Punct ";"; _ } as semi) :: rest ->
        attach_trailing_docs rest [] (List.rev (semi :: cur) :: all)
    | t :: rest -> attach_trailing_docs rest (t :: cur) all
  in
  let groups = attach_trailing_docs inside_toks [] [] in
  List.filter_map
    (fun grp ->
      let has_doc =
        List.exists
          (fun t ->
            match t.kind with
            | Doc d -> String.trim d <> ""
            | _ -> false)
          grp
      in
      let field_tok_opt =
        List.find_opt
          (fun t ->
            match t.kind with
            | Lident w when w <> "mutable" -> true
            | _ -> false)
          grp
      in
      match (field_tok_opt, has_doc) with
      | Some ft, false ->
          let fname = match ft.kind with Lident w -> w | _ -> "<field>" in
          Some
            {
              file;
              line = ft.line;
              col = ft.col;
              message =
                Printf.sprintf "Missing docstring for record field '%s.%s'"
                  type_name fname;
            }
      | _ -> None)
    groups

(** Checks variant constructor documentation on a sum type RHS.
    @param file File path for diagnostics.
    @param type_name Enclosing sum type name.
    @param rhs_toks Tokens after top-level [=] of the type declaration.
    @return Violations for undocumented variant constructors or inline record fields. *)
let check_variant_ctors ~file ~type_name rhs_toks =
  let arms =
    split_top_level
      (fun t -> match t.kind with Punct "|" -> true | _ -> false)
      rhs_toks
  in
  let non_empty_arms =
    List.filter
      (fun arm ->
        List.exists
          (fun t -> match t.kind with Uident _ -> true | _ -> false)
          arm)
      arms
  in
  (* Carry doc comments right before [|] at the end of the preceding slice into the next arm. *)
  let rec shift_leading_docs prev_doc arms_in acc =
    match arms_in with
    | [] -> List.rev acc
    | arm :: rest ->
        let rev_arm = List.rev arm in
        let trailing_for_next, kept_rev =
          match rev_arm with
          | ({ kind = Doc _; _ } as dt)
            :: (({ kind = Uident _; _ } as head_rem) :: _ as rem)
            when rest <> [] && dt.line > head_rem.end_line ->
              (Some dt, rem)
          | ({ kind = Doc _; _ } as dt) :: [] when rest <> [] -> (Some dt, [])
          | _ -> (None, rev_arm)
        in
        let full_arm =
          match prev_doc with
          | Some pd -> pd :: List.rev kept_rev
          | None -> List.rev kept_rev
        in
        shift_leading_docs trailing_for_next rest (full_arm :: acc)
  in
  let initial_doc =
    match arms with
    | first :: _ :: _
      when not
             (List.exists
                (fun t -> match t.kind with Uident _ -> true | _ -> false)
                first) ->
        List.find_opt
          (fun t -> match t.kind with Doc _ -> true | _ -> false)
          first
    | _ -> None
  in
  let normalized = shift_leading_docs initial_doc non_empty_arms [] in
  List.concat_map
    (fun arm ->
      let ctor_opt =
        List.find_opt
          (fun t -> match t.kind with Uident _ -> true | _ -> false)
          arm
      in
      let top_docs =
        let rec scan ts depth acc =
          match ts with
          | [] -> acc
          | { kind = Punct "{"; _ } :: r -> scan r (depth + 1) acc
          | { kind = Punct "}"; _ } :: r -> scan r (max 0 (depth - 1)) acc
          | { kind = Doc d; _ } :: r when depth = 0 && String.trim d <> "" ->
              scan r depth true
          | _ :: r -> scan r depth acc
        in
        scan arm 0 false
      in
      let ctor_err =
        match (ctor_opt, top_docs) with
        | Some ct, false ->
            let cname = match ct.kind with Uident u -> u | _ -> "<Ctor>" in
            [
              {
                file;
                line = ct.line;
                col = ct.col;
                message =
                  Printf.sprintf "Missing docstring for constructor '%s.%s'"
                    type_name cname;
              };
            ]
        | _ -> []
      in
      (* Check inline record fields if [of { ... }] is present. *)
      let rec find_inline_brace ts =
        match ts with
        | { kind = Lident "of"; _ } :: { kind = Punct "{"; _ } :: rest ->
            let rec collect rs depth acc =
              match rs with
              | [] -> List.rev acc
              | { kind = Punct "}"; _ } :: _ when depth = 0 -> List.rev acc
              | ({ kind = Punct "{"; _ } as x) :: r ->
                  collect r (depth + 1) (x :: acc)
              | ({ kind = Punct "}"; _ } as x) :: r ->
                  collect r (depth - 1) (x :: acc)
              | x :: r -> collect r depth (x :: acc)
            in
            Some (collect rest 0 [])
        | _ :: r -> find_inline_brace r
        | [] -> None
      in
      let inline_errs =
        match (ctor_opt, find_inline_brace arm) with
        | Some ct, Some inside ->
            let cname = match ct.kind with Uident u -> u | _ -> type_name in
            check_record_fields ~file ~type_name:(type_name ^ "." ^ cname) inside
        | _ -> []
      in
      ctor_err @ inline_errs)
    normalized

(** Extracts parameter names from a function header token slice (between binding name and [=]).
    @param header_toks Tokens strictly between the function identifier and [=] (or [->]).
    @return Ordered list of parameter names requiring [@param] tags. *)
let extract_let_params header_toks =
  (* Drop trailing [: ret_type] annotation at depth 0 if present. *)
  let without_ret =
    let rec drop_colon ts depth acc =
      match ts with
      | [] -> List.rev acc
      | { kind = Punct ":"; _ } :: _ when depth = 0 -> List.rev acc
      | ({ kind = Punct ("(" | "[" | "{"); _ } as t) :: r ->
          drop_colon r (depth + 1) (t :: acc)
      | ({ kind = Punct (")" | "]" | "}"); _ } as t) :: r ->
          drop_colon r (max 0 (depth - 1)) (t :: acc)
      | t :: r -> drop_colon r depth (t :: acc)
    in
    drop_colon header_toks 0 []
  in
  let rec parse ps acc =
    match ps with
    | [] -> List.rev acc
    | { kind = (Label name | Opt_label name); _ }
      :: { kind = Punct "("; _ }
      :: rest ->
        let rec skip_paren rs d =
          match rs with
          | [] -> []
          | { kind = Punct ")"; _ } :: rem when d = 0 -> rem
          | { kind = Punct "("; _ } :: rem -> skip_paren rem (d + 1)
          | { kind = Punct ")"; _ } :: rem -> skip_paren rem (d - 1)
          | _ :: rem -> skip_paren rem d
        in
        parse (skip_paren rest 0) (name :: acc)
    | { kind = (Label name | Opt_label name); _ }
      :: { kind = Lident _; _ }
      :: rest ->
        parse rest (name :: acc)
    | { kind = (Label name | Opt_label name); _ } :: rest ->
        parse rest (name :: acc)
    | { kind = Punct ("~" | "?"); _ }
      :: { kind = Punct "("; _ }
      :: { kind = Lident name; _ }
      :: rest ->
        let rec skip_paren rs d =
          match rs with
          | [] -> []
          | { kind = Punct ")"; _ } :: rem when d = 0 -> rem
          | { kind = Punct "("; _ } :: rem -> skip_paren rem (d + 1)
          | { kind = Punct ")"; _ } :: rem -> skip_paren rem (d - 1)
          | _ :: rem -> skip_paren rem d
        in
        parse (skip_paren rest 0) (name :: acc)
    | { kind = Punct "("; _ } :: { kind = Punct ")"; _ } :: rest ->
        parse rest ("()" :: acc)
    | { kind = Punct "("; _ }
      :: { kind = Lident "module"; _ }
      :: { kind = Uident mname; _ }
      :: rest ->
        let rec skip_paren rs d =
          match rs with
          | [] -> []
          | { kind = Punct ")"; _ } :: rem when d = 0 -> rem
          | { kind = Punct "("; _ } :: rem -> skip_paren rem (d + 1)
          | { kind = Punct ")"; _ } :: rem -> skip_paren rem (d - 1)
          | _ :: rem -> skip_paren rem d
        in
        parse (skip_paren rest 0) (mname :: acc)
    | { kind = Punct "("; _ } :: rest ->
        let rec collect_paren rs d inner =
          match rs with
          | [] -> (List.rev inner, [])
          | { kind = Punct ")"; _ } :: rem when d = 0 -> (List.rev inner, rem)
          | ({ kind = Punct "("; _ } as t) :: rem ->
              collect_paren rem (d + 1) (t :: inner)
          | ({ kind = Punct ")"; _ } as t) :: rem ->
              collect_paren rem (d - 1) (t :: inner)
          | t :: rem -> collect_paren rem d (t :: inner)
        in
        let inner, rem = collect_paren rest 0 [] in
        let pname =
          match inner with
          | { kind = Punct ")"; _ } :: _ | [] -> "()"
          | { kind = Lident w; _ } :: _ -> w
          | _ -> "_arg"
        in
        parse rem (pname :: acc)
    | { kind = Lident w; _ } :: rest -> parse rest (w :: acc)
    | _ :: rest -> parse rest acc
  in
  parse without_ret []

(** Validates `@param` and `@return` tags for a function or method with known parameter names.
    @param file File path for diagnostics.
    @param line 1-based line number of the function/method.
    @param col 1-based column number of the function/method.
    @param kind_label Construct label (e.g., ["function"] or ["method"]).
    @param name Identifier of the function/method.
    @param params Extracted parameter names.
    @param require_return Whether [@return] is required even if [params] is empty (e.g., methods).
    @param doc Attached docstring text.
    @return List of violations for missing parameter or return documentation. *)
let check_callable_doc ~file ~line ~col ~kind_label ~name ~params ~require_return doc =
  let doc_params = extract_doc_params doc in
  let param_errs =
    List.filter_map
      (fun p ->
        let matched =
          List.exists
            (fun dp ->
              String.equal dp p
              || (String.equal p "()" && String.equal dp "unit")
              || (String.length p > 1 && p.[0] = '_'
                 && String.equal dp (String.sub p 1 (String.length p - 1))))
            doc_params
        in
        if matched then None
        else
          Some
            {
              file;
              line;
              col;
              message =
                Printf.sprintf "Missing '@param %s' in docstring for %s '%s'" p
                  kind_label name;
            })
      params
  in
  let need_ret = require_return || params <> [] in
  let ret_errs =
    if need_ret && not (has_return_tag doc) then
      [
        {
          file;
          line;
          col;
          message =
            Printf.sprintf "Missing '@return' in docstring for %s '%s'"
              kind_label name;
        };
      ]
    else []
  in
  param_errs @ ret_errs

(** Recursively checks structure or signature items inside a file or module block.
    @param file File path for diagnostics.
    @param toks Token stream of the structure/signature body.
    @return List of documentation coverage violations. *)
let rec check_items ~file toks =
  let items = split_items toks in
  List.concat_map (check_single_item ~file) items

(** Checks a single top-level or module-level item and any nested blocks.
    @param file File path for diagnostics.
    @param item Pair [(leading_doc, item_toks)].
    @return List of violations for the item. *)
and check_single_item ~file (leading_doc, item_toks) =
  match item_toks with
  | [] | [ { kind = Punct ";;"; _ } ] -> []
  | { kind = Lident ("open" | "include"); _ } :: _ -> []
  | ({ kind = Lident "exception"; _ } as kw) :: rest -> (
      let ename =
        match rest with
        | { kind = Uident u; _ } :: _ -> u
        | _ -> "<exception>"
      in
      match leading_doc with
      | Some d when String.trim d <> "" -> []
      | _ ->
          [
            {
              file;
              line = kw.line;
              col = kw.col;
              message = Printf.sprintf "Missing docstring for exception '%s'" ename;
            };
          ])
  | ({ kind = Lident "module"; _ } as kw) :: rest ->
      let mname =
        match rest with
        | { kind = Lident "type"; _ } :: { kind = Uident u; _ } :: _ -> u
        | { kind = Uident u; _ } :: _ -> u
        | _ -> "<module>"
      in
      let head_err =
        match leading_doc with
        | Some d when String.trim d <> "" -> []
        | _ ->
            [
              {
                file;
                line = kw.line;
                col = kw.col;
                message = Printf.sprintf "Missing docstring for module '%s'" mname;
              };
            ]
      in
      let rec check_nested ts acc =
        match ts with
        | [] -> acc
        | { kind = Lident ("struct" | "sig"); _ } :: rem ->
            let rec grab rs d inner =
              match rs with
              | [] -> (List.rev inner, [])
              | { kind = Lident "end"; _ } :: tail when d = 0 ->
                  (List.rev inner, tail)
              | ({ kind = Lident ("struct" | "sig" | "object" | "begin"); _ } as x)
                :: tail ->
                  grab tail (d + 1) (x :: inner)
              | ({ kind = Lident "end"; _ } as x) :: tail ->
                  grab tail (d - 1) (x :: inner)
              | x :: tail -> grab tail d (x :: inner)
            in
            let body, tail = grab rem 0 [] in
            check_nested tail (acc @ check_items ~file body)
        | _ :: rem -> check_nested rem acc
      in
      head_err @ check_nested rest []
  | ({ kind = Lident "type"; _ } as kw) :: _ ->
      let decls =
        split_top_level
          (fun t -> match t.kind with Lident "and" -> true | _ -> false)
          item_toks
      in
      List.concat_map
        (fun (idx, decl) ->
          let doc_opt, clean_decl =
            if idx = 0 then (leading_doc, decl)
            else
              let d_found =
                List.find_map
                  (fun t -> match t.kind with Doc d -> Some d | _ -> None)
                  decl
              in
              (d_found, decl)
          in
          let anchor =
            match clean_decl with h :: _ -> h | [] -> kw
          in
          let before_eq, after_eq =
            let rec split_eq ts d bef =
              match ts with
              | [] -> (List.rev bef, [])
              | { kind = Punct "="; _ } :: r when d = 0 -> (List.rev bef, r)
              | ({ kind = Punct ("(" | "[" | "{"); _ } as x) :: r ->
                  split_eq r (d + 1) (x :: bef)
              | ({ kind = Punct (")" | "]" | "}"); _ } as x) :: r ->
                  split_eq r (max 0 (d - 1)) (x :: bef)
              | x :: r -> split_eq r d (x :: bef)
            in
            split_eq clean_decl 0 []
          in
          let tname =
            match
              List.rev
                (List.filter_map
                   (fun t ->
                     match t.kind with
                     | Lident w when w <> "type" && w <> "nonrec" && w <> "and" ->
                         Some w
                     | _ -> None)
                   before_eq)
            with
            | n :: _ -> n
            | [] -> "<type>"
          in
          (* Note: docstring before [=] on an [and] decl also counts. *)
          let doc_final =
            match doc_opt with
            | Some _ as s -> s
            | None ->
                List.find_map
                  (fun t -> match t.kind with Doc d -> Some d | _ -> None)
                  before_eq
          in
          let head_err =
            match doc_final with
            | Some d when String.trim d <> "" -> []
            | _ ->
                [
                  {
                    file;
                    line = anchor.line;
                    col = anchor.col;
                    message = Printf.sprintf "Missing docstring for type '%s'" tname;
                  };
                ]
          in
          let rhs_clean =
            match after_eq with
            | { kind = Lident "private"; _ } :: r -> r
            | r -> r
          in
          let body_errs =
            match rhs_clean with
            | { kind = Punct "{"; _ } :: rest_brace ->
                let rec take_brace ts d acc =
                  match ts with
                  | [] -> List.rev acc
                  | { kind = Punct "}"; _ } :: _ when d = 0 -> List.rev acc
                  | ({ kind = Punct "{"; _ } as x) :: r ->
                      take_brace r (d + 1) (x :: acc)
                  | ({ kind = Punct "}"; _ } as x) :: r ->
                      take_brace r (d - 1) (x :: acc)
                  | x :: r -> take_brace r d (x :: acc)
                in
                check_record_fields ~file ~type_name:tname
                  (take_brace rest_brace 0 [])
            | { kind = Punct "|"; _ } :: _ ->
                check_variant_ctors ~file ~type_name:tname rhs_clean
            | { kind = Uident _; _ } :: { kind = Punct "."; _ } :: _ -> []
            | { kind = Uident _; _ } :: _ ->
                check_variant_ctors ~file ~type_name:tname rhs_clean
            | _ -> []
          in
          head_err @ body_errs)
        (List.mapi (fun i d -> (i, d)) decls)
  | ({ kind = Lident ("val" | "external"); _ } as kw) :: rest ->
      let vname, after_colon =
        let rec find_colon ts name_acc =
          match ts with
          | [] -> (name_acc, [])
          | { kind = Punct ":"; _ } :: r -> (name_acc, r)
          | { kind = Lident w; _ } :: r when name_acc = "<val>" ->
              find_colon r w
          | { kind = (Punct op | Binding_op op); _ } :: r
            when name_acc = "<val>" && op <> "(" && op <> ")" ->
              find_colon r op
          | _ :: r -> find_colon r name_acc
        in
        find_colon rest "<val>"
      in
      let sig_toks =
        (* Strip [= "prim"] on external declarations and leading ['a .] quantifiers. *)
        let before_eq =
          let rec up_to_eq ts d acc =
            match ts with
            | [] -> List.rev acc
            | { kind = Punct "="; _ } :: _ when d = 0 -> List.rev acc
            | ({ kind = Punct ("(" | "[" | "{"); _ } as x) :: r ->
                up_to_eq r (d + 1) (x :: acc)
            | ({ kind = Punct (")" | "]" | "}"); _ } as x) :: r ->
                up_to_eq r (max 0 (d - 1)) (x :: acc)
            | x :: r -> up_to_eq r d (x :: acc)
          in
          up_to_eq after_colon 0 []
        in
        let rec drop_poly ts =
          match ts with
          | { kind = Tyvar _; _ } :: r -> drop_poly r
          | { kind = Punct "."; _ } :: r -> r
          | _ -> before_eq
        in
        drop_poly before_eq
      in
      let arrow_parts =
        split_top_level
          (fun t -> match t.kind with Punct "->" -> true | _ -> false)
          sig_toks
      in
      (match leading_doc with
      | None ->
          [
            {
              file;
              line = kw.line;
              col = kw.col;
              message = Printf.sprintf "Missing docstring for val '%s'" vname;
            };
          ]
      | Some d when String.trim d = "" ->
          [
            {
              file;
              line = kw.line;
              col = kw.col;
              message = Printf.sprintf "Empty docstring for val '%s'" vname;
            };
          ]
      | Some d ->
          let n_arrows = List.length arrow_parts - 1 in
          if n_arrows <= 0 then []
          else
            let param_slots =
              List.filteri (fun idx _ -> idx < n_arrows) arrow_parts
            in
            let doc_params = extract_doc_params d in
            let count_err =
              if List.length doc_params < n_arrows then
                [
                  {
                    file;
                    line = kw.line;
                    col = kw.col;
                    message =
                      Printf.sprintf
                        "Val '%s' has %d parameter(s) in signature but only %d '@param' tag(s)"
                        vname n_arrows (List.length doc_params);
                  };
                ]
              else []
            in
            let label_errs =
              List.filter_map
                (fun slot ->
                  match slot with
                  | { kind = (Label lbl | Opt_label lbl); _ } :: _ ->
                      if List.exists (String.equal lbl) doc_params then None
                      else
                        Some
                          {
                            file;
                            line = kw.line;
                            col = kw.col;
                            message =
                              Printf.sprintf
                                "Missing '@param %s' in docstring for val '%s'"
                                lbl vname;
                          }
                  | _ -> None)
                param_slots
            in
            let ret_err =
              if has_return_tag d then []
              else
                [
                  {
                    file;
                    line = kw.line;
                    col = kw.col;
                    message =
                      Printf.sprintf "Missing '@return' in docstring for val '%s'"
                        vname;
                  };
                ]
            in
            count_err @ label_errs @ ret_err)
  | ({ kind = Lident "class"; _ } as kw) :: rest ->
      let is_class_type =
        match rest with { kind = Lident "type"; _ } :: _ -> true | _ -> false
      in
      let cname, after_name =
        let rec find_name ts =
          match ts with
          | { kind = Lident w; _ } :: r
            when w <> "type" && w <> "virtual" ->
              (w, r)
          | _ :: r -> find_name r
          | [] -> ("<class>", [])
        in
        find_name rest
      in
      let before_eq, after_eq =
        let rec split_delim ts d bef =
          match ts with
          | [] -> (List.rev bef, [])
          | { kind = Punct "="; _ } :: r when d = 0 -> (List.rev bef, r)
          | ({ kind = Punct ("(" | "[" | "{"); _ } as x) :: r ->
              split_delim r (d + 1) (x :: bef)
          | ({ kind = Punct (")" | "]" | "}"); _ } as x) :: r ->
              split_delim r (max 0 (d - 1)) (x :: bef)
          | x :: r -> split_delim r d (x :: bef)
        in
        split_delim after_name 0 []
      in
      let cparams =
        if is_class_type then [] else extract_let_params before_eq
      in
      let class_head_errs =
        match leading_doc with
        | None ->
            [
              {
                file;
                line = kw.line;
                col = kw.col;
                message = Printf.sprintf "Missing docstring for class '%s'" cname;
              };
            ]
        | Some d when String.trim d = "" ->
            [
              {
                file;
                line = kw.line;
                col = kw.col;
                message = Printf.sprintf "Empty docstring for class '%s'" cname;
              };
            ]
        | Some d ->
            if cparams = [] then []
            else
              let doc_params = extract_doc_params d in
              List.filter_map
                (fun p ->
                  if
                    List.exists
                      (fun dp ->
                        String.equal dp p
                        || (String.equal p "()" && String.equal dp "unit"))
                      doc_params
                  then None
                  else
                    Some
                      {
                        file;
                        line = kw.line;
                        col = kw.col;
                        message =
                          Printf.sprintf
                            "Missing '@param %s' in docstring for class '%s'" p
                            cname;
                      })
                cparams
      in
      (* Inspect [object ... end] body for val and method docstrings. *)
      let obj_toks =
        let rec find_obj ts =
          match ts with
          | { kind = Lident "object"; _ } :: rem ->
              let rec grab rs d acc =
                match rs with
                | [] -> List.rev acc
                | { kind = Lident "end"; _ } :: _ when d = 0 -> List.rev acc
                | ({ kind = Lident ("object" | "struct" | "sig" | "begin"); _ }
                  as x)
                  :: r ->
                    grab r (d + 1) (x :: acc)
                | ({ kind = Lident "end"; _ } as x) :: r ->
                    grab r (d - 1) (x :: acc)
                | x :: r -> grab r d (x :: acc)
              in
              grab rem 0 []
          | _ :: r -> find_obj r
          | [] -> []
        in
        find_obj (if after_eq <> [] then after_eq else before_eq)
      in
      let check_obj_items otoks =
        let rec scan ts cur_doc p_d b_d acc =
          match ts with
          | [] -> List.rev acc
          | { kind = Doc d; _ } :: r when p_d = 0 && b_d = 0 ->
              scan r (Some d) 0 0 acc
          | ({ kind = Lident "val"; _ } as vt) :: r when p_d = 0 && b_d = 0 ->
              let vname =
                match r with
                | { kind = Lident "mutable"; _ } :: { kind = Lident n; _ } :: _ ->
                    n
                | { kind = Lident n; _ } :: _ -> n
                | _ -> "<val>"
              in
              let err =
                match cur_doc with
                | Some d when String.trim d <> "" -> []
                | _ ->
                    [
                      {
                        file;
                        line = vt.line;
                        col = vt.col;
                        message =
                          Printf.sprintf
                            "Missing docstring for instance val '%s.%s'" cname
                            vname;
                      };
                    ]
              in
              scan r None 0 0 (List.rev_append err acc)
          | ({ kind = Lident "method"; _ } as mt) :: r when p_d = 0 && b_d = 0 ->
              let mname, after_mname =
                let rec skip_mods xs =
                  match xs with
                  | { kind = Lident ("private" | "virtual"); _ } :: rem ->
                      skip_mods rem
                  | { kind = Lident n; _ } :: rem -> (n, rem)
                  | _ -> ("<method>", xs)
                in
                skip_mods r
              in
              let mheader =
                let rec up_to_eq xs d hacc =
                  match xs with
                  | [] -> List.rev hacc
                  | { kind = Punct "="; _ } :: _ when d = 0 -> List.rev hacc
                  | { kind = Lident ("method" | "val" | "initializer" | "inherit"); _ } :: _
                    when d = 0 ->
                      List.rev hacc
                  | ({ kind = Punct ("(" | "[" | "{"); _ } as x) :: rem ->
                      up_to_eq rem (d + 1) (x :: hacc)
                  | ({ kind = Punct (")" | "]" | "}"); _ } as x) :: rem ->
                      up_to_eq rem (max 0 (d - 1)) (x :: hacc)
                  | x :: rem -> up_to_eq rem d (x :: hacc)
                in
                up_to_eq after_mname 0 []
              in
              let mparams =
                if is_class_type then [] else extract_let_params mheader
              in
              let errs =
                match cur_doc with
                | None ->
                    [
                      {
                        file;
                        line = mt.line;
                        col = mt.col;
                        message =
                          Printf.sprintf "Missing docstring for method '%s#%s'"
                            cname mname;
                      };
                    ]
                | Some d when String.trim d = "" ->
                    [
                      {
                        file;
                        line = mt.line;
                        col = mt.col;
                        message =
                          Printf.sprintf "Empty docstring for method '%s#%s'"
                            cname mname;
                      };
                    ]
                | Some d ->
                    check_callable_doc ~file ~line:mt.line ~col:mt.col
                      ~kind_label:"method" ~name:(cname ^ "#" ^ mname)
                      ~params:mparams ~require_return:true d
              in
              scan r None 0 0 (List.rev_append errs acc)
          | t :: r ->
              let p2 =
                match t.kind with
                | Punct ("(" | "[" | "{") -> p_d + 1
                | Punct (")" | "]" | "}") -> max 0 (p_d - 1)
                | _ -> p_d
              in
              let b2 =
                match t.kind with
                | Lident ("struct" | "sig" | "object" | "begin") -> b_d + 1
                | Lident "end" -> max 0 (b_d - 1)
                | _ -> b_d
              in
              scan r cur_doc p2 b2 acc
        in
        scan otoks None 0 0 []
      in
      class_head_errs @ check_obj_items obj_toks
  | ({ kind = Lident "let"; _ } as kw) :: _ ->
      (* Split top-level [let ... and ...] bindings where local [let..in] depth is 0. *)
      let split_let_bindings toks_in =
        let rec loop ts p_d b_d li_d in_rhs cur acc =
          match ts with
          | [] -> List.rev (List.rev cur :: acc)
          | ({ kind = Lident "and"; _ } as t) :: r
            when p_d = 0 && b_d = 0 && li_d = 0 && in_rhs ->
              loop r 0 0 0 false [ t ] (List.rev cur :: acc)
          | t :: r ->
              let p2 =
                match t.kind with
                | Punct ("(" | "[" | "{") -> p_d + 1
                | Punct (")" | "]" | "}") -> max 0 (p_d - 1)
                | _ -> p_d
              in
              let b2 =
                match t.kind with
                | Lident ("struct" | "sig" | "object" | "begin") -> b_d + 1
                | Lident "end" -> max 0 (b_d - 1)
                | _ -> b_d
              in
              let rhs2, li2 =
                match t.kind with
                | Punct "=" when p_d = 0 && b_d = 0 && not in_rhs -> (true, 0)
                | Lident "let" | Binding_op ("let*" | "let+")
                  when (in_rhs || p_d > 0 || b_d > 0)
                       && (match r with { kind = Punct ")"; _ } :: _ -> false | _ -> true) ->
                    (in_rhs, li_d + 1)
                | Lident "in" when li_d > 0 -> (in_rhs, li_d - 1)
                | _ -> (in_rhs, li_d)
              in
              loop r p2 b2 li2 rhs2 (t :: cur) acc
        in
        loop toks_in 0 0 0 false [] []
      in
      let raw_bindings = split_let_bindings item_toks in
      (* Shift trailing Doc token at end of binding i to be the leading doc of binding i+1. *)
      let rec pair_docs prev_doc bs acc =
        match bs with
        | [] -> List.rev acc
        | b :: rest ->
            let rev_b = List.rev b in
            let next_doc, clean_rev =
              match rev_b with
              | { kind = Doc d; _ } :: rem when rest <> [] -> (Some d, rem)
              | _ -> (None, rev_b)
            in
            pair_docs next_doc rest ((prev_doc, List.rev clean_rev) :: acc)
      in
      let bindings = pair_docs leading_doc raw_bindings [] in
      List.concat_map
        (fun (bdoc, btoks) ->
          let anchor = match btoks with h :: _ -> h | [] -> kw in
          let before_eq, after_eq =
            let rec split_eq ts d bef =
              match ts with
              | [] -> (List.rev bef, [])
              | { kind = Punct "="; _ } :: r when d = 0 -> (List.rev bef, r)
              | ({ kind = Punct ("(" | "[" | "{"); _ } as x) :: r ->
                  split_eq r (d + 1) (x :: bef)
              | ({ kind = Punct (")" | "]" | "}"); _ } as x) :: r ->
                  split_eq r (max 0 (d - 1)) (x :: bef)
              | x :: r -> split_eq r d (x :: bef)
            in
            split_eq btoks 0 []
          in
          let strip_kw =
            match before_eq with
            | { kind = Lident ("let" | "and"); _ }
              :: { kind = Lident "rec"; _ }
              :: r ->
                r
            | { kind = Lident ("let" | "and"); _ } :: r -> r
            | r -> r
          in
          let is_unit_entry, fname, param_header =
            match strip_kw with
            | [ { kind = Punct "("; _ }; { kind = Punct ")"; _ } ] ->
                (true, "()", [])
            | { kind = Punct "("; _ }
              :: { kind = (Punct op | Binding_op op); _ }
              :: { kind = Punct ")"; _ }
              :: r ->
                (false, op, r)
            | { kind = Lident n; _ } :: r -> (false, n, r)
            | _ -> (false, "<let>", [])
          in
          let rhs_fun_params, is_rhs_function =
            match after_eq with
            | { kind = Lident "fun"; _ } :: r ->
                let rec up_to_arrow ts d acc =
                  match ts with
                  | [] -> List.rev acc
                  | { kind = Punct "->"; _ } :: _ when d = 0 -> List.rev acc
                  | ({ kind = Punct ("(" | "[" | "{"); _ } as x) :: rem ->
                      up_to_arrow rem (d + 1) (x :: acc)
                  | ({ kind = Punct (")" | "]" | "}"); _ } as x) :: rem ->
                      up_to_arrow rem (max 0 (d - 1)) (x :: acc)
                  | x :: rem -> up_to_arrow rem d (x :: acc)
                in
                (extract_let_params (up_to_arrow r 0 []), false)
            | { kind = Lident "function"; _ } :: _ -> ([], true)
            | _ -> ([], false)
          in
          let all_params = extract_let_params param_header @ rhs_fun_params in
          match bdoc with
          | None ->
              [
                {
                  file;
                  line = anchor.line;
                  col = anchor.col;
                  message = Printf.sprintf "Missing docstring for let '%s'" fname;
                };
              ]
          | Some d when String.trim d = "" ->
              [
                {
                  file;
                  line = anchor.line;
                  col = anchor.col;
                  message = Printf.sprintf "Empty docstring for let '%s'" fname;
                };
              ]
          | Some d ->
              if is_unit_entry then []
              else if is_rhs_function && all_params = [] then
                let p_err =
                  if extract_doc_params d = [] then
                    [
                      {
                        file;
                        line = anchor.line;
                        col = anchor.col;
                        message =
                          Printf.sprintf
                            "Missing '@param' in docstring for function '%s'"
                            fname;
                      };
                    ]
                  else []
                in
                let r_err =
                  if has_return_tag d then []
                  else
                    [
                      {
                        file;
                        line = anchor.line;
                        col = anchor.col;
                        message =
                          Printf.sprintf
                            "Missing '@return' in docstring for function '%s'"
                            fname;
                      };
                    ]
                in
                p_err @ r_err
              else
                check_callable_doc ~file ~line:anchor.line ~col:anchor.col
                  ~kind_label:"function" ~name:fname ~params:all_params
                  ~require_return:false d)
        bindings
  | _ -> []

(** Audits a single OCaml source or interface string for documentation and safety compliance.
    @param is_mli Whether the input represents an [.mli] interface file.
    @param file Logical file path used in diagnostic messages.
    @param content Full UTF-8 text of the OCaml file.
    @return Ordered list of [violation] records (empty when 100% compliant). *)
let check_source ~is_mli ~file content =
  let _ = is_mli in
  let toks = lex_source content in
  let forbidden_errs = check_forbidden ~file toks in
  match toks with
  | { kind = Doc d; _ } :: rest when String.trim d <> "" ->
      forbidden_errs @ check_items ~file rest
  | first :: _ ->
      {
        file;
        line = first.line;
        col = first.col;
        message = "Missing top-of-file module docstring '(** ... *)'";
      }
      :: (forbidden_errs @ check_items ~file toks)
  | [] ->
      [
        {
          file;
          line = 1;
          col = 1;
          message = "Empty file missing top-of-file module docstring '(** ... *)'";
        };
      ]

(** Recursively collects [.ml] and [.mli] file paths from a file or directory root.
    @param root File or directory path to walk.
    @return Deterministically sorted list of OCaml source/interface paths. *)
let rec collect_ocaml_files root =
  if not (Sys.file_exists root) then []
  else if Sys.is_directory root then
    let base = Filename.basename root in
    if String.equal base "_build" || (String.length base > 0 && base.[0] = '.')
    then []
    else
      let entries = Sys.readdir root |> Array.to_list |> List.sort String.compare in
      List.concat_map
        (fun entry -> collect_ocaml_files (Filename.concat root entry))
        entries
  else if
    (Filename.check_suffix root ".ml" || Filename.check_suffix root ".mli")
    && not (Filename.check_suffix root ".pp.ml")
    && not (Filename.check_suffix root ".pp.mli")
  then [ root ]
  else []

(** Reads the full byte contents of a file safely.
    @param path Filesystem path to read.
    @return [Ok contents] on success or [Error detail] on IO error. *)
let read_file_safe path =
  try
    let ic = open_in_bin path in
    let len = in_channel_length ic in
    let s = really_input_string ic len in
    close_in ic;
    Ok s
  with Sys_error msg -> Error msg

(** Counts unique [(file, line, col)] construct anchors across a violation list.
    @param vs Violation list to deduplicate.
    @return Number of distinct source locations with at least one violation. *)
let count_unique_anchors vs =
  let keys =
    List.map (fun v -> Printf.sprintf "%s:%d:%d" v.file v.line v.col) vs
    |> List.sort_uniq String.compare
  in
  List.length keys

(** Counts all documentable constructs in [content] by auditing a doc-stripped token stream.
    @param file Logical file path.
    @param content Raw OCaml source text.
    @return Total number of documentable constructs (at least [1] for the file header). *)
let count_documentable_items ~file content =
  let toks = lex_source content in
  let stripped =
    List.filter
      (fun t -> match t.kind with Doc _ -> false | _ -> true)
      toks
  in
  let item_vs = check_items ~file stripped in
  1 + count_unique_anchors item_vs

(** Computes documentation coverage statistics across file or directory paths.
    @param paths File or directory paths to scan recursively (defaults to [["lib"; "bin"; "tools"]] when empty).
    @return [Ok stats] on success or [Error detail] when a path is missing or unreadable. *)
let compute_stats paths =
  let roots = if paths = [] then [ "lib"; "bin"; "tools" ] else paths in
  let missing_roots =
    List.filter (fun r -> not (Sys.file_exists r)) roots
  in
  match missing_roots with
  | r :: _ -> Error ("Path does not exist: " ^ r)
  | [] -> (
      let files = List.concat_map collect_ocaml_files roots in
      let rec loop fs total_acc viol_acc =
        match fs with
        | [] ->
            let violations = List.rev viol_acc in
            let total_items = max 1 total_acc in
            let bad_items =
              if violations = [] then 0
              else max 1 (min total_items (count_unique_anchors violations))
            in
            let documented_items =
              if files = [] then 1 else max 0 (total_items - bad_items)
            in
            let raw_pct =
              if files = [] then 100.0
              else
                100.0 *. float_of_int documented_items
                /. float_of_int total_items
            in
            let percentage =
              if violations <> [] && raw_pct >= 100.0 then 99.99 else raw_pct
            in
            Ok
              {
                files_checked = List.length files;
                total_items = (if files = [] then 0 else total_items);
                documented_items = (if files = [] then 0 else documented_items);
                violations;
                percentage;
              }
        | f :: rest -> (
            match read_file_safe f with
            | Error msg -> Error (f ^ ": " ^ msg)
            | Ok content ->
                let is_mli = Filename.check_suffix f ".mli" in
                let vs = check_source ~is_mli ~file:f content in
                let n_items = count_documentable_items ~file:f content in
                loop rest (total_acc + n_items) (List.rev_append vs viol_acc))
      in
      loop files 0 [])

(** Audits a list of file or directory paths and returns an exit code ([0] on success, [1] on violations, [2] on usage/IO error).
    @param paths File or directory paths to scan recursively for [.ml] and [.mli] files.
    @return Process exit code. *)
let run paths =
  match compute_stats paths with
  | Error detail ->
      Printf.eprintf "[DOC-CHECK ERROR] %s\x0a%!" detail;
      2
  | Ok st ->
      if st.violations <> [] then (
        List.iter
          (fun v ->
            Printf.eprintf "%s:%d:%d: [DOC-COVERAGE] %s\x0a%!" v.file v.line
              v.col v.message)
          st.violations;
        Printf.eprintf
          "[DOC-CHECK FAILED] %d documentation/safety violation(s) across %d file(s) (%.2f%% doc coverage).\x0a%!"
          (List.length st.violations) st.files_checked st.percentage;
        1)
      else (
        Printf.printf
          "[DOC-CHECK PASS] 100.00%% doc coverage verified across %d file(s).\x0a%!"
          st.files_checked;
        0)

(** Entrypoint when invoked as [check_doc_coverage.exe]. *)
let () =
  if Array.length Sys.argv > 0 && Filename.check_suffix Sys.argv.(0) "check_doc_coverage.exe"
  then
    let args =
      Array.to_list (Array.sub Sys.argv 1 (Array.length Sys.argv - 1))
    in
    exit (run args)
