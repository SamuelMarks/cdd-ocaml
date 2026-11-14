(** Zero-dependency RFC 8259 JSON abstract syntax tree, parser, serializer, and typed accessors. *)

open Result_syntax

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
let rec equal a b =
  match (a, b) with
  | Null, Null -> true
  | Bool x, Bool y -> Bool.equal x y
  | Int x, Int y -> Int.equal x y
  | Float x, Float y -> Float.equal x y
  | String x, String y -> String.equal x y
  | Array xs, Array ys -> List.equal equal xs ys
  | Object xs, Object ys ->
      List.equal
        (fun (k1, v1) (k2, v2) -> String.equal k1 k2 && equal v1 v2)
        xs ys
  | _, _ -> false

(** Mutable cursor state for the RFC 8259 scanner/parser. *)
type cursor = {
  source_name : string;  (** Stream name for diagnostics. *)
  src : string;  (** Full input string. *)
  len : int;  (** Byte length of [src]. *)
  mutable pos : Span.position;  (** Current byte/line/col cursor. *)
}

(** Builds a [Span.t] from [start_pos] to the cursor's current position.
    @param cur Active scanner cursor.
    @param start_pos Inclusive starting cursor position.
    @return Constructed [Span.t]. *)
let span_from cur start_pos =
  Span.make ~source_name:cur.source_name ~start_pos ~end_pos:cur.pos

(** Creates a lexical [Error.t] spanning from [start_pos] to [cur.pos].
    @param cur Active scanner cursor.
    @param start_pos Inclusive starting position of the invalid lexeme.
    @param message Human-readable error message.
    @return [Error err] value. *)
let lex_err cur start_pos message =
  Error (Error.make ~span:(span_from cur start_pos) (Error.Json_lex_error { message }))

(** Creates a syntactic [Error.t] spanning from [start_pos] to [cur.pos].
    @param cur Active scanner cursor.
    @param start_pos Inclusive starting position of the unexpected construct.
    @param expected Expected grammar construct.
    @param found Actual construct or token encountered.
    @return [Error err] value. *)
let parse_err cur start_pos ~expected ~found =
  Error
    (Error.make ~span:(span_from cur start_pos)
       (Error.Json_parse_error { expected; found }))

(** Advances [cur] by one character when not at EOF.
    @param cur Active scanner cursor.
    @return Consumed character. *)
let consume_char cur =
  let ch = cur.src.[cur.pos.offset] in
  cur.pos <- Span.advance_char cur.pos ch;
  ch

(** Skips RFC 8259 insignificant whitespace (space, tab, LF, CR).
    @param cur Active scanner cursor.
    @return Unit. *)
let rec skip_ws cur =
  if cur.pos.offset < cur.len then
    match cur.src.[cur.pos.offset] with
    | ' ' | '\x09' | '\x0a' | '\x0d' ->
        let _ = consume_char cur in
        skip_ws cur
    | _ -> ()

(** Decodes a single hexadecimal digit character into [[0..15]].
    @param ch Candidate hex character.
    @return [Some v] for valid hex digits, else [None]. *)
let hex_val ch =
  if ch >= '0' && ch <= '9' then Some (Char.code ch - Char.code '0')
  else if ch >= 'a' && ch <= 'f' then Some (Char.code ch - Char.code 'a' + 10)
  else if ch >= 'A' && ch <= 'F' then Some (Char.code ch - Char.code 'A' + 10)
  else None

(** Reads exactly 4 hexadecimal digits for a [uXXXX] hex escape sequence.
    @param cur Active scanner cursor.
    @param start_pos Starting position of the escape sequence.
    @return [Ok code_unit] in [[0x0000..0xFFFF]] or [Error lex_err]. *)
let read_hex4 cur start_pos =
  if cur.pos.offset + 4 > cur.len then
    lex_err cur start_pos "Truncated \x5cuXXXX hex escape"
  else
    let d0 = hex_val (consume_char cur) in
    let d1 = hex_val (consume_char cur) in
    let d2 = hex_val (consume_char cur) in
    let d3 = hex_val (consume_char cur) in
    match (d0, d1, d2, d3) with
    | Some a, Some b, Some c, Some d ->
        Ok ((a lsl 12) lor (b lsl 8) lor (c lsl 4) lor d)
    | _ -> lex_err cur start_pos "Invalid hexadecimal digit in \x5cuXXXX escape"

(** Parses a JSON string literal assuming the opening quote is at [cur.pos].
    @param cur Active scanner cursor positioned at ['"'].
    @return [Ok decoded_utf8] or [Error err]. *)
let parse_string_lit cur =
  let start_pos = cur.pos in
  let _ = consume_char cur in
  let buf = Buffer.create 32 in
  let rec loop () =
    if cur.pos.offset >= cur.len then
      lex_err cur start_pos "Unterminated JSON string literal"
    else
      let ch = consume_char cur in
      if Char.equal ch '\x22' then Ok (Buffer.contents buf)
      else if Char.code ch < 0x20 then
        lex_err cur start_pos "Unescaped control character in JSON string"
      else if Char.equal ch '\x5c' then
        if cur.pos.offset >= cur.len then
          lex_err cur start_pos "Unterminated escape in JSON string"
        else
          let esc = consume_char cur in
          match esc with
          | '\x22' ->
              Buffer.add_char buf '\x22';
              loop ()
          | '\x5c' ->
              Buffer.add_char buf '\x5c';
              loop ()
          | '/' ->
              Buffer.add_char buf '/';
              loop ()
          | 'b' ->
              Buffer.add_char buf '\x08';
              loop ()
          | 'f' ->
              Buffer.add_char buf '\x0c';
              loop ()
          | 'n' ->
              Buffer.add_char buf '\x0a';
              loop ()
          | 'r' ->
              Buffer.add_char buf '\x0d';
              loop ()
          | 't' ->
              Buffer.add_char buf '\x09';
              loop ()
          | 'u' -> (
              let* u1 = read_hex4 cur start_pos in
              if u1 >= 0xD800 && u1 <= 0xDBFF then
                if
                  cur.pos.offset + 2 <= cur.len
                  && Char.equal cur.src.[cur.pos.offset] '\x5c'
                  && Char.equal cur.src.[cur.pos.offset + 1] 'u'
                then (
                  let _ = consume_char cur in
                  let _ = consume_char cur in
                  let* u2 = read_hex4 cur start_pos in
                  if u2 >= 0xDC00 && u2 <= 0xDFFF then (
                    let codepoint =
                      0x10000 + ((u1 - 0xD800) lsl 10) + (u2 - 0xDC00)
                    in
                    Buffer.add_utf_8_uchar buf (Uchar.of_int codepoint);
                    loop ())
                  else
                    lex_err cur start_pos
                      "Invalid UTF-16 low surrogate in JSON string")
                else
                  lex_err cur start_pos
                    "Missing UTF-16 low surrogate after high surrogate"
              else if u1 >= 0xDC00 && u1 <= 0xDFFF then
                lex_err cur start_pos "Unexpected lone UTF-16 low surrogate"
              else (
                Buffer.add_utf_8_uchar buf (Uchar.of_int u1);
                loop ()))
          | _ -> lex_err cur start_pos "Invalid JSON escape character"
      else (
        Buffer.add_char buf ch;
        loop ())
  in
  loop ()

(** Checks whether [ch] is an ASCII decimal digit ['0'..'9'].
    @param ch Character to inspect.
    @return [true] for ['0'..'9']. *)
let is_digit ch = ch >= '0' && ch <= '9'

(** Consumes one or more consecutive ASCII digits.
    @param cur Active scanner cursor.
    @return Number of digits consumed. *)
let consume_digits cur =
  let count = ref 0 in
  while cur.pos.offset < cur.len && is_digit cur.src.[cur.pos.offset] do
    let _ = consume_char cur in
    incr count
  done;
  !count

(** Parses an RFC 8259 JSON number starting at [cur.pos].
    @param cur Active scanner cursor positioned at ['-'] or ['0'..'9'].
    @return [Ok (Int n | Float f)] or [Error lex_err]. *)
let parse_number cur =
  let start_pos = cur.pos in
  let start_off = start_pos.offset in
  if Char.equal cur.src.[cur.pos.offset] '-' then ignore (consume_char cur);
  if cur.pos.offset >= cur.len || not (is_digit cur.src.[cur.pos.offset]) then
    lex_err cur start_pos "Expected digit after '-' in JSON number"
  else
    let first_digit = consume_char cur in
    let leading_zero_invalid =
      Char.equal first_digit '0'
      && cur.pos.offset < cur.len
      && is_digit cur.src.[cur.pos.offset]
    in
    if leading_zero_invalid then
      lex_err cur start_pos "Leading zeros are not permitted in JSON numbers"
    else (
      if not (Char.equal first_digit '0') then ignore (consume_digits cur);
      let is_float = ref false in
      let frac_ok =
        if cur.pos.offset < cur.len && Char.equal cur.src.[cur.pos.offset] '.'
        then (
          is_float := true;
          let _ = consume_char cur in
          consume_digits cur > 0)
        else true
      in
      if not frac_ok then
        lex_err cur start_pos "Expected digit after decimal point in JSON number"
      else
        let exp_ok =
          if
            cur.pos.offset < cur.len
            && (Char.equal cur.src.[cur.pos.offset] 'e'
               || Char.equal cur.src.[cur.pos.offset] 'E')
          then (
            is_float := true;
            let _ = consume_char cur in
            if
              cur.pos.offset < cur.len
              && (Char.equal cur.src.[cur.pos.offset] '+'
                 || Char.equal cur.src.[cur.pos.offset] '-')
            then ignore (consume_char cur);
            consume_digits cur > 0)
          else true
        in
        if not exp_ok then
          lex_err cur start_pos "Expected digit in JSON exponent"
        else
          let raw =
            String.sub cur.src start_off (cur.pos.offset - start_off)
          in
          if not !is_float then
            match int_of_string_opt raw with
            | Some n -> Ok (Int n)
            | None ->
                let f = float_of_string raw in
                if Float.is_finite f then Ok (Float f)
                else lex_err cur start_pos "Numeric literal overflows finite float"
          else
            let f = float_of_string raw in
            if Float.is_finite f then Ok (Float f)
            else lex_err cur start_pos "Numeric literal overflows finite float")

(** Parses an exact keyword literal ([null], [true], [false]).
    @param cur Active scanner cursor.
    @param kw Expected keyword text.
    @param value Resulting JSON value on match.
    @return [Ok value] or [Error lex_err]. *)
let parse_literal cur kw value =
  let start_pos = cur.pos in
  let klen = String.length kw in
  if
    cur.pos.offset + klen <= cur.len
    && String.equal (String.sub cur.src cur.pos.offset klen) kw
  then (
    cur.pos <- Span.advance_string cur.pos kw;
    Ok value)
  else lex_err cur start_pos ("Invalid JSON literal, expected '" ^ kw ^ "'")

(** Recursively parses a single JSON value from [cur].
    @param cur Active scanner cursor.
    @return [Ok value] or [Error err]. *)
let rec parse_value cur =
  skip_ws cur;
  if cur.pos.offset >= cur.len then
    parse_err cur cur.pos ~expected:"JSON value" ~found:"EOF"
  else
    match cur.src.[cur.pos.offset] with
    | 'n' -> parse_literal cur "null" Null
    | 't' -> parse_literal cur "true" (Bool true)
    | 'f' -> parse_literal cur "false" (Bool false)
    | '\x22' ->
        let+ s = parse_string_lit cur in
        String s
    | '[' -> parse_array cur
    | '{' -> parse_object cur
    | ch when Char.equal ch '-' || is_digit ch -> parse_number cur
    | ch ->
        let start_pos = cur.pos in
        let _ = consume_char cur in
        parse_err cur start_pos ~expected:"JSON value"
          ~found:(String.make 1 ch)

(** Parses a JSON array starting at ['['].
    @param cur Active scanner cursor positioned at ['['].
    @return [Ok (Array items)] or [Error err]. *)
and parse_array cur =
  let open_pos = cur.pos in
  let _ = consume_char cur in
  skip_ws cur;
  if cur.pos.offset < cur.len && Char.equal cur.src.[cur.pos.offset] ']' then (
    let _ = consume_char cur in
    Ok (Array []))
  else
    let rec loop acc =
      let* item = parse_value cur in
      skip_ws cur;
      if cur.pos.offset >= cur.len then
        parse_err cur open_pos ~expected:"',' or ']'" ~found:"EOF"
      else
        match cur.src.[cur.pos.offset] with
        | ',' ->
            let _ = consume_char cur in
            loop (item :: acc)
        | ']' ->
            let _ = consume_char cur in
            Ok (Array (List.rev (item :: acc)))
        | ch ->
            let p = cur.pos in
            let _ = consume_char cur in
            parse_err cur p ~expected:"',' or ']'" ~found:(String.make 1 ch)
    in
    loop []

(** Parses a JSON object starting at ['{'].
    @param cur Active scanner cursor positioned at ['{'].
    @return [Ok (Object members)] or [Error err]. *)
and parse_object cur =
  let open_pos = cur.pos in
  let _ = consume_char cur in
  skip_ws cur;
  if cur.pos.offset < cur.len && Char.equal cur.src.[cur.pos.offset] '}' then (
    let _ = consume_char cur in
    Ok (Object []))
  else
    let rec loop acc =
      skip_ws cur;
      if cur.pos.offset >= cur.len then
        parse_err cur open_pos ~expected:"object key string" ~found:"EOF"
      else if not (Char.equal cur.src.[cur.pos.offset] '\x22') then
        let p = cur.pos in
        let ch = consume_char cur in
        parse_err cur p ~expected:"object key string" ~found:(String.make 1 ch)
      else
        let* key = parse_string_lit cur in
        skip_ws cur;
        if cur.pos.offset >= cur.len then
          parse_err cur open_pos ~expected:"':'" ~found:"EOF"
        else if not (Char.equal cur.src.[cur.pos.offset] ':') then
          let p = cur.pos in
          let ch = consume_char cur in
          parse_err cur p ~expected:"':'" ~found:(String.make 1 ch)
        else (
          let _ = consume_char cur in
          let* value = parse_value cur in
          skip_ws cur;
          if cur.pos.offset >= cur.len then
            parse_err cur open_pos ~expected:"',' or '}'" ~found:"EOF"
          else
            match cur.src.[cur.pos.offset] with
            | ',' ->
                let _ = consume_char cur in
                loop ((key, value) :: acc)
            | '}' ->
                let _ = consume_char cur in
                Ok (Object (List.rev ((key, value) :: acc)))
            | ch ->
                let p = cur.pos in
                let _ = consume_char cur in
                parse_err cur p ~expected:"',' or '}'"
                  ~found:(String.make 1 ch))
    in
    loop []

(** Parses an RFC 8259 JSON document string into [t].
    @param source_name Optional stream label for [Span.t] diagnostics (defaults to ["<json>"]).
    @param input Raw UTF-8 JSON text.
    @return [Ok value] on valid JSON or [Error err] with exact byte/line/column span. *)
let parse ?(source_name = "<json>") input =
  let cur =
    {
      source_name;
      src = input;
      len = String.length input;
      pos = Span.initial_position;
    }
  in
  let* root = parse_value cur in
  skip_ws cur;
  if cur.pos.offset = cur.len then Ok root
  else
    let rem_pos = cur.pos in
    let ch = consume_char cur in
    parse_err cur rem_pos ~expected:"EOF" ~found:(String.make 1 ch)

(** Appends an RFC 8259 escaped JSON string literal (including quotes) to [buf].
    @param buf Destination buffer.
    @param s Raw UTF-8 string to escape.
    @return Unit. *)
let write_escaped_string buf s =
  Buffer.add_char buf '\x22';
  String.iter
    (fun ch ->
      match ch with
      | '\x22' -> Buffer.add_string buf "\x5c\x22"
      | '\x5c' -> Buffer.add_string buf "\x5c\x5c"
      | '\x08' -> Buffer.add_string buf "\x5cb"
      | '\x0c' -> Buffer.add_string buf "\x5cf"
      | '\x0a' -> Buffer.add_string buf "\x5cn"
      | '\x0d' -> Buffer.add_string buf "\x5cr"
      | '\x09' -> Buffer.add_string buf "\x5ct"
      | c when Char.code c < 0x20 ->
          Buffer.add_string buf (Printf.sprintf "\x5cu%04x" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.add_char buf '\x22'

(** Formats a float into valid RFC 8259 syntax (mapping non-finite floats to ["null"]).
    @param f Floating-point value.
    @return RFC 8259 compliant numeric string or ["null"]. *)
let format_float f =
  if not (Float.is_finite f) then "null"
  else
    let s = Printf.sprintf "%.17g" f in
    if String.contains s '.' || String.contains s 'e' then s else s ^ ".0"

(** Serializes a JSON value into compact or indented RFC 8259 text.
    @param pretty When [true], emits multi-line indented JSON (defaults to [false]).
    @param indent Spaces per indentation level when [pretty] is [true] (defaults to [2]).
    @param value JSON value to serialize.
    @return Valid RFC 8259 JSON string. *)
let to_string ?(pretty = false) ?(indent = 2) value =
  let step = max 0 indent in
  let buf = Buffer.create 128 in
  let add_indent depth =
    if pretty then Buffer.add_string buf (String.make (depth * step) ' ')
  in
  let rec emit depth v =
    match v with
    | Null -> Buffer.add_string buf "null"
    | Bool true -> Buffer.add_string buf "true"
    | Bool false -> Buffer.add_string buf "false"
    | Int n -> Buffer.add_string buf (Int.to_string n)
    | Float f -> Buffer.add_string buf (format_float f)
    | String s -> write_escaped_string buf s
    | Array [] -> Buffer.add_string buf "[]"
    | Array items ->
        Buffer.add_char buf '[';
        if pretty then Buffer.add_char buf '\x0a';
        List.iteri
          (fun idx item ->
            if idx > 0 then (
              Buffer.add_char buf ',';
              if pretty then Buffer.add_char buf '\x0a');
            add_indent (depth + 1);
            emit (depth + 1) item)
          items;
        if pretty then (
          Buffer.add_char buf '\x0a';
          add_indent depth);
        Buffer.add_char buf ']'
    | Object [] -> Buffer.add_string buf "{}"
    | Object fields ->
        Buffer.add_char buf '{';
        if pretty then Buffer.add_char buf '\x0a';
        List.iteri
          (fun idx (k, fv) ->
            if idx > 0 then (
              Buffer.add_char buf ',';
              if pretty then Buffer.add_char buf '\x0a');
            add_indent (depth + 1);
            write_escaped_string buf k;
            Buffer.add_string buf (if pretty then ": " else ":");
            emit (depth + 1) fv)
          fields;
        if pretty then (
          Buffer.add_char buf '\x0a';
          add_indent depth);
        Buffer.add_char buf '}'
  in
  emit 0 value;
  Buffer.contents buf

(** Pretty-prints compact JSON to a [Format.formatter].
    @param fmt Destination formatter.
    @param value JSON value to print.
    @return Unit. *)
let pp fmt value = Format.pp_print_string fmt (to_string ~pretty:false value)

(** Looks up the first property matching [key] inside a JSON [Object].
    @param key Property name to locate.
    @param value Candidate JSON value.
    @return [Some field_val] when [value] is [Object fields] containing [key], else [None]. *)
let member key value =
  match value with
  | Object fields -> (
      match List.find_opt (fun (k, _) -> String.equal k key) fields with
      | Some (_, v) -> Some v
      | None -> None)
  | _ -> None

(** Extracts a string payload when the JSON value is [String s].
    @param value Candidate JSON value.
    @return [Some s] for [String s], else [None]. *)
let to_string_opt value = match value with String s -> Some s | _ -> None

(** Extracts a boolean payload when the JSON value is [Bool b].
    @param value Candidate JSON value.
    @return [Some b] for [Bool b], else [None]. *)
let to_bool_opt value = match value with Bool b -> Some b | _ -> None

(** Extracts an integer payload when the JSON value is [Int n].
    @param value Candidate JSON value.
    @return [Some n] for [Int n], else [None]. *)
let to_int_opt value = match value with Int n -> Some n | _ -> None

(** Extracts a float payload from either [Float f] or [Int n].
    @param value Candidate JSON value.
    @return [Some f] for numeric JSON values, else [None]. *)
let to_float_opt value =
  match value with
  | Float f -> Some f
  | Int n -> Some (float_of_int n)
  | _ -> None

(** Extracts an array list when the JSON value is [Array xs].
    @param value Candidate JSON value.
    @return [Some xs] for [Array xs], else [None]. *)
let to_list_opt value = match value with Array xs -> Some xs | _ -> None

(** Extracts an association list when the JSON value is [Object fields].
    @param value Candidate JSON value.
    @return [Some fields] for [Object fields], else [None]. *)
let to_assoc_opt value =
  match value with Object fields -> Some fields | _ -> None
