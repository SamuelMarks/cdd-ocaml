(** Identifier normalization, snake_case conversion, and OCaml 5.5 reserved-keyword sanitization. *)

(** Complete table of OCaml 5.5 reserved keywords. *)
let ocaml_keywords =
  [
    "and";
    "as";
    "assert";
    "asr";
    "begin";
    "class";
    "constraint";
    "do";
    "done";
    "downto";
    "effect";
    "else";
    "end";
    "exception";
    "external";
    "false";
    "for";
    "fun";
    "function";
    "functor";
    "if";
    "in";
    "include";
    "inherit";
    "initializer";
    "land";
    "lazy";
    "let";
    "lor";
    "lsl";
    "lsr";
    "lxor";
    "match";
    "method";
    "mod";
    "module";
    "mutable";
    "new";
    "nonrec";
    "object";
    "of";
    "open";
    "or";
    "private";
    "rec";
    "sig";
    "struct";
    "then";
    "to";
    "true";
    "try";
    "type";
    "val";
    "virtual";
    "when";
    "while";
    "with";
  ]

(** Checks whether a raw identifier exactly matches an OCaml 5.5 reserved keyword.
    @param ident Candidate lowercase or operator identifier string.
    @return [true] when [ident] is an OCaml 5.5 reserved word. *)
let is_ocaml_keyword ident = List.exists (String.equal ident) ocaml_keywords

(** Classifies ASCII characters during camelCase / PascalCase / symbol splitting. *)
type char_class =
  | Upper  (** ASCII uppercase ['A'..'Z']. *)
  | Lower  (** ASCII lowercase ['a'..'z']. *)
  | Digit  (** ASCII digit ['0'..'9']. *)
  | Sep  (** Non-alphanumeric separator. *)

(** Classifies a single character into [char_class].
    @param ch Character to classify.
    @return Corresponding [char_class]. *)
let classify ch =
  if ch >= 'A' && ch <= 'Z' then Upper
  else if ch >= 'a' && ch <= 'z' then Lower
  else if ch >= '0' && ch <= '9' then Digit
  else Sep

(** Converts an arbitrary JSON property or schema title into a normalized [snake_case] stem.
    @param raw Arbitrary JSON key or title (e.g., ["firstName"], ["HTTPResponseCode"], ["$id"], ["0abc"]).
    @return Non-empty lowercase [snake_case] identifier stem (prior to keyword escaping). *)
let to_snake_case raw =
  let pre =
    if String.includes ~affix:"$" raw || String.includes ~affix:"@" raw then
      raw
      |> String.replace_all ~sub:"$" ~by:"_dollar_"
      |> String.replace_all ~sub:"@" ~by:"_at_"
    else raw
  in
  let n = String.length pre in
  let buf = Buffer.create (n + 8) in
  for i = 0 to n - 1 do
    let ch = pre.[i] in
    let cls = classify ch in
    match cls with
    | Sep ->
        if Buffer.length buf > 0
           && not (Char.equal (Buffer.nth buf (Buffer.length buf - 1)) '_')
        then Buffer.add_char buf '_'
    | Upper ->
        let need_underscore =
          if i = 0 then false
          else
            match classify pre.[i - 1] with
            | Lower | Digit -> true
            | Upper -> i + 1 < n && classify pre.[i + 1] = Lower
            | Sep -> false
        in
        if need_underscore then Buffer.add_char buf '_';
        Buffer.add_char buf (Char.lowercase_ascii ch)
    | Lower | Digit -> Buffer.add_char buf ch
  done;
  let trimmed =
    Buffer.contents buf
    |> String.drop_first_while (Char.equal '_')
    |> String.drop_last_while (Char.equal '_')
  in
  if String.is_empty trimmed then "field"
  else if classify trimmed.[0] = Digit then "f_" ^ trimmed
  else trimmed

(** Converts a raw JSON property or type name into a valid OCaml 5.5 value/field/type/class identifier.
    @param raw Raw JSON key or UDT name.
    @return Valid OCaml lowercase identifier with trailing ['_'] appended if [to_snake_case raw] is a keyword. *)
let sanitize_ocaml_ident raw =
  let stem = to_snake_case raw in
  if is_ocaml_keyword stem then stem ^ "_" else stem

(** Converts a raw UDT name into an idiomatic OCaml module identifier ([Upper_snake] / [Capitalized]).
    @param raw Raw JSON title or UDT name.
    @return Valid capitalized OCaml module name. *)
let sanitize_module_name raw = String.capitalize_ascii (to_snake_case raw)

(** Deduplicates candidate OCaml field names while preserving exact original JSON keys.
    @param json_keys Ordered list of raw JSON property names within a single object/UDT.
    @return Ordered list of pairs [(ocaml_ident, json_key)] guaranteed to have pairwise-distinct [ocaml_ident]s. *)
let deduplicate_field_names json_keys =
  let rec next_free used base idx =
    let candidate = Printf.sprintf "%s_%d" base idx in
    if List.exists (String.equal candidate) used then
      next_free used base (idx + 1)
    else candidate
  in
  let rec loop keys used acc =
    match keys with
    | [] -> List.rev acc
    | key :: rest ->
        let base = sanitize_ocaml_ident key in
        let chosen =
          if List.exists (String.equal base) used then next_free used base 2
          else base
        in
        loop rest (chosen :: used) ((chosen, key) :: acc)
  in
  loop json_keys [] []
