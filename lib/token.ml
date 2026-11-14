(** Full-fidelity OCaml 5.5 lexical token representation with attached leading and trailing trivia. *)

(** Comprehensive OCaml 5.5 token classification. *)
type kind =
  | Kw_type  (** Keyword [type]. *)
  | Kw_and  (** Keyword [and]. *)
  | Kw_nonrec  (** Keyword [nonrec]. *)
  | Kw_rec  (** Keyword [rec]. *)
  | Kw_mutable  (** Keyword [mutable]. *)
  | Kw_of  (** Keyword [of]. *)
  | Kw_class  (** Keyword [class]. *)
  | Kw_object  (** Keyword [object]. *)
  | Kw_end  (** Keyword [end]. *)
  | Kw_val  (** Keyword [val]. *)
  | Kw_method  (** Keyword [method]. *)
  | Kw_inherit  (** Keyword [inherit]. *)
  | Kw_initializer  (** Keyword [initializer]. *)
  | Kw_private  (** Keyword [private]. *)
  | Kw_virtual  (** Keyword [virtual]. *)
  | Kw_let  (** Keyword [let]. *)
  | Kw_in  (** Keyword [in]. *)
  | Kw_fun  (** Keyword [fun]. *)
  | Kw_function  (** Keyword [function]. *)
  | Kw_match  (** Keyword [match]. *)
  | Kw_with  (** Keyword [with]. *)
  | Kw_module  (** Keyword [module]. *)
  | Kw_struct  (** Keyword [struct]. *)
  | Kw_sig  (** Keyword [sig]. *)
  | Kw_begin  (** Keyword [begin]. *)
  | Kw_open  (** Keyword [open]. *)
  | Kw_include  (** Keyword [include]. *)
  | Kw_external  (** Keyword [external]. *)
  | Kw_exception  (** Keyword [exception]. *)
  | Kw_true  (** Boolean literal keyword [true]. *)
  | Kw_false  (** Boolean literal keyword [false]. *)
  | Kw_other of string  (** Remaining OCaml 5.5 reserved keywords ([if], [then], [else], [effect], etc.). *)
  | Lident of string  (** Lowercase value/type/field/method identifier. *)
  | Uident of string  (** Capitalized module/constructor identifier. *)
  | Label of string  (** Labeled argument prefix [~label:]. *)
  | Opt_label of string  (** Optional argument prefix [?label:]. *)
  | Polymorphic_variant of string  (** Backtick polymorphic variant tag [`Tag]. *)
  | Int_lit of string  (** Raw integer literal text. *)
  | Float_lit of string  (** Raw floating-point literal text. *)
  | String_lit of string  (** Raw double-quoted string literal text. *)
  | Quoted_string_lit of string  (** Raw [{delim|...|delim}] quoted string literal text. *)
  | Char_lit of string  (** Raw single-quoted character literal text. *)
  | Lbrace  (** Opening brace [{]. *)
  | Rbrace  (** Closing brace [}]. *)
  | Lparen  (** Opening parenthesis [(]. *)
  | Rparen  (** Closing parenthesis [)]. *)
  | Lbracket  (** Opening left-bracket token. *)
  | Rbracket  (** Closing right-bracket token. *)
  | Lbracket_at  (** Item attribute opener token. *)
  | Lbracket_atat  (** Declaration attribute opener token. *)
  | Lbracket_atatat  (** Floating attribute opener token. *)
  | Colon  (** Single colon [:]. *)
  | Semicolon  (** Single semicolon [;]. *)
  | Double_semicolon  (** Double semicolon [;;]. *)
  | Comma  (** Comma [,]. *)
  | Dot  (** Dot [.]. *)
  | Equal  (** Single equals [=]. *)
  | Arrow  (** Right arrow [->]. *)
  | Bar  (** Vertical bar [|]. *)
  | Star  (** Asterisk [*]. *)
  | Quote  (** Single quote ['] introducing a type variable ['a]. *)
  | Hash  (** Hash [#] method-send or row-type sigil. *)
  | Question  (** Standalone question mark [?]. *)
  | Tilde  (** Standalone tilde [~]. *)
  | Binding_op of string  (** Binding operator ([let*], [let+], [and*], [and+]). *)
  | Infix_op of string  (** General infix or multi-character punctuation operator. *)
  | Prefix_op of string  (** Prefix operator ([!...], [~-...]). *)
  | Eof  (** End-of-file sentinel carrying trailing end-of-file trivia in [leading_trivia]. *)

(** Full-fidelity token owning its [leading_trivia], core [text], and same-line [trailing_trivia]. *)
type t = {
  kind : kind;  (** Syntactic category of the token. *)
  text : string;  (** Exact verbatim characters of the core token (empty for [Eof]). *)
  span : Span.t;  (** Byte/line/column span of [text] in the input source. *)
  leading_trivia : Trivia.t list;  (** Trivia preceding [text] after the previous token's newline. *)
  trailing_trivia : Trivia.t list;  (** Same-line trivia following [text] up to and including its first newline. *)
}

(** Classifies a raw lowercase OCaml word as either a specific keyword [kind] or [Lident word].
    @param word Raw identifier text scanned by the lexer.
    @return Corresponding keyword or [Lident] token [kind]. *)
let classify_word word =
  match word with
  | "type" -> Kw_type
  | "and" -> Kw_and
  | "nonrec" -> Kw_nonrec
  | "rec" -> Kw_rec
  | "mutable" -> Kw_mutable
  | "of" -> Kw_of
  | "class" -> Kw_class
  | "object" -> Kw_object
  | "end" -> Kw_end
  | "val" -> Kw_val
  | "method" -> Kw_method
  | "inherit" -> Kw_inherit
  | "initializer" -> Kw_initializer
  | "private" -> Kw_private
  | "virtual" -> Kw_virtual
  | "let" -> Kw_let
  | "in" -> Kw_in
  | "fun" -> Kw_fun
  | "function" -> Kw_function
  | "match" -> Kw_match
  | "with" -> Kw_with
  | "module" -> Kw_module
  | "struct" -> Kw_struct
  | "sig" -> Kw_sig
  | "begin" -> Kw_begin
  | "open" -> Kw_open
  | "include" -> Kw_include
  | "external" -> Kw_external
  | "exception" -> Kw_exception
  | "true" -> Kw_true
  | "false" -> Kw_false
  | w -> if Naming.is_ocaml_keyword w then Kw_other w else Lident w

(** Constructs a synthetic token for code generation or CST splicing.
    @param leading Optional leading trivia list (defaults to [[]]).
    @param trailing Optional trailing trivia list (defaults to [[]]).
    @param kind Syntactic category of the token.
    @param text Verbatim core text of the token.
    @return Synthetic [t] record. *)
let make_synthetic ?(leading = []) ?(trailing = []) kind text =
  {
    kind;
    text;
    span = Span.empty "<synthetic>";
    leading_trivia = leading;
    trailing_trivia = trailing;
  }

(** Renders a token including its [leading_trivia], [text], and [trailing_trivia].
    @param tok Token to render.
    @return Exact verbatim string slice owned by [tok]. *)
let to_string tok =
  Trivia.list_to_string tok.leading_trivia
  ^ tok.text
  ^ Trivia.list_to_string tok.trailing_trivia

(** Concatenates a sequence of tokens into their exact lossless source string.
    @param toks Ordered token list.
    @return Exact reconstructed source text. *)
let list_to_string toks =
  let buf = Buffer.create 256 in
  List.iter
    (fun tok ->
      List.iter (fun tr -> Buffer.add_string buf tr.Trivia.text) tok.leading_trivia;
      Buffer.add_string buf tok.text;
      List.iter (fun tr -> Buffer.add_string buf tr.Trivia.text) tok.trailing_trivia)
    toks;
  Buffer.contents buf
