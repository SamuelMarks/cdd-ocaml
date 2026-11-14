(** Lossless full-fidelity OCaml 5.5 lexer preserving every byte of trivia and source text. *)

(** Tokenizes an OCaml 5.5 implementation or interface string into a lossless [Token.t list] ending with [Token.Eof].
    @param source_name Optional stream label for [Span.t] diagnostics (defaults to ["<ocaml>"]).
    @param input Full raw OCaml source string.
    @return [Ok tokens] (always non-empty, ending with [Token.Eof]) or [Error Ocaml_lex_error]. *)
val tokenize : ?source_name:string -> string -> (Token.t list, Error.t) result

(** Reconstructs the exact original source text from a lossless [Token.t list].
    @param tokens Token list produced by [tokenize].
    @return Verbatim source text. *)
val reconstruct : Token.t list -> string
