(** Lossless full-fidelity OCaml 5.5 Concrete Syntax Tree parser. *)

(** Parses a pre-tokenized OCaml 5.5 token stream (ending with [Token.Eof]) into a [Cst.source_file].
    @param tokens Lossless token list produced by [Lexer.tokenize].
    @return [Ok source_file] or [Error Ocaml_parse_error] on unbalanced delimiters/blocks. *)
val parse_tokens : Token.t list -> (Cst.source_file, Error.t) result

(** Lexes and parses an OCaml 5.5 implementation or interface string into a lossless [Cst.source_file].
    @param source_name Optional stream label for [Span.t] diagnostics (defaults to ["<ocaml>"]).
    @param input Full raw OCaml source string.
    @return [Ok source_file] (satisfying [Cst_printer.print sf = input]) or [Error err]. *)
val parse : ?source_name:string -> string -> (Cst.source_file, Error.t) result

(** Parses a standalone OCaml type expression string into a [Cst.type_expr] node.
    @param input OCaml type syntax snippet (e.g., ["int option list"]).
    @return [Ok type_expr] or [Error err]. *)
val parse_type_string : string -> (Cst.type_expr, Error.t) result
