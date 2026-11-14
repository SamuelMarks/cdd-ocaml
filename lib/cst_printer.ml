(** Lossless Concrete Syntax Tree printer reconstructing exact byte-for-byte OCaml source text. *)

(** Serializes a [Cst.source_file] back to its exact original (or surgically patched) OCaml source text.
    @param file Lossless CST source file.
    @return Reconstructed OCaml source string. *)
let print file = Token.list_to_string (Cst.source_file_tokens file)

(** Serializes a single [Cst.structure_item] node to its exact OCaml source slice.
    @param item CST structure/signature item.
    @return Reconstructed OCaml item string. *)
let print_item item = Token.list_to_string (Cst.structure_item_tokens item)
