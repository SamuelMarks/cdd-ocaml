(** Lossless Concrete Syntax Tree printer reconstructing exact byte-for-byte OCaml source text. *)

(** Serializes a [Cst.source_file] back to its exact original (or surgically patched) OCaml source text.
    @param file Lossless CST source file.
    @return Reconstructed OCaml source string. *)
val print : Cst.source_file -> string

(** Serializes a single [Cst.structure_item] node to its exact OCaml source slice.
    @param item CST structure/signature item.
    @return Reconstructed OCaml item string. *)
val print_item : Cst.structure_item -> string
