(** Embeddable zero-dependency OCaml 5.5 [Json_runtime] AST, RFC 8259 parser/printer, and typed decoder helpers. *)

(** Emits the self-contained [module Json_runtime : sig ... end = struct ... end] implementation for [.ml] files.
    @param () Unit argument.
    @return Fully documented, strict-warning-clean OCaml 5.5 [Json_runtime] module source. *)
val emit_ml : unit -> string

(** Emits the self-contained [module Json_runtime : sig ... end] signature declaration for [.mli] files.
    @param () Unit argument.
    @return Fully documented OCaml 5.5 [Json_runtime] module signature source. *)
val emit_mli : unit -> string
