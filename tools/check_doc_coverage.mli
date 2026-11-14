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

(** Audits a single OCaml source or interface string for documentation and safety compliance.
    @param is_mli Whether the input represents an [.mli] interface file.
    @param file Logical file path used in diagnostic messages.
    @param content Full UTF-8 text of the OCaml file.
    @return Ordered list of [violation] records (empty when 100% compliant). *)
val check_source : is_mli:bool -> file:string -> string -> violation list

(** Computes documentation coverage statistics across file or directory paths.
    @param paths File or directory paths to scan recursively (defaults to [["lib"; "bin"; "tools"]] when empty).
    @return [Ok stats] on success or [Error detail] when a path is missing or unreadable. *)
val compute_stats : string list -> (stats, string) result

(** Audits a list of file or directory paths and returns an exit code ([0] on success, [1] on violations, [2] on usage/IO error).
    @param paths File or directory paths to scan recursively for [.ml] and [.mli] files.
    @return Process exit code. *)
val run : string list -> int
