(** Lossless-string-safe OCaml 5.5, Dune, Makefile, Windows batch, config, and Markdown formatter and format verifier. *)

(** Execution mode for [format_code]. *)
type mode =
  | Write  (** Rewrite non-canonical files in place and exit [0]. *)
  | Check  (** Verify all files match canonical formatting without modifying disk; exit [1] on drift. *)

(** Canonically formats an OCaml source/interface string while preserving string and quoted-string literals verbatim.
    @param content Raw OCaml [.ml] or [.mli] text.
    @return Formatted OCaml text with LF line endings, 2-space indentation, trimmed trailing spaces, and single final LF. *)
val format_ocaml_string : string -> string

(** Canonically formats a structured configuration, Makefile, or Markdown string.
    @param preserve_indent_tabs Keep leading tab indentation (required for Makefiles).
    @param preserve_md_breaks Keep intentional two-space Markdown hard line breaks.
    @param content Raw UTF-8 text.
    @return Canonically formatted UTF-8 text with LF line endings and single final LF. *)
val format_text_string :
  preserve_indent_tabs:bool -> preserve_md_breaks:bool -> string -> string

(** Canonically formats a Windows batch or PowerShell script with CRLF line endings.
    @param content Raw UTF-8 script text.
    @return Canonically formatted UTF-8 text with 2-space indentation, trimmed trailing spaces, and CRLF line endings. *)
val format_windows_script : string -> string

(** CLI entrypoint formatting or checking workspace files.
    @param argv Command-line arguments ([--write | --check] followed by optional target file/directory paths).
    @return Process exit code ([0] on pass/write, [1] on format drift in [--check], [2] on CLI/IO error). *)
val run : string list -> int
