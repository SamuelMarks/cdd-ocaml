(** Pure capability-injected command runner executing parsed [Cli_args.command] requests. *)

(** Explicit I/O capability table injected by `Main` (real OS stdio/files) or tests (in-memory buffers). *)
type io = {
  read_file : string -> (string, string) result;  (** Reads full file contents or returns OS error detail. *)
  write_file : string -> string -> (unit, string) result;  (** Writes full file contents or returns OS error detail. *)
  read_stdin : unit -> (string, string) result;  (** Reads full standard input stream or returns error detail. *)
  write_stdout : string -> unit;  (** Appends text to standard output. *)
  write_stderr : string -> unit;  (** Appends diagnostic text to standard error. *)
}

(** Standard OS filesystem and stdio capability implementation used by the `cdd-ocaml` binary. *)
val default_io : io

(** Executes raw CLI arguments (excluding executable name) against [io] and returns a deterministic process exit code.
    @param io Injected filesystem and stdio capability record.
    @param argv Raw CLI arguments after `Sys.argv.(0)`.
    @return Exit code: `0` on success, `1` on domain or `--check` drift error, `2` on CLI usage or I/O error. *)
val run : io:io -> string list -> int

(** Reads `Sys.argv` and executes [run ~io:default_io], returning the resulting exit code.
    @param () Unit argument.
    @return Process exit code (`0`, `1`, or `2`). *)
val run_sys_argv : unit -> int
