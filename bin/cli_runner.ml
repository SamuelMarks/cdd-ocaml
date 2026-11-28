(** Pure capability-injected command runner executing parsed [Cli_args.command] requests. *)

open Cdd_ocaml
open Result_syntax

(** Explicit I/O capability table injected by `Main` (real OS stdio/files) or tests (in-memory buffers). *)
type io = {
  read_file : string -> (string, string) result;  (** Reads full file contents or returns OS error detail. *)
  write_file : string -> string -> (unit, string) result;  (** Writes full file contents or returns OS error detail. *)
  read_stdin : unit -> (string, string) result;  (** Reads full standard input stream or returns error detail. *)
  write_stdout : string -> unit;  (** Appends text to standard output. *)
  write_stderr : string -> unit;  (** Appends diagnostic text to standard error. *)
}

(** Reads a file in binary mode, capturing [Sys_error] as [Error msg].
    @param path Filesystem path to read.
    @return [Ok contents] or [Error detail]. *)
let os_read_file path =
  try Ok (In_channel.with_open_bin path In_channel.input_all)
  with Sys_error detail -> Error detail

(** Writes a file in binary mode, capturing [Sys_error] as [Error msg].
    @param path Destination filesystem path.
    @param content Full byte string to write.
    @return [Ok ()] or [Error detail]. *)
let os_write_file path content =
  try
    Ok
      (Out_channel.with_open_bin path (fun oc ->
           Out_channel.output_string oc content))
  with Sys_error detail -> Error detail

(** Standard OS filesystem and stdio capability implementation used by the `cdd-ocaml` binary. *)
let default_io =
  {
    read_file = os_read_file;
    write_file = os_write_file;
    read_stdin = (fun () -> Ok (In_channel.input_all In_channel.stdin));
    write_stdout =
      (fun s ->
        Out_channel.output_string Out_channel.stdout s;
        Out_channel.flush Out_channel.stdout);
    write_stderr =
      (fun s ->
        Out_channel.output_string Out_channel.stderr s;
        Out_channel.flush Out_channel.stderr);
  }

(** Reads an [Cli_args.input_spec] using [io], wrapping OS errors in [Error.File_io_error].
    @param io Capability record.
    @param spec Input source selector.
    @return [Ok content] or [Error File_io_error]. *)
let read_input io spec =
  match spec with
  | Cli_args.Stdin -> (
      match io.read_stdin () with
      | Ok s -> Ok s
      | Error detail ->
          Error
            (Error.make (Error.File_io_error { path = "<stdin>"; detail })))
  | Cli_args.File_in path -> (
      match io.read_file path with
      | Ok s -> Ok s
      | Error detail ->
          Error (Error.make (Error.File_io_error { path; detail })))

(** Writes [content] to an [Cli_args.output_spec] using [io], wrapping OS errors in [Error.File_io_error].
    @param io Capability record.
    @param spec Output destination selector.
    @param content Output payload string.
    @return [Ok ()] or [Error File_io_error]. *)
let write_output io spec content =
  match spec with
  | Cli_args.Stdout ->
      io.write_stdout content;
      if not (String.ends_with ~suffix:"\x0a" content) then
        io.write_stdout "\x0a";
      Ok ()
  | Cli_args.File_out path -> (
      match io.write_file path content with
      | Ok () -> Ok ()
      | Error detail ->
          Error (Error.make (Error.File_io_error { path; detail })))

(** Maps an [Error.t] to its CLI exit code (`2` for usage/IO errors, `1` for domain/drift errors).
    @param err Structured SDK/CLI error.
    @return Non-zero exit code (`1` or `2`). *)
let exit_code_of_error (err : Error.t) =
  match err.kind with
  | Error.Cli_usage_error _ | Error.File_io_error _ -> 2
  | _ -> 1

(** Checks whether a filesystem path targets an OCaml [.mli] interface file.
    @param path Filesystem path to inspect.
    @return [true] when [path] ends with [".mli"]. *)
let is_mli_path path = Filename.check_suffix path ".mli"

(** Executes a parsed [Cli_args.command] returning `Ok ()` or `Error Error.t`.
    @param io Injected I/O capabilities.
    @param cmd Parsed CLI command.
    @return [Ok ()] on completion or [Error err]. *)
let execute_command io cmd =
  match cmd with
  | Cli_args.Help ->
      io.write_stdout Cli_args.usage_text;
      Ok ()
  | Cli_args.Version ->
      io.write_stdout ("cdd-ocaml " ^ Cdd_ocaml.version ^ "\x0a");
      Ok ()
  | Cli_args.From_json
      { input; output; flavor; mode; root_name; with_codecs; standalone } ->
      let is_mli =
        match output with
        | Cli_args.File_out p -> is_mli_path p
        | Cli_args.Stdout -> false
      in
      let* json_src = read_input io input in
      let* ocaml_code =
        Cdd_ocaml.json_to_ocaml ~is_mli ~mode ~flavor ~root_name ~with_codecs
          ~standalone json_src
      in
      write_output io output ocaml_code
  | Cli_args.To_json { input; output; format; target_name; pretty } ->
      let* ocaml_src = read_input io input in
      let* json_out =
        Cdd_ocaml.ocaml_to_json ~format ?target_name ~pretty ocaml_src
      in
      write_output io output json_out
  | Cli_args.Gen_codecs { input; output; in_place; target_name; standalone } ->
      let out_mli =
        match output with
        | Cli_args.File_out p -> is_mli_path p
        | Cli_args.Stdout -> false
      in
      let in_mli =
        match input with
        | Cli_args.File_in p -> is_mli_path p
        | Cli_args.Stdin -> false
      in
      let is_mli = out_mli || in_mli in
      let* ocaml_src = read_input io input in
      let* emitted =
        if in_place then
          let* cst = Cst_parser.parse ocaml_src in
          let* bundle = Udt_to_json.extract_schema ?target_name cst in
          let+ synced_cst =
            Patcher.sync_cst
              ~options:
                {
                  Patcher.default_options with
                  is_mli = Some is_mli;
                  sync_codecs = true;
                  standalone;
                }
              bundle cst
          in
          Cst_printer.print synced_cst
        else
          Cdd_ocaml.generate_codecs ~is_mli ?target_name ~standalone ocaml_src
      in
      write_output io output emitted
  | Cli_args.Sync
      {
        json_file;
        ocaml_file;
        dest;
        flavor;
        mode;
        target_name;
        sync_codecs;
        standalone;
      } -> (
      let out_mli =
        match dest with
        | Cli_args.Sync_output p -> is_mli_path p
        | _ -> false
      in
      let is_mli_opt =
        if is_mli_path ocaml_file || out_mli then Some true else None
      in
      let* json_src = read_input io json_file in
      let* ocaml_src = read_input io (Cli_args.File_in ocaml_file) in
      let* updated =
        Cdd_ocaml.sync_ocaml ?is_mli:is_mli_opt ~mode ?flavor ?target_name
          ~sync_codecs ~standalone ~json_source:json_src ocaml_src
      in
      match dest with
      | Cli_args.Sync_stdout -> write_output io Cli_args.Stdout updated
      | Cli_args.Sync_output out_path ->
          write_output io (Cli_args.File_out out_path) updated
      | Cli_args.Sync_in_place ->
          write_output io (Cli_args.File_out ocaml_file) updated
      | Cli_args.Sync_check ->
          if String.equal ocaml_src updated then Ok ()
          else
            Error (Error.make (Error.Drift_detected { path = ocaml_file })))

(** Executes raw CLI arguments (excluding executable name) against [io] and returns a deterministic process exit code.
    @param io Injected filesystem and stdio capability record.
    @param argv Raw CLI arguments after `Sys.argv.(0)`.
    @return Exit code: `0` on success, `1` on domain or `--check` drift error, `2` on CLI usage or I/O error. *)
let run ~io argv =
  let res =
    let* cmd = Cli_args.parse argv in
    execute_command io cmd
  in
  match res with
  | Ok () -> 0
  | Error err ->
      io.write_stderr ("Error: " ^ Error.to_string err ^ "\x0a");
      exit_code_of_error err

(** Reads `Sys.argv` and executes [run ~io:default_io], returning the resulting exit code.
    @param () Unit argument.
    @return Process exit code (`0`, `1`, or `2`). *)
let run_sys_argv () =
  let args =
    Array.sub Sys.argv 1 (Array.length Sys.argv - 1) |> Array.to_list
  in
  run ~io:default_io args
