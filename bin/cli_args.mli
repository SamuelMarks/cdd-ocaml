(** Pure strongly-typed command-line argument parser for the [cdd-ocaml] CLI. *)

(** Input source selector (`-` or omitted for standard input, or a filesystem path). *)
type input_spec =
  | Stdin  (** Read from standard input. *)
  | File_in of string  (** Read from the specified filesystem path. *)

(** Output destination selector (`-` or omitted for standard output, or a filesystem path). *)
type output_spec =
  | Stdout  (** Write to standard output. *)
  | File_out of string  (** Write to the specified filesystem path. *)

(** Destination mode for `sync` operations. *)
type sync_dest =
  | Sync_stdout  (** Emit synchronized OCaml code to stdout. *)
  | Sync_output of string  (** Write synchronized OCaml code to an explicit output file. *)
  | Sync_in_place  (** Overwrite the `--ocaml` file in place. *)
  | Sync_check  (** Verify zero drift without modifying files (exit 1 on drift). *)

(** Parsed strongly-typed CLI subcommand. *)
type command =
  | Help  (** Print CLI usage manual and exit 0. *)
  | Version  (** Print [cdd-ocaml] semantic version and exit 0. *)
  | From_json of {
      input : input_spec;  (** JSON Schema or Sample JSON input source. *)
      output : output_spec;  (** OCaml destination output. *)
      flavor : Cdd_ocaml.Schema_ir.udt_flavor;  (** Target UDT flavor ([Record] or [Class]). *)
      mode : Cdd_ocaml.Json_infer.input_mode;  (** JSON input interpretation mode. *)
      root_name : string;  (** Default root UDT name. *)
      with_codecs : bool;  (** Whether to emit JSON codec subroutines. *)
      standalone : bool;  (** Whether to prepend [Json_runtime]. *)
    }  (** `from-json` subcommand (Capability 0). *)
  | To_json of {
      input : input_spec;  (** OCaml UDT source input. *)
      output : output_spec;  (** JSON destination output. *)
      format : Cdd_ocaml.json_output_format;  (** [Schema_format] or [Sample_format]. *)
      target_name : string option;  (** Optional target UDT name. *)
      pretty : bool;  (** Whether to pretty-print JSON (`false` when `--compact`). *)
    }  (** `to-json` subcommand (Capability 1). *)
  | Gen_codecs of {
      input : input_spec;  (** OCaml UDT source input. *)
      output : output_spec;  (** Destination output (`File_out path` when `--in-place`). *)
      in_place : bool;  (** Whether to append/sync codecs directly into the `--input` file. *)
      target_name : string option;  (** Optional target UDT name. *)
      standalone : bool;  (** Whether to prepend [Json_runtime]. *)
    }  (** `gen-codecs` subcommand (Capability 2). *)
  | Sync of {
      json_file : input_spec;  (** JSON Schema or Sample JSON source (`--json`). *)
      ocaml_file : string;  (** Existing OCaml `.ml`/`.mli` file path (`--ocaml`). *)
      dest : sync_dest;  (** Output/in-place/check mode. *)
      flavor : Cdd_ocaml.Schema_ir.udt_flavor option;  (** Optional UDT flavor override. *)
      mode : Cdd_ocaml.Json_infer.input_mode;  (** JSON input interpretation mode. *)
      target_name : string option;  (** Optional target UDT name. *)
      sync_codecs : bool;  (** Whether to synchronize/append codecs (`--sync-codecs` / `--no-sync-codecs`). *)
      standalone : bool;  (** Whether to prepend [Json_runtime] if missing. *)
    }  (** `sync` subcommand (Capability 3). *)

(** Complete multi-line CLI usage text printed on `help` / `--help`. *)
val usage_text : string

(** Purely parses command-line arguments (excluding `Sys.argv.(0)`) into a [command].
    @param argv Raw argument strings after executable name.
    @return [Ok command] or [Error Cli_usage_error]. *)
val parse : string list -> (command, Cdd_ocaml.Error.t) result
