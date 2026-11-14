(** Pure strongly-typed command-line argument parser for the [cdd-ocaml] CLI. *)

open Cdd_ocaml
open Result_syntax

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
      flavor : Schema_ir.udt_flavor;  (** Target UDT flavor ([Record] or [Class]). *)
      mode : Json_infer.input_mode;  (** JSON input interpretation mode. *)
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
      flavor : Schema_ir.udt_flavor option;  (** Optional UDT flavor override. *)
      mode : Json_infer.input_mode;  (** JSON input interpretation mode. *)
      target_name : string option;  (** Optional target UDT name. *)
      sync_codecs : bool;  (** Whether to synchronize/append codecs (`--sync-codecs` / `--no-sync-codecs`). *)
      standalone : bool;  (** Whether to prepend [Json_runtime] if missing. *)
    }  (** `sync` subcommand (Capability 3). *)

(** Complete multi-line CLI usage text printed on `help` / `--help`. *)
let usage_text =
  String.concat "\x0a"
    [
      "cdd-ocaml — Trivia-preserving JSON <-> OCaml 5.5 UDT & Codec SDK + CLI";
      "";
      "Usage:";
      "  cdd-ocaml from-json [--input FILE|-] [--output FILE|-] [--kind record|class]";
      "                      [--mode auto|schema|sample] [--name NAME] [--with-codecs] [--standalone]";
      "  cdd-ocaml to-json   [--input FILE|-] [--output FILE|-] [--format schema|sample]";
      "                      [--target NAME] [--compact]";
      "  cdd-ocaml gen-codecs [--input FILE|-] [--output FILE|-] [--target NAME]";
      "                      [--standalone] [--in-place]";
      "  cdd-ocaml sync      --json FILE|- --ocaml FILE [--output FILE | --in-place | --check]";
      "                      [--kind record|class] [--mode auto|schema|sample] [--target NAME]";
      "                      [--sync-codecs | --no-sync-codecs] [--standalone]";
      "  cdd-ocaml help | --help | -h";
      "  cdd-ocaml version | --version | -v";
      "";
    ]

(** Constructs a [Cli_usage_error] result.
    @param msg Diagnostic usage message.
    @return [Error err]. *)
let usage_err msg =
  Error (Error.make (Error.Cli_usage_error { message = msg }))

(** Converts an input path string (`"-"` vs path) into [input_spec].
    @param s Raw `--input` or `--json` argument.
    @return [Stdin] for `"-"` else [File_in s]. *)
let parse_input_spec s = if String.equal s "-" then Stdin else File_in s

(** Converts an output path string (`"-"` vs path) into [output_spec].
    @param s Raw `--output` argument.
    @return [Stdout] for `"-"` else [File_out s]. *)
let parse_output_spec s = if String.equal s "-" then Stdout else File_out s

(** Parses `--kind record|class`.
    @param raw Raw flag value.
    @return [Ok flavor] or [Error Cli_usage_error]. *)
let parse_flavor raw =
  match raw with
  | "record" -> Ok Schema_ir.Record
  | "class" -> Ok Schema_ir.Class
  | _ ->
      usage_err
        ("Invalid --kind '" ^ raw ^ "' (expected 'record' or 'class')")

(** Parses `--mode auto|schema|sample`.
    @param raw Raw flag value.
    @return [Ok mode] or [Error Cli_usage_error]. *)
let parse_mode raw =
  match raw with
  | "auto" -> Ok Json_infer.Auto
  | "schema" -> Ok Json_infer.Schema
  | "sample" -> Ok Json_infer.Sample
  | _ ->
      usage_err
        ("Invalid --mode '" ^ raw ^ "' (expected 'auto', 'schema', or 'sample')")

(** Parses `--format schema|sample`.
    @param raw Raw flag value.
    @return [Ok format] or [Error Cli_usage_error]. *)
let parse_format raw =
  match raw with
  | "schema" -> Ok Cdd_ocaml.Schema_format
  | "sample" -> Ok Cdd_ocaml.Sample_format
  | _ ->
      usage_err
        ("Invalid --format '" ^ raw ^ "' (expected 'schema' or 'sample')")

(** Parses flags for the `from-json` subcommand.
    @param args Arguments following `from-json`.
    @return [Ok (From_json _)] or [Error err]. *)
let parse_from_json args =
  let rec loop rem input output flavor mode root_name with_codecs standalone =
    match rem with
    | [] ->
        Ok
          (From_json
             {
               input;
               output;
               flavor;
               mode;
               root_name;
               with_codecs;
               standalone;
             })
    | ("--help" | "-h") :: _ -> Ok Help
    | ("--input" | "-i") :: v :: r ->
        loop r (parse_input_spec v) output flavor mode root_name with_codecs
          standalone
    | ("--output" | "-o") :: v :: r ->
        loop r input (parse_output_spec v) flavor mode root_name with_codecs
          standalone
    | "--kind" :: v :: r ->
        let* fl = parse_flavor v in
        loop r input output fl mode root_name with_codecs standalone
    | "--mode" :: v :: r ->
        let* m = parse_mode v in
        loop r input output flavor m root_name with_codecs standalone
    | "--name" :: v :: r ->
        loop r input output flavor mode v with_codecs standalone
    | "--with-codecs" :: r ->
        loop r input output flavor mode root_name true standalone
    | "--standalone" :: r ->
        loop r input output flavor mode root_name true true
    | bad :: _ -> usage_err ("Unknown or incomplete flag in from-json: " ^ bad)
  in
  loop args Stdin Stdout Schema_ir.Record Json_infer.Auto "root" false false

(** Parses flags for the `to-json` subcommand.
    @param args Arguments following `to-json`.
    @return [Ok (To_json _)] or [Error err]. *)
let parse_to_json args =
  let rec loop rem input output format target_name pretty =
    match rem with
    | [] -> Ok (To_json { input; output; format; target_name; pretty })
    | ("--help" | "-h") :: _ -> Ok Help
    | ("--input" | "-i") :: v :: r ->
        loop r (parse_input_spec v) output format target_name pretty
    | ("--output" | "-o") :: v :: r ->
        loop r input (parse_output_spec v) format target_name pretty
    | "--format" :: v :: r ->
        let* fmt = parse_format v in
        loop r input output fmt target_name pretty
    | "--target" :: v :: r ->
        loop r input output format (Some v) pretty
    | "--compact" :: r -> loop r input output format target_name false
    | bad :: _ -> usage_err ("Unknown or incomplete flag in to-json: " ^ bad)
  in
  loop args Stdin Stdout Cdd_ocaml.Schema_format None true

(** Parses flags for the `gen-codecs` subcommand.
    @param args Arguments following `gen-codecs`.
    @return [Ok (Gen_codecs _)] or [Error err]. *)
let parse_gen_codecs args =
  let rec loop rem input out_opt in_place target_name standalone =
    match rem with
    | [] -> (
        match (in_place, out_opt, input) with
        | true, Some _, _ ->
            usage_err
              "Flags --output and --in-place are mutually exclusive in gen-codecs"
        | true, None, Stdin ->
            usage_err "--in-place requires --input FILE (cannot modify stdin)"
        | true, None, File_in path ->
            Ok
              (Gen_codecs
                 {
                   input;
                   output = File_out path;
                   in_place = true;
                   target_name;
                   standalone;
                 })
        | false, _, _ ->
            Ok
              (Gen_codecs
                 {
                   input;
                   output = Option.value ~default:Stdout out_opt;
                   in_place = false;
                   target_name;
                   standalone;
                 }))
    | ("--help" | "-h") :: _ -> Ok Help
    | ("--input" | "-i") :: v :: r ->
        loop r (parse_input_spec v) out_opt in_place target_name standalone
    | ("--output" | "-o") :: v :: r ->
        loop r input (Some (parse_output_spec v)) in_place target_name standalone
    | "--target" :: v :: r ->
        loop r input out_opt in_place (Some v) standalone
    | "--standalone" :: r ->
        loop r input out_opt in_place target_name true
    | "--in-place" :: r -> loop r input out_opt true target_name standalone
    | bad :: _ ->
        usage_err ("Unknown or incomplete flag in gen-codecs: " ^ bad)
  in
  loop args Stdin None false None false

(** Parses flags for the `sync` subcommand.
    @param args Arguments following `sync`.
    @return [Ok (Sync _)] or [Error err]. *)
let parse_sync args =
  let rec loop rem json_opt ocaml_opt out_opt in_place check flavor mode
      target_name sync_codecs standalone =
    match rem with
    | [] -> (
        match (json_opt, ocaml_opt) with
        | None, _ -> usage_err "Missing required --json FILE flag in sync"
        | _, None -> usage_err "Missing required --ocaml FILE flag in sync"
        | Some json_file, Some ocaml_file ->
            let mode_count =
              (if Option.is_some out_opt then 1 else 0)
              + (if in_place then 1 else 0)
              + if check then 1 else 0
            in
            if mode_count > 1 then
              usage_err
                "Flags --output, --in-place, and --check are mutually exclusive in sync"
            else
              let dest =
                match out_opt with
                | Some p -> Sync_output p
                | None ->
                    if in_place then Sync_in_place
                    else if check then Sync_check
                    else Sync_stdout
              in
              Ok
                (Sync
                   {
                     json_file;
                     ocaml_file;
                     dest;
                     flavor;
                     mode;
                     target_name;
                     sync_codecs;
                     standalone;
                   }))
    | ("--help" | "-h") :: _ -> Ok Help
    | "--json" :: v :: r ->
        loop r (Some (parse_input_spec v)) ocaml_opt out_opt in_place check
          flavor mode target_name sync_codecs standalone
    | "--ocaml" :: v :: r ->
        loop r json_opt (Some v) out_opt in_place check flavor mode target_name
          sync_codecs standalone
    | ("--output" | "-o") :: v :: r ->
        loop r json_opt ocaml_opt (Some v) in_place check flavor mode target_name
          sync_codecs standalone
    | "--in-place" :: r ->
        loop r json_opt ocaml_opt out_opt true check flavor mode target_name
          sync_codecs standalone
    | "--check" :: r ->
        loop r json_opt ocaml_opt out_opt in_place true flavor mode target_name
          sync_codecs standalone
    | "--kind" :: v :: r ->
        let* fl = parse_flavor v in
        loop r json_opt ocaml_opt out_opt in_place check (Some fl) mode
          target_name sync_codecs standalone
    | "--mode" :: v :: r ->
        let* m = parse_mode v in
        loop r json_opt ocaml_opt out_opt in_place check flavor m target_name
          sync_codecs standalone
    | "--target" :: v :: r ->
        loop r json_opt ocaml_opt out_opt in_place check flavor mode (Some v)
          sync_codecs standalone
    | "--sync-codecs" :: r ->
        loop r json_opt ocaml_opt out_opt in_place check flavor mode target_name
          true standalone
    | "--no-sync-codecs" :: r ->
        loop r json_opt ocaml_opt out_opt in_place check flavor mode target_name
          false standalone
    | "--standalone" :: r ->
        loop r json_opt ocaml_opt out_opt in_place check flavor mode target_name
          true true
    | bad :: _ -> usage_err ("Unknown or incomplete flag in sync: " ^ bad)
  in
  loop args None None None false false None Json_infer.Auto None true false

(** Purely parses command-line arguments (excluding `Sys.argv.(0)`) into a [command].
    @param argv Raw argument strings after executable name.
    @return [Ok command] or [Error Cli_usage_error]. *)
let parse argv =
  match argv with
  | [] | [ "help" ] | [ "--help" ] | [ "-h" ] -> Ok Help
  | [ "version" ] | [ "--version" ] | [ "-v" ] -> Ok Version
  | "from-json" :: rest -> parse_from_json rest
  | "to-json" :: rest -> parse_to_json rest
  | "gen-codecs" :: rest -> parse_gen_codecs rest
  | "sync" :: rest -> parse_sync rest
  | unknown :: _ ->
      usage_err
        ("Unknown subcommand '" ^ unknown
       ^ "' (run 'cdd-ocaml --help' for usage)")
