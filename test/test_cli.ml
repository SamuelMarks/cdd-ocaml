(** Unit and end-to-end subprocess tests for [Cdd_ocaml], [Cli_args], [Cli_runner], and [Main]. *)

open Cdd_ocaml_cli

(** In-memory mock filesystem and stdio state for pure [Cli_runner.run] unit tests. *)
type mem_env = {
  files : (string, string) Hashtbl.t;  (** Virtual path -> content table. *)
  mutable stdin_data : (string, string) result;  (** Simulated stdin result. *)
  mutable fail_writes : bool;  (** When [true], all [write_file] calls return [Error]. *)
  stdout_buf : Buffer.t;  (** Captured stdout text. *)
  stderr_buf : Buffer.t;  (** Captured stderr text. *)
}

(** Constructs a fresh [mem_env] and its corresponding [Cli_runner.io] capability record.
    @param () Unit argument.
    @return Pair [(env, io)]. *)
let make_mem_io () =
  let env =
    {
      files = Hashtbl.create 8;
      stdin_data = Ok "";
      fail_writes = false;
      stdout_buf = Buffer.create 128;
      stderr_buf = Buffer.create 128;
    }
  in
  let io =
    {
      Cli_runner.read_file =
        (fun p ->
          match Hashtbl.find_opt env.files p with
          | Some v -> Ok v
          | None -> Error ("ENOENT: " ^ p));
      write_file =
        (fun p content ->
          if env.fail_writes then Error ("EACCES: " ^ p)
          else (
            Hashtbl.replace env.files p content;
            Ok ()));
      read_stdin = (fun () -> env.stdin_data);
      write_stdout = (fun s -> Buffer.add_string env.stdout_buf s);
      write_stderr = (fun s -> Buffer.add_string env.stderr_buf s);
    }
  in
  (env, io)

(** Tests top-level [Cdd_ocaml] SDK convenience functions across default and explicit optional parameters.
    @param () Unit argument.
    @return Unit. *)
let test_public_sdk_facade () =
  let j = "{\x22id\x22: 1, \x22name\x22: \x22Ada\x22}" in
  let ml_plain =
    Test_runner.assert_ok ~pp_err:Cdd_ocaml.Error.to_string ~msg:"sdk plain"
      (Cdd_ocaml.json_to_ocaml j)
  in
  let ml_codecs =
    Test_runner.assert_ok ~pp_err:Cdd_ocaml.Error.to_string ~msg:"sdk codecs"
      (Cdd_ocaml.json_to_ocaml ~with_codecs:true ~standalone:false j)
  in
  let ml_standalone =
    Test_runner.assert_ok ~pp_err:Cdd_ocaml.Error.to_string
      ~msg:"sdk standalone"
      (Cdd_ocaml.json_to_ocaml ~with_codecs:true ~standalone:true j)
  in
  let mli_plain =
    Test_runner.assert_ok ~pp_err:Cdd_ocaml.Error.to_string ~msg:"sdk mli plain"
      (Cdd_ocaml.json_to_ocaml ~is_mli:true j)
  in
  let mli_codecs =
    Test_runner.assert_ok ~pp_err:Cdd_ocaml.Error.to_string ~msg:"sdk mli codecs"
      (Cdd_ocaml.json_to_ocaml ~is_mli:true ~with_codecs:true ~standalone:false j)
  in
  let mli_standalone =
    Test_runner.assert_ok ~pp_err:Cdd_ocaml.Error.to_string
      ~msg:"sdk mli standalone"
      (Cdd_ocaml.json_to_ocaml ~is_mli:true ~with_codecs:true ~standalone:true j)
  in
  Test_runner.assert_true ~msg:"mli_plain has type root"
    (String.includes ~affix:"type root" mli_plain);
  Test_runner.assert_true ~msg:"mli_codecs has val root_to_json"
    (String.includes ~affix:"val root_to_json" mli_codecs);
  Test_runner.assert_true ~msg:"mli_standalone has sig without = struct"
    (String.includes ~affix:"module Json_runtime : sig" mli_standalone
    && not (String.includes ~affix:"end = struct" mli_standalone));
  Test_runner.assert_true ~msg:"has Json_runtime"
    (String.includes ~affix:"module Json_runtime" ml_standalone);
  Test_runner.assert_bool_eq ~msg:"no Json_runtime when standalone=false" false
    (String.includes ~affix:"module Json_runtime" ml_codecs);
  let out_schema =
    Test_runner.assert_ok ~pp_err:Cdd_ocaml.Error.to_string ~msg:"sdk to schema"
      (Cdd_ocaml.ocaml_to_json ml_plain)
  in
  let out_sample =
    Test_runner.assert_ok ~pp_err:Cdd_ocaml.Error.to_string ~msg:"sdk to sample"
      (Cdd_ocaml.ocaml_to_json ~format:Cdd_ocaml.Sample_format ml_plain)
  in
  Test_runner.assert_true ~msg:"schema has $schema"
    (String.includes ~affix:"$schema" out_schema);
  Test_runner.assert_true ~msg:"sample has name"
    (String.includes ~affix:"\x22name\x22" out_sample);
  let gen_c =
    Test_runner.assert_ok ~pp_err:Cdd_ocaml.Error.to_string ~msg:"sdk gen_codecs"
      (Cdd_ocaml.generate_codecs ml_plain)
  in
  let gen_c_mli =
    Test_runner.assert_ok ~pp_err:Cdd_ocaml.Error.to_string
      ~msg:"sdk gen_codecs mli"
      (Cdd_ocaml.generate_codecs ~is_mli:true mli_plain)
  in
  Test_runner.assert_true ~msg:"gen_c has root_to_json"
    (String.includes ~affix:"root_to_json" gen_c);
  Test_runner.assert_true ~msg:"gen_c_mli has val root_to_json"
    (String.includes ~affix:"val root_to_json" gen_c_mli);
  let synced =
    Test_runner.assert_ok ~pp_err:Cdd_ocaml.Error.to_string ~msg:"sdk sync_ocaml"
      (Cdd_ocaml.sync_ocaml ~json_source:"{\x22id\x22: 1, \x22extra\x22: true}"
         ml_plain)
  in
  let synced_mli =
    Test_runner.assert_ok ~pp_err:Cdd_ocaml.Error.to_string
      ~msg:"sdk sync_ocaml mli"
      (Cdd_ocaml.sync_ocaml ~is_mli:true
         ~json_source:"{\x22id\x22: 1, \x22extra\x22: true}" "")
  in
  Test_runner.assert_true ~msg:"synced has extra"
    (String.includes ~affix:"extra : bool" synced);
  Test_runner.assert_true ~msg:"synced_mli has val root_to_json"
    (String.includes ~affix:"val root_to_json" synced_mli)

(** Tests every subcommand, flag combination, mutually exclusive validation, and error path in [Cli_args] & [Cli_runner].
    @param () Unit argument.
    @return Unit. *)
let test_cli_args_and_runner () =
  (* 1. Help & Version variants. *)
  List.iter
    (fun args ->
      let _, io = make_mem_io () in
      Test_runner.assert_int_eq ~msg:"help/version 0" 0
        (Cli_runner.run ~io args))
    [
      [];
      [ "help" ];
      [ "--help" ];
      [ "-h" ];
      [ "version" ];
      [ "--version" ];
      [ "-v" ];
      [ "from-json"; "--help" ];
      [ "from-json"; "-h" ];
      [ "to-json"; "--help" ];
      [ "to-json"; "-h" ];
      [ "gen-codecs"; "--help" ];
      [ "gen-codecs"; "-h" ];
      [ "sync"; "--help" ];
      [ "sync"; "-h" ];
    ];
  (* 2. from-json (stdin/file, stdout/file, record/class, auto/schema/sample, --name, --with-codecs, --standalone). *)
  let env, io = make_mem_io () in
  env.stdin_data <- Ok "{\x22k\x22: 1}";
  Test_runner.assert_int_eq ~msg:"from-json stdin->stdout" 0
    (Cli_runner.run ~io
       [
         "from-json";
         "-i";
         "-";
         "-o";
         "-";
         "--kind";
         "class";
         "--mode";
         "sample";
         "--name";
         "item";
         "--with-codecs";
       ]);
  Hashtbl.replace env.files "in.json"
    "{\x22$schema\x22: \x22https://json-schema.org/draft/2020-12/schema\x22, \x22type\x22: \x22object\x22, \x22properties\x22: {\x22x\x22: {\x22type\x22: \x22integer\x22}}}";
  Test_runner.assert_int_eq ~msg:"from-json file->file standalone" 0
    (Cli_runner.run ~io
       [
         "from-json";
         "--input";
         "in.json";
         "--output";
         "out.ml";
         "--kind";
         "record";
         "--mode";
         "schema";
         "--standalone";
       ]);
  Test_runner.assert_int_eq ~msg:"from-json mode auto" 0
    (Cli_runner.run ~io [ "from-json"; "-i"; "in.json"; "--mode"; "auto" ]);
  Test_runner.assert_int_eq ~msg:"from-json file->mli" 0
    (Cli_runner.run ~io
       [ "from-json"; "-i"; "in.json"; "-o"; "out.mli"; "--standalone" ]);
  (* 3. to-json (schema & compact sample —note compact JSON has no trailing newline so write_output adds `
`!). *)
  Test_runner.assert_int_eq ~msg:"to-json schema" 0
    (Cli_runner.run ~io
       [
         "to-json";
         "--input";
         "out.ml";
         "--output";
         "schema_out.json";
         "--format";
         "schema";
         "--target";
         "root";
       ]);
  Test_runner.assert_int_eq ~msg:"to-json compact sample stdout" 0
    (Cli_runner.run ~io
       [ "to-json"; "-i"; "out.ml"; "-o"; "-"; "--format"; "sample"; "--compact" ]);
  (* 4. gen-codecs (stdout + --output + --in-place + .mli variants + stdin). *)
  Hashtbl.replace env.files "udt.ml" "type box = { v : int }\x0a";
  Hashtbl.replace env.files "udt.mli" "type box = { v : int }\x0a";
  env.stdin_data <- Ok "type box = { v : int }\x0a";
  Test_runner.assert_int_eq ~msg:"gen-codecs stdin->stdout" 0
    (Cli_runner.run ~io [ "gen-codecs" ]);
  Test_runner.assert_int_eq ~msg:"gen-codecs stdout" 0
    (Cli_runner.run ~io
       [
         "gen-codecs";
         "-i";
         "udt.ml";
         "--output";
         "codecs.ml";
         "--target";
         "box";
         "--standalone";
       ]);
  Test_runner.assert_int_eq ~msg:"gen-codecs out mli" 0
    (Cli_runner.run ~io [ "gen-codecs"; "-i"; "udt.ml"; "-o"; "codecs.mli" ]);
  Test_runner.assert_int_eq ~msg:"gen-codecs in mli -> stdout" 0
    (Cli_runner.run ~io [ "gen-codecs"; "-i"; "udt.mli"; "-o"; "-" ]);
  Test_runner.assert_int_eq ~msg:"gen-codecs -o" 0
    (Cli_runner.run ~io [ "gen-codecs"; "-i"; "udt.ml"; "-o"; "-" ]);
  Test_runner.assert_int_eq ~msg:"gen-codecs --in-place" 0
    (Cli_runner.run ~io
       [ "gen-codecs"; "--input"; "udt.ml"; "--in-place" ]);
  Test_runner.assert_int_eq ~msg:"gen-codecs --in-place mli" 0
    (Cli_runner.run ~io
       [ "gen-codecs"; "--input"; "udt.mli"; "--in-place" ]);
  (* 5. sync (--output, -o, --in-place, stdout, --check drifted=1 & --check clean=0, --sync-codecs, --no-sync-codecs, --standalone, .mli). *)
  Hashtbl.replace env.files "model.ml"
    "(* keep comment *)\x0atype root = { old_f : int }\x0a";
  Hashtbl.replace env.files "model.mli"
    "(* keep mli comment *)\x0atype root = { old_f : int }\x0a";
  Test_runner.assert_int_eq ~msg:"sync --check drifted -> 1" 1
    (Cli_runner.run ~io
       [ "sync"; "--json"; "in.json"; "--ocaml"; "model.ml"; "--check" ]);
  Test_runner.assert_int_eq ~msg:"sync mli --in-place" 0
    (Cli_runner.run ~io
       [ "sync"; "--json"; "in.json"; "--ocaml"; "model.mli"; "--in-place" ]);
  Test_runner.assert_int_eq ~msg:"sync ml -> mli output" 0
    (Cli_runner.run ~io
       [
         "sync";
         "--json";
         "in.json";
         "--ocaml";
         "model.ml";
         "-o";
         "synced_iface.mli";
       ]);
  Test_runner.assert_int_eq ~msg:"sync stdout" 0
    (Cli_runner.run ~io
       [
         "sync";
         "--json";
         "in.json";
         "--ocaml";
         "model.ml";
         "--kind";
         "record";
         "--mode";
         "schema";
         "--target";
         "root";
         "--no-sync-codecs";
       ]);
  Test_runner.assert_int_eq ~msg:"sync --output" 0
    (Cli_runner.run ~io
       [
         "sync";
         "--json";
         "in.json";
         "--ocaml";
         "model.ml";
         "--output";
         "synced.ml";
         "--sync-codecs";
         "--standalone";
       ]);
  Test_runner.assert_int_eq ~msg:"sync -o" 0
    (Cli_runner.run ~io
       [ "sync"; "--json"; "in.json"; "--ocaml"; "model.ml"; "-o"; "synced2.ml" ]);
  Test_runner.assert_int_eq ~msg:"sync --in-place" 0
    (Cli_runner.run ~io
       [ "sync"; "--json"; "in.json"; "--ocaml"; "model.ml"; "--in-place" ]);
  Test_runner.assert_int_eq ~msg:"sync --check clean -> 0" 0
    (Cli_runner.run ~io
       [ "sync"; "--json"; "in.json"; "--ocaml"; "model.ml"; "--check" ]);
  (* 6. Invalid CLI usage & I/O failure paths (must all return exit code 2). *)
  let bad_argvs =
    [
      [ "bogus-cmd" ];
      [ "from-json"; "--bogus" ];
      [ "from-json"; "--kind"; "enum" ];
      [ "from-json"; "--mode"; "xml" ];
      [ "to-json"; "--bogus" ];
      [ "to-json"; "--format"; "yaml" ];
      [ "gen-codecs"; "--bogus" ];
      [ "gen-codecs"; "--in-place"; "-o"; "x.ml" ];
      [ "gen-codecs"; "--in-place" ];
      [ "sync"; "--ocaml"; "model.ml" ];
      [ "sync"; "--json"; "in.json" ];
      [ "sync"; "--json"; "in.json"; "--ocaml"; "model.ml"; "--in-place"; "--check" ];
      [ "sync"; "--bogus" ];
    ]
  in
  List.iter
    (fun bad ->
      Test_runner.assert_int_eq ~msg:"usage error -> 2" 2
        (Cli_runner.run ~io bad))
    bad_argvs;
  (* Missing input file, stdin failure, and write_file failure -> exit code 2; malformed JSON -> exit code 1. *)
  Test_runner.assert_int_eq ~msg:"missing file -> 2" 2
    (Cli_runner.run ~io [ "from-json"; "-i"; "nope.json" ]);
  env.stdin_data <- Error "broken pipe";
  Test_runner.assert_int_eq ~msg:"stdin err -> 2" 2
    (Cli_runner.run ~io [ "from-json" ]);
  env.fail_writes <- true;
  Test_runner.assert_int_eq ~msg:"write err -> 2" 2
    (Cli_runner.run ~io [ "from-json"; "-i"; "in.json"; "-o"; "cant.ml" ]);
  env.fail_writes <- false;
  env.stdin_data <- Ok "{bad json";
  Test_runner.assert_int_eq ~msg:"domain parse err -> 1" 1
    (Cli_runner.run ~io [ "from-json" ])

(** Invokes the real compiled `../bin/main.exe` binary as an OS subprocess across stdin, stdout, stderr, and file read/write success & error paths so `bin/main.ml` achieves 100% coverage.
    @param () Unit argument.
    @return Unit. *)
let test_main_binary_subprocess () =
  let tmp =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "cdd_main_e2e_%d_%d" (Unix.getpid ()) (Random.bits ()))
  in
  Unix.mkdir tmp 0o755;
  let j_path = Filename.concat tmp "user.json" in
  let ml_path = Filename.concat tmp "user.ml" in
  let out_log = Filename.concat tmp "out.log" in
  let oc = open_out_bin j_path in
  output_string oc "{\x22id\x22: 1, \x22name\x22: \x22Ada\x22}\x0a";
  close_out oc;
  (* 1. Subprocess stdin -> stdout *)
  let c1 =
    Sys.command
      (Printf.sprintf "../bin/main.exe from-json < %s > %s 2>&1"
         (Filename.quote j_path) (Filename.quote out_log))
  in
  Test_runner.assert_int_eq ~msg:"main.exe stdin->stdout" 0 c1;
  (* 2. Subprocess file read -> file write *)
  let c2 =
    Sys.command
      (Printf.sprintf "../bin/main.exe from-json -i %s -o %s --with-codecs > %s 2>&1"
         (Filename.quote j_path) (Filename.quote ml_path)
         (Filename.quote out_log))
  in
  Test_runner.assert_int_eq ~msg:"main.exe file->file" 0 c2;
  (* 3. Subprocess file read error -> stderr (exit 2) *)
  let c3 =
    Sys.command
      (Printf.sprintf "../bin/main.exe from-json -i %s > %s 2>&1"
         (Filename.quote (Filename.concat tmp "missing.json"))
         (Filename.quote out_log))
  in
  Test_runner.assert_int_eq ~msg:"main.exe read error -> 2" 2 c3;
  (* 4. Subprocess file write error (writing to directory `tmp`) -> stderr (exit 2) *)
  let c4 =
    Sys.command
      (Printf.sprintf "../bin/main.exe from-json -i %s -o %s > %s 2>&1"
         (Filename.quote j_path) (Filename.quote tmp) (Filename.quote out_log))
  in
  Test_runner.assert_int_eq ~msg:"main.exe write error -> 2" 2 c4

(** Entrypoint for [Cdd_ocaml] facade and CLI tests. *)
let () =
  Test_runner.run_suite "cli"
    [
      Test_runner.test "public_sdk_facade" test_public_sdk_facade;
      Test_runner.test "cli_args_and_runner" test_cli_args_and_runner;
      Test_runner.test "main_binary_subprocess" test_main_binary_subprocess;
    ]
