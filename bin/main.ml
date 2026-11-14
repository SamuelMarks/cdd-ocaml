(** OS entrypoint wiring standard channels and filesystem operations into [Cdd_ocaml_cli.Cli_runner]. *)

;;
Stdlib.exit (Cdd_ocaml_cli.Cli_runner.run_sys_argv ())
