(** Automated test coverage gate verifying 100% function, line, and branch coverage. *)

(** Summary of a coverage failure discovered in Cobertura XML, Bisect summary, or source audit. *)
type gap = {
  source : string;  (** File path or report section where coverage fell below 100%. *)
  detail : string;  (** Specific uncovered line, branch/expression ratio, or missing module detail. *)
}

(** Verifies Cobertura XML content for 100% line and condition coverage across target prefixes.
    @param target_prefixes Directory prefixes (e.g. [["lib/"; "bin/"]]) that must achieve 100% coverage.
    @param xml_content Raw Cobertura XML report content.
    @return Ordered list of coverage [gap] records (empty when 100% covered). *)
val check_cobertura_xml :
  target_prefixes:string list -> string -> gap list

(** Verifies [bisect-ppx-report summary --per-file] output for 100% expression/branch point coverage.
    @param target_prefixes Directory prefixes (e.g. [["lib/"; "bin/"]]) that must achieve 100% point coverage.
    @param summary_content Raw text output of [bisect-ppx-report summary --per-file].
    @return Ordered list of coverage [gap] records (empty when every point in every target file is visited). *)
val check_bisect_summary :
  target_prefixes:string list -> string -> gap list

(** Verifies that every executable [.ml] file under [target_dirs] appears in the Cobertura report.
    @param target_dirs Directories containing implementation [.ml] modules.
    @param xml_content Raw Cobertura XML report content.
    @return List of [gap] records for any [.ml] module missing from instrumentation output. *)
val check_all_modules_instrumented :
  target_dirs:string list -> string -> gap list

(** CLI entrypoint validating Cobertura XML, optional summary report, and source directories.
    @param argv Command-line arguments: [<cobertura.xml> [--summary <summary.txt>] [--dirs dir1,dir2]].
    @return Process exit code ([0] for 100.00% coverage, [1] on coverage gaps, [2] on usage/IO error). *)
val run : string list -> int
