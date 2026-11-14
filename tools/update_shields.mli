(** Automated generator and in-place updater for `% doc coverage` and `% test coverage` shields in [README.md]. *)

(** Supported coverage shield categories managed in [README.md]. *)
type shield_kind =
  | Doc_coverage  (** Documentation coverage badge (`% doc coverage`). *)
  | Test_coverage  (** Test coverage badge (`% test coverage`). *)

(** Selects the canonical Shields.io color name for a coverage percentage.
    @param pct Coverage percentage in [0.0 .. 100.0].
    @return Shields.io badge color identifier. *)
val shield_color : float -> string

(** Formats a coverage percentage cleanly (stripping redundant trailing decimal zeros).
    @param pct Coverage percentage in [0.0 .. 100.0].
    @return Formatted numeric percentage string without trailing [`%`] (e.g., ["100"] or ["97.5"]). *)
val format_percentage : float -> string

(** Builds a complete Markdown shield line for [kind] and [pct].
    @param kind Shield category ([Doc_coverage] or [Test_coverage]).
    @param pct Coverage percentage in [0.0 .. 100.0].
    @return Single Markdown badge line linking to [#quality-gates--verification]. *)
val render_shield : shield_kind -> float -> string

(** Adds or updates the specified coverage shield inside [readme_content].
    @param kind Shield category to insert or update in place.
    @param pct Coverage percentage in [0.0 .. 100.0].
    @param readme_content Existing UTF-8 [README.md] text.
    @return Updated [README.md] text with LF line endings and single trailing newline. *)
val upsert_shield : shield_kind -> float -> string -> string

(** Extracts overall expression/point coverage percentage from [bisect-ppx-report summary] text.
    @param summary_content Raw output of [bisect-ppx-report summary --per-file].
    @return [Ok percentage] in [0.0 .. 100.0] or [Error reason]. *)
val parse_bisect_percentage : string -> (float, string) result

(** Extracts overall line/branch coverage percentage from a Cobertura XML report.
    @param xml_content Raw Cobertura XML document string.
    @return [Ok percentage] in [0.0 .. 100.0] or [Error reason]. *)
val parse_cobertura_percentage : string -> (float, string) result

(** CLI entrypoint computing and adding/updating documentation and/or test coverage shields in [README.md].
    @param argv Command-line arguments ([--readme <file>] [--doc-dirs <d1,d2>] [--coverage-summary <file>] [--coverage-xml <file>] [--check]).
    @return Process exit code ([0] on success, [1] on drift in [--check], [2] on CLI/IO/parse error). *)
val run : string list -> int
