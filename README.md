# `cdd-ocaml`

> **Zero-runtime-dependency OCaml 5.5+ SDK (`Cdd_ocaml`) and CLI (`cdd-ocaml`)** for bidirectional **JSON Schema / Sample JSON <-> OCaml Record & Class** conversion, strongly-typed JSON codec generation, and **lossless trivia-preserving in-place source synchronization**.

[![OCaml 5.5+](https://img.shields.io/badge/OCaml-%3E%3D%205.5.0-EC6813.svg)](#requirements--installation)
[![Runtime Dependencies: 0](https://img.shields.io/badge/runtime%20deps-0%20(Stdlib%20only)-brightgreen.svg)](#overview)
[![Test Coverage: 100%](https://img.shields.io/badge/test%20coverage-100%25-brightgreen.svg)](#quality-gates--verification)
[![Doc Coverage: 100%](https://img.shields.io/badge/doc%20coverage-100%25-brightgreen.svg)](#quality-gates--verification)
[![License](https://img.shields.io/badge/license-Apache--2.0%20OR%20MIT-blue.svg)](https://opensource.org/licenses/Apache-2.0)
[![CI & Release](https://github.com/SamuelMarks/cdd-ocaml/actions/workflows/ci.yml/badge.svg)](https://github.com/SamuelMarks/cdd-ocaml/actions/workflows/ci.yml)

---

## Documentation Index

- **[`README.md`](./README.md)** — Project overview, capabilities, quickstart, repository map, and quality gates *(this document)*.
- **[`USAGE.md`](./USAGE.md)** — Complete CLI manual, OCaml 5.5 SDK guide, attribute reference, Dune/CI integration recipes, and troubleshooting.
- **[`ARCHITECTURE.md`](./ARCHITECTURE.md)** — Deep-dive compiler & CST architecture, trivia-ownership invariants, `Schema_ir` topology, surgical patching mechanics, and verification tooling.

---

## Overview

Schema-driven development in OCaml traditionally forces an unpleasant trade-off:

1. **External code generators** overwrite entire `.ml`/`.mli` files from scratch, destroying hand-written comments, docstrings, custom helper functions, class methods, and formatting.
2. **PPX derivers** introduce heavy transitive dependency trees, slow down build times, couple domain models to third-party JSON ASTs, and still require developers to manually update OCaml type declarations whenever upstream JSON contracts evolve.

**`cdd-ocaml` solves both problems simultaneously.** Built from the ground up on OCaml 5.5's `Stdlib` with **zero external runtime dependencies**, `cdd-ocaml` pairs a self-contained RFC 8259 JSON / JSON Schema engine with a custom **Full-Fidelity Concrete Syntax Tree (CST)** lexer, parser, printer, and surgical patcher. Every single byte of whitespace, `LF`/`CRLF` line ending, inline `(* ... *)` comment, nested block comment, `(** ... *)` `odoc` docstring, custom attribute, and unrelated OCaml code is preserved verbatim across schema evolutions.

---

## The Four Core Capabilities

### 0. JSON -> OCaml UDT (`from-json` / `Cdd_ocaml.Json_to_udt`)

Generates idiomatic, warning-clean, 100% `odoc`-documented OCaml 5.5 **Records** (`type t = { ... }`) or **Classes** (`class t ... = object ... end`)—for both `.ml` implementations and `.mli` interfaces—from:

- **JSON Schema Draft 2020-12** (`$defs`, `$ref`, `type` arrays like `["string", "null"]`, `anyOf`/`oneOf` nullability, `required`, `description`, `title`, nested objects, arrays, dynamic `{}`/`true` schemas).
- **JSON Schema Draft-07** (`definitions`, `#/definitions/...` pointers).
- **Raw Sample JSON** payloads (single JSON objects or non-empty arrays of JSON objects with automatic structural type widening across array elements).

Automatically handles nested child UDT extraction, topological sorting, mutually recursive `$ref` cycles (`type a = ... and b = ...` / `class a ... and b ...`), `camelCase`/`PascalCase`/`kebab-case` -> `snake_case` normalization, OCaml 5.5 reserved-keyword escaping (`type` -> `type_`, `method` -> `method_`, `effect` -> `effect_`), field collision deduplication, `[@json.key "..."]`, `[@json.nullable]`, and empty `{}` object types (`[@@json.empty_object]`).

### 1. OCaml UDT -> JSON (`to-json` / `Cdd_ocaml.Udt_to_json`)

Parses existing OCaml 5.5 `.ml` or `.mli` source files (at the top level or nested inside `module M = struct ... end` / `sig ... end`) and extracts **Records** and **Classes** into:

- **Canonical Draft 2020-12 JSON Schema** (complete with `$schema`, `title`, `description` recovered from `(** ... *)` docstrings, `properties`, `required`, `additionalProperties: false`, and `$defs` for referenced UDTs).
- **Deterministic Canonical Sample JSON** payloads conforming to the extracted UDT graph.

### 2. Zero-Dependency JSON <-> UDT Codecs (`gen-codecs` / `Cdd_ocaml.Codec_gen`)

Generates strongly-typed, total (exception-free) serialization and deserialization subroutines for both Records and Classes:

- `<udt>_to_json : <udt> -> Json_runtime.json`
- `<udt>_of_json : ?path:string list -> Json_runtime.json -> (<udt>, Json_runtime.decode_error) result`
- `<udt>_to_json_string : ?pretty:bool -> <udt> -> string`
- `<udt>_of_json_string : string -> (<udt>, Json_runtime.decode_error) result`

With `--standalone` / `~standalone:true`, `cdd-ocaml` prepends a self-contained `module Json_runtime : sig ... end = struct ... end` implementing a full RFC 8259 parser, serializer, and structured `decode_error` reporting with exact JSON path breadcrumbs (e.g., `$.orders[2].shippingAddress.postalCode`)—requiring **zero external packages** (`yojson`, `ppx_deriving_yojson`, etc. are never needed).

### 3. Surgical Trivia-Preserving In-Place Sync (`sync` / `Cdd_ocaml.Patcher`)

Evolves existing `.ml` and `.mli` files in place against updated JSON Schemas or Sample JSON payloads:

- **Adds** newly introduced fields using the file's detected indentation (`2` spaces, `4` spaces, or tabs), newline convention (`LF` or `CRLF`), colon spacing, and trailing-semicolon style.
- **Updates** changed field types and `[@json.key]` / `[@json.nullable]` attributes in place.
- **Removes** obsolete fields cleanly without leaving orphaned semicolons or broken trivia.
- **Synchronizes** `<udt>_to_json`, `<udt>_of_json`, `<udt>_to_json_string`, and `<udt>_of_json_string` implementations (or `.mli` `val` signatures) while preserving comments above and below each subroutine.
- **Preserves 100%** of file headers, inline `(* ... *)` comments, nested comments, `(** ... *)` docstrings, `mutable` modifiers, custom attributes, custom class `method`/`inherit`/`initializer` members, and unrelated types/functions/modules.
- **Supports CI Drift Checks (`--check`)** that exit `0` when synchronized and `1` when source drift is detected without touching disk.

---

## Side-by-Side Walkthrough

Suppose you have an existing hand-commented `account.ml`:

```ocaml
(* Copyright 2026 Acme Corp — Hand-authored domain logic *)

(** Core billing account record. *)
type account = {
  id : int; (* immutable primary key *)
  mutable legacy_flag : bool; (* will be removed in v2 *)
}

(* Custom domain helper preserved across syncs! *)
let is_root (a : account) : bool = a.id = 0
```

Now your upstream JSON Schema `account.schema.json` evolves to v2—removing `legacy_flag`, changing `id` to `"string"`, and adding an optional `"displayName"` and required nullable `"tier"`:

```json
{
  "$schema": "https://json-schema.org/draft/2020-12/schema",
  "title": "account",
  "type": "object",
  "required": ["id", "tier"],
  "properties": {
    "id": { "type": "string" },
    "displayName": { "type": "string", "description": "Public profile handle." },
    "tier": { "type": ["integer", "null"] }
  }
}
```

Running:

```sh
cdd-ocaml sync --json account.schema.json --ocaml account.ml --no-sync-codecs --in-place
```

Surgically produces:

```ocaml
(* Copyright 2026 Acme Corp — Hand-authored domain logic *)

(** Core billing account record. *)
type account = {
  id : string; (* immutable primary key *)
  display_name : string option [@json.key "displayName"];  (** Public profile handle. *)
  tier : int option [@json.nullable];  (** JSON property [tier]. *)
}

(* Custom domain helper preserved across syncs! *)
let is_root (a : account) : bool = a.id = 0
```

Notice that the copyright header, the docstring on `account`, the inline `(* immutable primary key *)` comment on `id`, and the custom `is_root` helper function remain completely intact!

---

## Feature Matrix

| Feature | JSON -> OCaml (`from-json`) | OCaml -> JSON (`to-json`) | Codecs (`gen-codecs`) | Surgical Sync (`sync`) |
| :--- | :---: | :---: | :---: | :---: |
| **JSON Schema Draft 2020-12** (`$defs`, `$ref`, union `type`) | Yes | Yes (emits 2020-12) | — | Yes |
| **JSON Schema Draft-07** (`definitions`) | Yes | — | — | Yes |
| **Sample JSON Inference & Emission** | Yes | Yes | — | Yes |
| **OCaml 5.5 Records (`type t = { ... }`)** | Yes | Yes | Yes | Yes |
| **OCaml 5.5 Classes (`class t ... = object ... end`)** | Yes | Yes | Yes | Yes |
| **`.ml` Implementations & `.mli` Interfaces** | Yes | Yes | Yes | Yes |
| **Nested Submodules (`module M = struct ... end`)** | — | Yes | Yes | Yes |
| **Self & Mutual Recursion (`type ... and ...`)** | Yes | Yes | Yes | Yes |
| **Property Renaming (`[@json.key "..."]`)** | Yes | Yes | Yes | Yes |
| **Required vs Optional vs Required-Nullable (`[@json.nullable]`)** | Yes | Yes | Yes | Yes |
| **Empty JSON Objects (`[@@json.empty_object]` / empty `object end`)** | Yes | Yes | Yes | Yes |
| **Dynamic Arbitrary JSON (`Json_runtime.json`)** | Yes | Yes | Yes | Yes |
| **Mutable Fields & Class Setters (`mutable` / `set_<field>`)** | Yes | Yes | Yes | Yes |
| **100% Comment, Docstring & Whitespace Preservation** | — | — | Yes (`--in-place`) | Yes |

---

## Requirements & Installation

### System Requirements

- **OCaml:** `>= 5.5.0` (tested on OCaml `5.5.2`)
- **Dune:** `>= 3.17` (tested on Dune `3.25.0`)
- **Runtime Dependencies:** **None** (`Stdlib` only; `unix` is used solely in test/dev quality-gate binaries)
- **Optional Developer Quality Tools:**
  - `odoc >= 3.0` (for HTML API documentation generation)
  - `bisect_ppx_ng >= 3.0` (for 100% expression/branch test coverage verification)

### Building from Source

```sh
# Clone the repository
git clone https://github.com/SamuelMarks/cdd-ocaml.git
cd cdd-ocaml

# Build the SDK library, CLI executable, quality tools, and test suite
dune build @all

# Run the unit and end-to-end CLI integration test suites
dune runtest

# Install into your active OPAM switch
dune install
```

### Makefile Targets

The root `Makefile` (and `make.bat` for native Windows `cmd.exe`) orchestrates all build, documentation, formatting, lint, shield, and coverage verification pipelines:

| Target | Command | Description |
| :--- | :--- | :--- |
| `make build` | `dune build @all` | Compiles `cdd_ocaml`, `cdd-ocaml` CLI, `tools/`, and `test/` with fatal strict warnings. |
| `make test` | `dune runtest` | Runs all 11 deterministic unit and OS-process integration test suites. |
| `make doc` | `dune build @doc` | Generates `odoc` HTML documentation with `(odoc (warnings fatal))`. |
| `make doc-check` | `dune exec tools/check_doc_coverage.exe -- lib bin tools` | Enforces 100% docstring coverage across all `.ml` and `.mli` items, parameters, and returns. |
| `make coverage` | `bisect_ppx_ng` + `tools/check_coverage.exe` | Runs instrumented tests and enforces 100.00% line, branch, and expression coverage. |
| `make fmt` | `dune build @fmt --auto-promote` + `tools/format_code.exe --write .` | Auto-formats Dune, OPAM, OCaml, Makefile, Batch, and Markdown files. |
| `make fmt-check` | `dune build @fmt` + `tools/format_code.exe --check .` | Verifies canonical formatting across all workspace files without modifying disk. |
| `make doc-shield` | `dune exec tools/update_shields.exe -- ...` | Updates the Doc Coverage shield in `README.md`. |
| `make test-shield` | `bisect_ppx_ng` + `tools/update_shields.exe` | Updates the Test Coverage shield in `README.md` and cleans coverage artifacts. |
| `make shields` | `make doc-shield test-shield` | Updates both Doc Coverage and Test Coverage shields in `README.md`. |
| `make lint` | `make build doc doc-check fmt-check` + `opam lint` | Runs compiler strict-warning checks, `odoc`, 100% doc coverage, format check, and OPAM lint. |
| `make all` | `make build doc doc-check fmt-check coverage` | Full release & CI sign-off gate (default target). |
| `make clean` | `dune clean` + artifact cleanup | Removes `_build/` and coverage reports. |
| `make help` | Usage output | Displays available targets and descriptions. |

---

## Quickstart

### Command-Line Interface (`cdd-ocaml`)

```sh
# 0. Convert JSON Schema or Sample JSON -> standalone OCaml Record + Codecs
cdd-ocaml from-json --input user.schema.json --output user.ml --kind record --with-codecs --standalone

# 0b. Infer an OCaml Class directly from a raw Sample JSON file
cdd-ocaml from-json --input sample_payload.json --output payload_cls.ml --kind class --mode sample --name payload

# 1. Extract Draft 2020-12 JSON Schema (or --format sample) from OCaml source
cdd-ocaml to-json --input user.ml --output exported.schema.json --format schema --target user

# 2. Generate codecs for existing hand-written OCaml types (stdout, file, or --in-place)
cdd-ocaml gen-codecs --input domain_models.ml --in-place --standalone

# 3. Surgically synchronize an OCaml file in place while keeping every comment & helper
cdd-ocaml sync --json user.schema.json --ocaml user.ml --standalone --in-place

# 3b. Verify zero drift in CI (exits 0 if in sync, exits 1 if out of date)
cdd-ocaml sync --json user.schema.json --ocaml user.ml --standalone --check
```

See **[`USAGE.md`](./USAGE.md)** for every CLI flag, stdin/stdout piping example, exit code table, and Dune `(rule ...)` integration.

### OCaml 5.5 SDK (`Cdd_ocaml`)

Add `cdd-ocaml` to your `dune` stanza:

```lisp
(executable
 (name my_tool)
 (libraries cdd-ocaml))
```

Use the top-level `Cdd_ocaml` facade (or any sub-module such as `Cdd_ocaml.Json`, `Cdd_ocaml.Schema_ir`, `Cdd_ocaml.Cst_parser`, `Cdd_ocaml.Patcher`):

```ocaml
open Cdd_ocaml
open Cdd_ocaml.Result_syntax

let workflow () : (string * string, Error.t) result =
  (* 1. Generate OCaml Record + standalone codecs from Sample JSON *)
  let* initial_ml =
    Cdd_ocaml.json_to_ocaml
      ~mode:Json_infer.Sample
      ~flavor:Schema_ir.Record
      ~root_name:"invoice"
      ~with_codecs:true
      ~standalone:true
      {|{"invoiceId": "INV-001", "amountCents": 9500, "paid": true}|}
  in
  (* 2. Export canonical Draft 2020-12 JSON Schema from the OCaml code *)
  let* schema_json =
    Cdd_ocaml.ocaml_to_json
      ~format:Cdd_ocaml.Schema_format
      ~target_name:"invoice"
      initial_ml
  in
  (* 3. Surgically synchronize against an updated JSON contract *)
  let+ updated_ml =
    Cdd_ocaml.sync_ocaml
      ~standalone:true
      ~json_source:{|{"invoiceId": "INV-002", "amountCents": 9500, "paid": true, "currency": "USD"}|}
      initial_ml
  in
  (schema_json, updated_ml)
```

Every fallible SDK operation returns `('a, Cdd_ocaml.Error.t) result`—never raising domain exceptions.

---

## Repository Layout

```text
cdd-ocaml/
├── dune-project               # Package metadata, OCaml >= 5.5.0 & Dune >= 3.17 constraints
├── dune                       # Workspace-wide strict compiler flags & fatal odoc warnings
├── cdd-ocaml.opam             # Generated OPAM 2.0 package manifest
├── Makefile                   # Unified build, test, doc, doc-check, lint, and coverage targets
├── make.bat                   # Windows cmd.exe equivalent of Makefile
├── README.md                  # Project overview & quickstart
├── USAGE.md                   # Complete CLI & OCaml 5.5 SDK manual
├── ARCHITECTURE.md            # Compiler, CST, IR, and surgical patcher architecture
├── lib/                       # Public zero-dependency library `cdd-ocaml` (`Cdd_ocaml`)
│   ├── cdd_ocaml.ml/.mli      # Top-level SDK facade re-exporting all subsystems
│   ├── span.ml/.mli           # Byte-offset & 1-based line/column source spans
│   ├── error.ml/.mli          # Unified 12-variant algebraic Error.t diagnostic type
│   ├── result_syntax.ml/.mli  # Total monadic/applicative combinators (let*, let+, and+)
│   ├── naming.ml/.mli         # snake_case conversion, OCaml 5.5 keyword escaping, deduplication
│   ├── json.ml/.mli           # RFC 8259 JSON AST, parser, serializer, and typed accessors
│   ├── schema_ir.ml/.mli      # Canonical UDT intermediate representation & topological sort
│   ├── json_schema.ml/.mli    # JSON Schema (Draft 2020-12 & Draft-07) parser and emitter
│   ├── json_infer.ml/.mli     # Sample JSON structural inference, sample emitter, auto-dispatch
│   ├── trivia.ml/.mli         # Whitespace, LF/CRLF, comment, docstring, and directive trivia
│   ├── token.ml/.mli          # Full-fidelity OCaml 5.5 lexical token with leading/trailing trivia
│   ├── lexer.ml/.mli          # Lossless byte-exact OCaml 5.5 tokenizer
│   ├── cst.ml/.mli            # Full-fidelity Concrete Syntax Tree for Records, Classes, Codecs
│   ├── cst_parser.ml/.mli     # Lossless OCaml 5.5 CST parser (.ml & .mli, nested modules)
│   ├── cst_printer.ml/.mli    # Exact byte-for-byte CST source reconstructor
│   ├── json_to_udt.ml/.mli    # Capability 0: Schema_ir -> OCaml 5.5 .ml/.mli Records & Classes
│   ├── udt_to_json.ml/.mli    # Capability 1: OCaml 5.5 CST -> Schema_ir -> Schema / Sample JSON
│   ├── codec_runtime.ml/.mli  # Embeddable zero-dependency RFC 8259 Json_runtime module emitter
│   ├── codec_gen.ml/.mli      # Capability 2: Strongly-typed JSON <-> UDT codec generator
│   └── patcher.ml/.mli        # Capability 3: Style-aware, trivia-preserving in-place synchronizer
├── bin/                       # CLI executable `cdd-ocaml`
│   ├── cli_args.ml/.mli       # Pure strongly-typed argv parser
│   ├── cli_runner.ml/.mli     # Capability-injected CLI execution engine (`Cli_runner.io`)
│   └── main.ml/.mli           # Thin OS entrypoint binding `Sys.argv` and `Stdlib` channels
├── tools/                     # Custom static & dynamic quality-gate executables
│   ├── check_doc_coverage.ml/.mli # Audits 100% odoc coverage & bans Obj.magic / partial fns
│   └── check_coverage.ml/.mli     # Audits 100.00% Cobertura XML & Bisect point coverage
└── test/                      # 11 exhaustive unit, property, and OS-process integration suites
    ├── test_runner.ml/.mli    # Zero-dependency deterministic assertion & suite runner
    ├── test_quality_tools.ml/.mli
    ├── test_span_error.ml/.mli
    ├── test_naming.ml/.mli
    ├── test_json.ml/.mli
    ├── test_schema_infer.ml/.mli
    ├── test_lexer_cst.ml/.mli
    ├── test_json_to_udt.ml/.mli
    ├── test_udt_to_json.ml/.mli
    ├── test_codec_gen.ml/.mli # Includes real `ocamlc` compile-and-run round-trip verification
    ├── test_patcher.ml/.mli
    └── test_cli.ml/.mli       # In-memory IO capability tests + real OS subprocess tests
```

---

## Quality Gates & Verification

`cdd-ocaml` enforces uncompromising engineering standards across every `.ml` and `.mli` file in `lib/`, `bin/`, and `tools/`:

1. **Strict Compiler Flags:**
   Compiled under `-w +A-4-40-42-44 -warn-error +A-4-40-42-44 -strict-sequence -strict-formats -short-paths`. Every compiler warning (including Warning 50 unexpected/ambiguous docstrings) is a hard build error.
2. **100% Documentation Coverage:**
   Verified both by `odoc` (`(odoc (warnings fatal))`) and by `tools/check_doc_coverage.exe`, which lexes all `.ml` and `.mli` sources to verify file headers, module/type/record-field/variant-constructor/class/val/method docstrings, and `@param` / `@return` tags on every function.
3. **100% Test Coverage (Function, Line, and Branch/Expression):**
   Verified via `bisect_ppx_ng` instrumentation and enforced by `tools/check_coverage.exe` across both Cobertura XML line/condition metrics and per-file `bisect-ppx-report` expression point counts (`3773 / 3773` points covered—`100.00%`).
4. **Total Type Safety (Zero Escape Hatches):**
   `Obj.magic`, `failwith`, `invalid_arg`, `Option.get`, `List.hd`, `List.tl`, warning suppressions (`[@warning "-..."]`), and coverage exclusions (`[@coverage off]`) are statically banned and audited by `check_doc_coverage.exe`.

Run the entire verification suite in one command:

```sh
make all
```

---

## Further Reading

- **[`USAGE.md`](./USAGE.md)** — Detailed examples for every CLI subcommand, flag reference, generated Record vs Class code, standalone vs shared `Json_runtime` usage, `.mli` interface workflows, and full OCaml SDK recipes.
- **[`ARCHITECTURE.md`](./ARCHITECTURE.md)** — Internal design of the RFC 8259 JSON parser, `Schema_ir` normalization, OCaml 5.5 lossless CST trivia model, surgical patching algorithms, and capability-based CLI testing.

---

## License

Licensed under either of

- Apache License, Version 2.0 ([LICENSE-APACHE](LICENSE-APACHE) or <https://www.apache.org/licenses/Apache-2.0>)
- MIT license ([LICENSE-MIT](LICENSE-MIT) or <https://opensource.org/licenses/MIT>)

at your option.

### Contribution

Unless you explicitly state otherwise, any contribution intentionally submitted
for inclusion in the work by you, as defined in the Apache-2.0 license, shall be
dual licensed as above, without any additional terms or conditions.
