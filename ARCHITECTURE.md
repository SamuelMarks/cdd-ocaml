# `cdd-ocaml` Architecture Specification

Deep-dive engineering reference for the internal architecture, data structures, invariants, and verification pipelines of **`cdd-ocaml`**.

For project overview see [`README.md`](./README.md). For CLI flags, SDK examples, and troubleshooting see [`USAGE.md`](./USAGE.md).

---

## Table of Contents

1. [Architectural Vision & Non-Negotiable Invariants](#1-architectural-vision--non-negotiable-invariants)
2. [System Topology & End-to-End Dataflow](#2-system-topology--end-to-end-dataflow)
   - [2.1 Pipeline Dataflow Diagrams](#21-pipeline-dataflow-diagrams)
   - [2.2 Module Dependency DAG](#22-module-dependency-dag)
3. [Layer 1: Foundation — Spans, Total Errors & Naming](#3-layer-1-foundation--spans-total-errors--naming)
4. [Layer 2: Zero-Dependency JSON Engine & `Schema_ir` Hub](#4-layer-2-zero-dependency-json-engine--schema_ir-hub)
   - [4.1 RFC 8259 Scanner & Parser (`Json`)](#41-rfc-8259-scanner--parser-json)
   - [4.2 Canonical Intermediate Representation (`Schema_ir`)](#42-canonical-intermediate-representation-schema_ir)
   - [4.3 JSON Schema Draft 2020-12 & Draft-07 (`Json_schema`)](#43-json-schema-draft-2020-12--draft-07-json_schema)
   - [4.4 Sample JSON Structural Inference (`Json_infer`)](#44-sample-json-structural-inference-json_infer)
5. [Layer 3: Full-Fidelity OCaml 5.5 Lexer & CST](#5-layer-3-full-fidelity-ocaml-55-lexer--cst)
   - [5.1 Why `compiler-libs` `Parsetree` Was Rejected](#51-why-compiler-libs-parsetree-was-rejected)
   - [5.2 Exact Trivia Ownership Model (`Trivia` & `Token`)](#52-exact-trivia-ownership-model-trivia--token)
   - [5.3 OCaml 5.5 Lexical Disambiguation (`Lexer`)](#53-ocaml-55-lexical-disambiguation-lexer)
   - [5.4 Semi-Structured Hybrid CST (`Cst`, `Cst_parser`, `Cst_printer`)](#54-semi-structured-hybrid-cst-cst-cst_parser-cst_printer)
6. [Layer 4: Bidirectional UDT Synthesis & Extraction](#6-layer-4-bidirectional-udt-synthesis--extraction)
   - [6.1 Record & Class Code Synthesis (`Json_to_udt`)](#61-record--class-code-synthesis-json_to_udt)
   - [6.2 Warning-50-Safe Docstring Placement](#62-warning-50-safe-docstring-placement)
   - [6.3 Semantic UDT Extraction (`Udt_to_json`)](#63-semantic-udt-extraction-udt_to_json)
7. [Layer 5: Standalone `Json_runtime` & Codec Generator](#7-layer-5-standalone-json_runtime--codec-generator)
   - [7.1 Self-Contained `Codec_runtime`](#71-self-contained-codec_runtime)
   - [7.2 Strongly-Typed Codec Synthesis (`Codec_gen`)](#72-strongly-typed-codec-synthesis-codec_gen)
8. [Layer 6: Surgical Trivia-Preserving Synchronizer (`Patcher`)](#8-layer-6-surgical-trivia-preserving-synchronizer-patcher)
   - [8.1 Per-Declaration Formatting Style Detection](#81-per-declaration-formatting-style-detection)
   - [8.2 Surgical Record Field Patching & Semicolon Trivia Transfer](#82-surgical-record-field-patching--semicolon-trivia-transfer)
   - [8.3 Surgical Class Synchronization](#83-surgical-class-synchronization)
   - [8.4 Surgical Codec Subroutine Replacement](#84-surgical-codec-subroutine-replacement)
   - [8.5 Idempotence & Convergence Guarantee](#85-idempotence--convergence-guarantee)
9. [Layer 7: Functional CLI & Capability Injection (`bin/`)](#9-layer-7-functional-cli--capability-injection-bin)
10. [Quality Engineering & Custom Verification Tooling (`tools/` & `test/`)](#10-quality-engineering--custom-verification-tooling-tools--test)
11. [Complexity, Performance & Determinism](#11-complexity-performance--determinism)
12. [Extensibility Guide](#12-extensibility-guide)

---

## 1. Architectural Vision & Non-Negotiable Invariants

`cdd-ocaml` is architected around five strict invariants enforced mechanically by the type checker, custom static analyzers, and test suites:

1. **Zero External Runtime Dependencies (`Stdlib` Only):**
   Neither the `Cdd_ocaml` SDK library (`lib/`), the `cdd-ocaml` CLI (`bin/`), nor the code generated in `--standalone` mode depends on any third-party OPAM package. This eliminates PPX build overhead, OPAM solver conflicts, and upstream compiler-upgrade breakage.
2. **Byte-Exact Lossless Round-Trip Identity:**
   For every valid OCaml 5.5 source string `S` (whether `.ml` or `.mli`, using `LF` or `CRLF`, containing arbitrary comments, docstrings, attributes, functors, GADTs, or effects):
   - `Lexer.tokenize S |> Result.map Lexer.reconstruct = Ok S`
   - `Cst_parser.parse S |> Result.map Cst_printer.print = Ok S`
3. **Single Canonical Hub (`Schema_ir`):**
   JSON Schema Draft 2020-12, JSON Schema Draft-07, Sample JSON payloads, OCaml Records, and OCaml Classes all normalize into—and emit from—a single strongly-typed intermediate representation (`Schema_ir.schema_bundle`). This reduces an $N × M$ translation matrix to $N + M$ linear translators.
4. **Total Error Algebra (Zero Partial Functions, Zero `Obj.magic`):**
   All fallible operations return `('a, Error.t) result`. Unsafe casts (`Obj.magic`), partial `Stdlib` functions (`Option.get`, `List.hd`, `List.tl`), and untyped string exceptions (`failwith`, `invalid_arg`) are statically banned across `lib/`, `bin/`, and `tools/`.
5. **Pure Core, Capability-Injected Shell:**
   Every transformation in `lib/` and `bin/cli_args.ml` is 100% pure and deterministic. All filesystem and `stdio` side effects in `bin/cli_runner.ml` pass through an explicit `Cli_runner.io` record, leaving `bin/main.ml` as a 1-line adapter (`Stdlib.exit (Cdd_ocaml_cli.Cli_runner.run_sys_argv ())`).

---

## 2. System Topology & End-to-End Dataflow

### 2.1 Pipeline Dataflow Diagrams

#### Capability 0 (`from-json`) & Capability 2 (`gen-codecs`)

```mermaid
flowchart TD
  JsonIn(["JSON Text<br/>(Schema 2020-12 / Draft-07 / Sample)"])
  JsonAst["Json.t<br/>(Ordered RFC 8259 AST)"]
  Dispatch{"Json_infer.parse_json_input<br/>(Mode Dispatch)"}
  SchemaParse["Json_schema.of_json"]
  SampleInfer["Json_infer.infer"]
  OcamlIn(["Existing OCaml 5.5 Source<br/>(.ml / .mli via gen-codecs)"])
  Bundle{{"Schema_ir.schema_bundle<br/>(Topologically sorted UDT graph)"}}

  RuntimeEmit["Codec_runtime.emit_ml / emit_mli<br/>(Optional self-contained Json_runtime)"]
  UdtEmit["Json_to_udt.emit_ml / emit_mli<br/>(Records or Classes)"]
  CodecEmit["Codec_gen.emit_codecs_ml / emit_codecs_mli<br/>(to_json / of_json / *_string)"]
  OcamlOut(["Compilable OCaml 5.5 Source<br/>(.ml / .mli)"])

  JsonIn -->|"Json.parse"| JsonAst
  JsonAst --> Dispatch
  Dispatch -->|"Schema"| SchemaParse
  Dispatch -->|"Sample"| SampleInfer
  SchemaParse --> Bundle
  SampleInfer --> Bundle
  OcamlIn -.->|"Cst_parser.parse +<br/>Udt_to_json.extract_schema"| Bundle

  Bundle -->|"--standalone"| RuntimeEmit
  Bundle -->|"from-json"| UdtEmit
  Bundle -->|"--with-codecs / gen-codecs"| CodecEmit

  RuntimeEmit --> OcamlOut
  UdtEmit --> OcamlOut
  CodecEmit --> OcamlOut

  classDef io fill:#f1f5f9,stroke:#475569,stroke-width:1.5px,color:#0f172a
  classDef json fill:#fef9c3,stroke:#ca8a04,stroke-width:1.5px,color:#0f172a
  classDef hub fill:#dbeafe,stroke:#1d4ed8,stroke-width:2px,color:#0f172a
  classDef emit fill:#dcfce7,stroke:#15803d,stroke-width:1.5px,color:#0f172a

  class JsonIn,OcamlIn,OcamlOut io
  class JsonAst,Dispatch,SchemaParse,SampleInfer json
  class Bundle hub
  class RuntimeEmit,UdtEmit,CodecEmit emit
```

#### Capability 1 (`to-json`)

```mermaid
flowchart TD
  OcamlSrc(["OCaml 5.5 Source<br/>(.ml or .mli)"])
  Tokens["Token.t list<br/>(Every byte owned by leading_trivia + text + trailing_trivia)"]
  CstFile["Cst.source_file<br/>(Records, Classes, Codecs, Nested Modules, Raw Items)"]
  Bundle{{"Schema_ir.schema_bundle<br/>(Extracted UDT Graph)"}}

  ToSchema["Json_schema.to_json"]
  ToSample["Json_infer.emit_sample"]
  SchemaOut(["Draft 2020-12 JSON Schema"])
  SampleOut(["Canonical Sample JSON"])

  OcamlSrc -->|"Lexer.tokenize"| Tokens
  Tokens -->|"Cst_parser.parse_tokens"| CstFile
  CstFile -->|"Udt_to_json.extract_schema"| Bundle

  Bundle -->|"--format schema"| ToSchema
  Bundle -->|"--format sample"| ToSample
  ToSchema -->|"Json.to_string"| SchemaOut
  ToSample -->|"Json.to_string"| SampleOut

  classDef io fill:#f1f5f9,stroke:#475569,stroke-width:1.5px,color:#0f172a
  classDef cst fill:#ede9fe,stroke:#6d28d9,stroke-width:1.5px,color:#0f172a
  classDef hub fill:#dbeafe,stroke:#1d4ed8,stroke-width:2px,color:#0f172a
  classDef json fill:#fef9c3,stroke:#ca8a04,stroke-width:1.5px,color:#0f172a

  class OcamlSrc,SchemaOut,SampleOut io
  class Tokens,CstFile cst
  class Bundle hub
  class ToSchema,ToSample json
```

#### Capability 3 (`sync` — Surgical In-Place Update)

```mermaid
flowchart TD
  JsonContract(["JSON Contract<br/>(Schema / Sample)"])
  OcamlFile(["Existing OCaml File<br/>(.ml / .mli)"])

  Bundle{{"Schema_ir.schema_bundle"}}
  OrigCst["Cst.source_file<br/>(Lossless Original CST)"]

  subgraph SyncEngine ["Patcher.sync_cst — Surgical Synchronization"]
    direction TB
    S1["1. Detect LF / CRLF & udt_style<br/>(indent, colon spacing, trailing semi)"]
    S2["2. Patch Record & Class CSTs in place<br/>(preserve trivia, mutable & custom attrs)"]
    S3["3. Splice updated codec bodies<br/>(keep outer trivia; ensure Json_runtime)"]
    S4["4. Keep Raw_structure_item &<br/>custom class members 100% verbatim"]
    S1 --> S2 --> S3 --> S4
  end

  PatchedCst["Patched Cst.source_file"]
  SyncOut(["Byte-Accurate Synchronized OCaml Source"])

  JsonContract -->|"Json.parse +<br/>Json_infer.parse_json_input"| Bundle
  OcamlFile -->|"Lexer.tokenize +<br/>Cst_parser.parse_tokens"| OrigCst

  Bundle --> S1
  OrigCst --> S1
  S4 --> PatchedCst
  PatchedCst -->|"Cst_printer.print"| SyncOut

  style SyncEngine fill:transparent,stroke:#be185d,stroke-width:1.5px,stroke-dasharray: 5 5

  classDef io fill:#f1f5f9,stroke:#475569,stroke-width:1.5px,color:#0f172a
  classDef hub fill:#dbeafe,stroke:#1d4ed8,stroke-width:2px,color:#0f172a
  classDef cst fill:#ede9fe,stroke:#6d28d9,stroke-width:1.5px,color:#0f172a
  classDef patch fill:#fce7f3,stroke:#be185d,stroke-width:1.5px,color:#0f172a

  class JsonContract,OcamlFile,SyncOut io
  class Bundle hub
  class OrigCst,PatchedCst cst
  class S1,S2,S3,S4 patch
```

### 2.2 Module Dependency DAG

Dependencies strictly flow downward across layers (no circular module dependencies exist anywhere in `lib/` or `bin/`):

```mermaid
flowchart TD
  subgraph L7 ["Layer 7: CLI & Capability Shell (bin/)"]
    Main["bin/main"]
    CliRunner["bin/cli_runner"]
    CliArgs["bin/cli_args"]
    Main --> CliRunner --> CliArgs
  end

  subgraph FacadeLayer ["Public SDK Facade"]
    Facade["Cdd_ocaml (Facade)"]
  end

  subgraph L6 ["Layer 6: Surgical Synchronizer"]
    Patcher["Patcher"]
  end

  subgraph L45 ["Layers 4 & 5: UDT Translation & Codec Synthesis"]
    CodecGen["Codec_gen"]
    CodecRuntime["Codec_runtime"]
    JsonToUdt["Json_to_udt"]
    UdtToJson["Udt_to_json"]
    CodecGen --> CodecRuntime
    CodecGen --> UdtToJson
  end

  subgraph L3 ["Layer 3: Lossless OCaml 5.5 Lexer & CST"]
    CstPrinter["Cst_printer"]
    CstParser["Cst_parser"]
    CstMod["Cst"]
    Lexer["Lexer"]
    Token["Token"]
    Trivia["Trivia"]
    CstPrinter --> CstMod
    CstParser --> CstMod
    CstParser --> Lexer
    CstMod --> Token
    Lexer --> Token
    Token --> Trivia
  end

  subgraph L2 ["Layer 2: JSON Engine & Schema_ir Hub"]
    JsonInfer["Json_infer"]
    JsonSchema["Json_schema"]
    SchemaIr{{"Schema_ir"}}
    JsonMod["Json"]
    JsonInfer --> JsonSchema
    JsonInfer --> SchemaIr
    JsonSchema --> SchemaIr
    JsonSchema --> JsonMod
  end

  subgraph L1 ["Layer 1: Foundation"]
    ResSyntax["Result_syntax"]
    ErrorMod["Error"]
    SpanMod["Span"]
    NamingMod["Naming"]
    ResSyntax --> ErrorMod --> SpanMod
  end

  CliRunner --> Facade
  CliArgs --> Facade

  Facade --> Patcher
  Facade --> CodecGen
  Facade --> JsonToUdt
  Facade --> UdtToJson

  Patcher --> CodecGen
  Patcher --> JsonToUdt
  Patcher --> UdtToJson
  Patcher --> CstPrinter
  Patcher --> JsonInfer

  UdtToJson --> CstParser
  UdtToJson --> SchemaIr
  UdtToJson --> JsonInfer
  JsonToUdt --> JsonInfer
  JsonToUdt --> Trivia
  CodecGen --> SchemaIr
  CodecGen --> Trivia

  Trivia --> SpanMod
  JsonMod --> ErrorMod
  SchemaIr --> NamingMod

  style L7 fill:transparent,stroke:#c2410c,stroke-width:1px,stroke-dasharray: 5 5
  style FacadeLayer fill:transparent,stroke:#475569,stroke-width:1px,stroke-dasharray: 5 5
  style L6 fill:transparent,stroke:#be185d,stroke-width:1px,stroke-dasharray: 5 5
  style L45 fill:transparent,stroke:#15803d,stroke-width:1px,stroke-dasharray: 5 5
  style L3 fill:transparent,stroke:#6d28d9,stroke-width:1px,stroke-dasharray: 5 5
  style L2 fill:transparent,stroke:#ca8a04,stroke-width:1px,stroke-dasharray: 5 5
  style L1 fill:transparent,stroke:#334155,stroke-width:1px,stroke-dasharray: 5 5

  classDef cli fill:#ffedd5,stroke:#c2410c,stroke-width:1.5px,color:#0f172a
  classDef facade fill:#f1f5f9,stroke:#334155,stroke-width:2px,color:#0f172a
  classDef patch fill:#fce7f3,stroke:#be185d,stroke-width:1.5px,color:#0f172a
  classDef emit fill:#dcfce7,stroke:#15803d,stroke-width:1.5px,color:#0f172a
  classDef cst fill:#ede9fe,stroke:#6d28d9,stroke-width:1.5px,color:#0f172a
  classDef json fill:#fef9c3,stroke:#ca8a04,stroke-width:1.5px,color:#0f172a
  classDef hub fill:#dbeafe,stroke:#1d4ed8,stroke-width:2px,color:#0f172a
  classDef found fill:#e2e8f0,stroke:#334155,stroke-width:1.5px,color:#0f172a

  class Main,CliRunner,CliArgs cli
  class Facade facade
  class Patcher patch
  class CodecGen,CodecRuntime,JsonToUdt,UdtToJson emit
  class CstPrinter,CstParser,CstMod,Lexer,Token,Trivia cst
  class JsonInfer,JsonSchema,JsonMod json
  class SchemaIr hub
  class ResSyntax,ErrorMod,SpanMod,NamingMod found
```

---

## 3. Layer 1: Foundation — Spans, Total Errors & Naming

### `Span` (`lib/span.ml`, `lib/span.mli`)
Tracks exact source locations using a half-open interval `[start_pos, end_pos)` of `position = { offset : int; line : int; column : int }`:
- `offset` is 0-based in raw UTF-8 bytes, enabling exact string slicing.
- `line` and `column` are 1-based; advancing across `0x0A` (`LF`) increments `line` and resets `column` to `1`.

### `Error` & `Result_syntax` (`lib/error.ml`, `lib/result_syntax.ml`)
`Error.t` pairs an optional `Span.t` with a closed 12-variant algebraic sum `Error.kind`:
- **JSON & Schema layer:** `Json_lex_error`, `Json_parse_error`, `Schema_validation_error`, `Inference_error`
- **OCaml CST & UDT layer:** `Ocaml_lex_error`, `Ocaml_parse_error`, `Unsupported_udt_construct`, `Udt_not_found`, `Duplicate_field`
- **CLI & Sync layer:** `Cli_usage_error`, `Drift_detected`, `File_io_error`

`Result_syntax` provides monadic `( let* )`, functorial `( let+ )`, applicative `( and+ )`, and list traversals (`map_list`, `fold_left_m`, `iter_list`) specialized to `('a, Error.t) result`.

### `Naming` (`lib/naming.ml`, `lib/naming.mli`)
Implements a deterministic identifier pipeline:
1. **`to_snake_case`:** Splits camelCase (`userId` -> `user_id`), acronym runs (`HTTPCode` -> `http_code`), and non-alphanumeric separators (`x-request-id` -> `x_request_id`). Identifiers starting with an ASCII digit receive an `f_` prefix (`2fa` -> `f_2fa`); empty stems normalize to `"field"`.
2. **`sanitize_ocaml_ident`:** Appends a trailing underscore `_` whenever the normalized stem matches any of the 52 OCaml 5.5 reserved keywords (including `effect`, `method`, `object`, `type`, `val`, `module`, etc.).
3. **`deduplicate_field_names`:** Assigns monotonic numeric suffixes (`_2`, `_3`, ...) when distinct JSON keys normalize to the same OCaml identifier (e.g., `"userId"` and `"user_id"`), preserving the 1-to-1 mapping back to each field's exact original `json_name`.

---

## 4. Layer 2: Zero-Dependency JSON Engine & `Schema_ir` Hub

### 4.1 RFC 8259 Scanner & Parser (`Json`)

`lib/json.ml` implements a strict, recursive-descent RFC 8259 parser and serializer without `Scanf`, `Str`, or external lexer generators:

- **Ordered Objects:** `Object of (string * t) list` intentionally uses an association list rather than a hash table or sorted map so JSON Schema property declarations and Sample JSON keys preserve their exact author-written order end-to-end.
- **Exact Numeric Representation:** Integer tokens without `.` or `e`/`E` are parsed via `int_of_string_opt` into `Int of int` (63-bit signed integer on 64-bit OCaml 5.5). Numbers with fractional/exponent parts—or integer literals overflowing 63-bit `int`—fall back cleanly to `Float of float`. Non-finite floats (`nan`, `infinity`) serialize deterministically as `null` to maintain strict RFC 8259 output validity.
- **Full Unicode Surrogate Decoding:** `\uXXXX` escapes are decoded into UTF-8 byte sequences, including UTF-16 high/low surrogate pairs (`0xD800..0xDBFF` followed by `\uDC00..\uDFFF`) mapped to 4-byte supplementary-plane UTF-8 codepoints (`U+10000..U+10FFFF`). Invalid or lone surrogates produce spanned `Json_lex_error` diagnostics.

### 4.2 Canonical Intermediate Representation (`Schema_ir`)

`Schema_ir` decouples JSON formats from OCaml concrete syntax through an $N + M$ hub-and-spoke topology:

```mermaid
flowchart LR
  subgraph Inputs ["N Input Representations"]
    direction TB
    In2020["JSON Schema<br/>Draft 2020-12"]
    In07["JSON Schema<br/>Draft-07"]
    InSample["Sample JSON<br/>(Object / Object Array)"]
    InRec["OCaml 5.5 Records<br/>(.ml / .mli)"]
    InCls["OCaml 5.5 Classes<br/>(.ml / .mli)"]
  end

  Hub{{"Schema_ir.schema_bundle<br/>root + topologically sorted UDTs<br/>(Record | Class, fields, typ, doc)"}}

  subgraph Outputs ["M Target Artifacts"]
    direction TB
    Out2020["JSON Schema<br/>Draft 2020-12"]
    OutSample["Canonical<br/>Sample JSON"]
    OutRec["OCaml 5.5 Records<br/>(.ml & .mli)"]
    OutCls["OCaml 5.5 Classes<br/>(.ml & .mli)"]
    OutCodecs["Typed JSON Codecs<br/>(to_json / of_json)"]
  end

  In2020 -->|"Json_schema.of_json"| Hub
  In07 -->|"Json_schema.of_json"| Hub
  InSample -->|"Json_infer.infer"| Hub
  InRec -->|"Udt_to_json.extract_schema"| Hub
  InCls -->|"Udt_to_json.extract_schema"| Hub

  Hub -->|"Json_schema.to_json"| Out2020
  Hub -->|"Json_infer.emit_sample"| OutSample
  Hub -->|"Json_to_udt"| OutRec
  Hub -->|"Json_to_udt"| OutCls
  Hub -->|"Codec_gen"| OutCodecs

  style Inputs fill:transparent,stroke:#ca8a04,stroke-width:1px,stroke-dasharray: 5 5
  style Outputs fill:transparent,stroke:#15803d,stroke-width:1px,stroke-dasharray: 5 5

  classDef inJson fill:#fef9c3,stroke:#ca8a04,stroke-width:1.5px,color:#0f172a
  classDef inOcaml fill:#ede9fe,stroke:#6d28d9,stroke-width:1.5px,color:#0f172a
  classDef hub fill:#dbeafe,stroke:#1d4ed8,stroke-width:2px,color:#0f172a
  classDef outNode fill:#dcfce7,stroke:#15803d,stroke-width:1.5px,color:#0f172a

  class In2020,In07,InSample inJson
  class InRec,InCls inOcaml
  class Hub hub
  class Out2020,OutSample,OutRec,OutCls,OutCodecs outNode
```

- **`typ`:** `T_bool | T_int | T_float | T_string | T_any_json | T_option of typ | T_list of typ | T_ref of string`
  - `Schema_ir.wrap_option` is idempotent (`wrap_option (T_option t) = T_option t`), preventing nested `'a option option` anomalies when optionality and nullability coincide.
- **`field`:** Captures `ocaml_name`, `json_name`, `field_type`, `required`, `mutable_field`, and `doc`.
- **`udt`:** Captures `ocaml_type_name`, `json_title`, `flavor` (`Record` | `Class`), `fields`, and `doc`.
- **Topological Sort & Cycle Detection (`sort_definitions` / `has_cycle`):**
  OCaml requires referenced types to be declared *before* their dependents unless joined in a mutually recursive `type ... and ...` or `class ... and ...` group. `Schema_ir.sort_definitions` runs deterministic post-order DFS over `T_ref` edges so leaf UDTs always precede composite UDTs, while `Schema_ir.has_cycle` detects self- or mutual-recursion cycles so `Json_to_udt` and `Codec_gen` emit `and` / `let rec` groups automatically.

### 4.3 JSON Schema Draft 2020-12 & Draft-07 (`Json_schema`)

- **Auto-Detection (`is_json_schema`):** Distinguishes JSON Schema documents from Sample JSON payloads by checking for `$schema`, `$ref`, boolean root schemas, or valid `"type"` facets accompanied by schema keywords (`properties`, `items`, `$defs`, `definitions`, `required`, `anyOf`, `oneOf`, `additionalProperties`).
- **Local `$ref` Pointer Resolution:** Resolves both `#/$defs/<Name>` (Draft 2020-12) and `#/definitions/<Name>` (Draft-07), including RFC 6901 JSON Pointer unescaping (`~1` -> `/`, `~0` -> `~`) and `#` root self-references. An active-resolution set prevents infinite recursion when traversing cyclic `$ref` graphs.
- **Nullability Normalization:** Supports both Draft 2020-12 type unions (`"type": ["string", "null"]`) and `anyOf` / `oneOf` two-branch nullable unions (`[{"$ref": "#/$defs/Node"}, {"type": "null"}]`), translating them into `T_option inner`.
- **Inline Anonymous Child Objects:** Nested `{ "type": "object", "properties": { ... } }` schemas inside fields or array `items` are lifted into standalone named sibling UDTs (e.g., `<parent>_<field>` or `<title>`) and replaced with `T_ref child_name`.

### 4.4 Sample JSON Structural Inference (`Json_infer`)

When inferring schemas from example JSON payloads (`--mode sample` or auto-detected sample data):
- A root `Object` infers a root UDT and recursively lifts nested objects into child UDTs.
- A non-empty root `Array` of `Object`s unifies all element objects across a structural type lattice:
  - `T + T -> T`
  - `T_int + T_float -> T_float`
  - `T_any_json (from null) + T -> T_option T`
  - `T_list a + T_list b -> T_list (unify a b)`
  - Incompatible types (`T_int + T_string`) widen safely to `T_any_json` (`Json_runtime.json`).
  - Fields present in every element with non-null values stay `required = true`; fields omitted in at least one element become `required = false` with `T_option`.

```mermaid
flowchart BT
  TInt["T_int"]
  TFloat["T_float"]
  TStr["T_string"]
  TBool["T_bool"]
  TRef["T_ref udt"]
  TNull["Json.Null<br/>(T_option T_any_json)"]

  TOptFloat["T_option T_float"]
  TOptStr["T_option T_string"]
  TOptBool["T_option T_bool"]
  TOptRef["T_option (T_ref udt)"]

  TAny["T_any_json<br/>(Json_runtime.json)"]
  TOptAny["T_option T_any_json"]

  TInt -->|"widen numeric"| TFloat
  TFloat -->|"null / omitted"| TOptFloat
  TStr -->|"null / omitted"| TOptStr
  TBool -->|"null / omitted"| TOptBool
  TRef -->|"null / omitted"| TOptRef

  TNull -->|"unify with T_float"| TOptFloat
  TNull -->|"unify with T_string"| TOptStr
  TNull -->|"unify with T_bool"| TOptBool
  TNull -->|"unify with T_ref"| TOptRef

  TFloat -.->|"incompatible peer"| TAny
  TStr -.->|"incompatible peer"| TAny
  TBool -.->|"incompatible peer"| TAny
  TRef -.->|"incompatible peer"| TAny
  TAny -->|"null / omitted"| TOptAny
  TOptFloat -.->|"incompatible option"| TOptAny
  TOptStr -.->|"incompatible option"| TOptAny

  classDef base fill:#fef9c3,stroke:#ca8a04,stroke-width:1.5px,color:#0f172a
  classDef opt fill:#dbeafe,stroke:#1d4ed8,stroke-width:1.5px,color:#0f172a
  classDef top fill:#fce7f3,stroke:#be185d,stroke-width:2px,color:#0f172a

  class TInt,TFloat,TStr,TBool,TRef,TNull base
  class TOptFloat,TOptStr,TOptBool,TOptRef opt
  class TAny,TOptAny top
```

---

## 5. Layer 3: Full-Fidelity OCaml 5.5 Lexer & CST

### 5.1 Why `compiler-libs` `Parsetree` Was Rejected

Using OCaml's internal `compiler-libs` parser (`Parser` + `Parsetree` + `Pprintast`) makes surgical trivia-preserving updates impossible for four fundamental reasons:

1. **Lossy Lexing:** The compiler lexer discards horizontal whitespace, blank lines, regular `(* ... *)` comments, trailing semicolons, and optional parentheses before building `Parsetree`.
2. **Heuristic Docstring Attachment:** `Parsetree` converts `(** ... *)` comments into `[@ocaml.doc]` attributes using distance heuristics, losing exact comment delimiters and indentation.
3. **Whole-AST Reformatting:** Pretty-printing a modified `Parsetree` via `Pprintast` or `ocamlformat` reformats the *entire* file, creating massive noisy diffs and clobbering hand-aligned code.
4. **Compiler Internal Coupling:** `Parsetree` changes breakingly on every minor OCaml release (`5.2 -> 5.3 -> 5.4 -> 5.5`).

Instead, `cdd-ocaml` implements a dedicated Roslyn / `rust-analyzer`-style **Full-Fidelity Concrete Syntax Tree** tailored specifically to OCaml 5.5.

### 5.2 Exact Trivia Ownership Model (`Trivia` & `Token`)

Every character in an OCaml source file belongs to **at most one and at least one** `Token.t`:

```mermaid
flowchart TD
  Src(["Raw OCaml Source Bytes:<br/>(* Lead doc/comment *) + LF + '  id : int; (* inline note *)' + LF"])

  subgraph Tok1 ["Token 1 — Lident ('id')"]
    direction TB
    T1L["leading_trivia:<br/>1. Block_comment #quot;(* Lead doc/comment *)#quot;<br/>2. Newline (LF 0x0A)<br/>3. Whitespace #quot;  #quot;"]
    T1X["text: #quot;id#quot;"]
    T1T["trailing_trivia:<br/>1. Whitespace #quot; #quot;"]
    T1L --> T1X --> T1T
  end

  subgraph Tok2 ["Token 2 — Colon (':')"]
    direction TB
    T2L["leading_trivia: []"]
    T2X["text: #quot;:#quot;"]
    T2T["trailing_trivia:<br/>1. Whitespace #quot; #quot;"]
    T2L --> T2X --> T2T
  end

  subgraph Tok3 ["Token 3 — Lident ('int')"]
    direction TB
    T3L["leading_trivia: []"]
    T3X["text: #quot;int#quot;"]
    T3T["trailing_trivia: []"]
    T3L --> T3X --> T3T
  end

  subgraph Tok4 ["Token 4 — Semicolon (';')"]
    direction TB
    T4L["leading_trivia: []"]
    T4X["text: #quot;;#quot;"]
    T4T["trailing_trivia:<br/>1. Whitespace #quot; #quot;<br/>2. Block_comment #quot;(* inline note *)#quot;<br/>3. Newline (LF 0x0A)"]
    T4L --> T4X --> T4T
  end

  Reconstruct(["Token.list_to_string / Cst_printer.print:<br/>concat(leading_trivia + text + trailing_trivia) == Exact Input Bytes"])

  Src --> T1L
  Src --> T2L
  Src --> T3L
  Src --> T4L

  T1T --> Reconstruct
  T2T --> Reconstruct
  T3T --> Reconstruct
  T4T --> Reconstruct

  style Tok1 fill:transparent,stroke:#6d28d9,stroke-width:1.5px,stroke-dasharray: 4 4
  style Tok2 fill:transparent,stroke:#6d28d9,stroke-width:1.5px,stroke-dasharray: 4 4
  style Tok3 fill:transparent,stroke:#6d28d9,stroke-width:1.5px,stroke-dasharray: 4 4
  style Tok4 fill:transparent,stroke:#6d28d9,stroke-width:1.5px,stroke-dasharray: 4 4

  classDef io fill:#f1f5f9,stroke:#475569,stroke-width:1.5px,color:#0f172a
  classDef trivia fill:#fef9c3,stroke:#ca8a04,stroke-width:1px,color:#0f172a
  classDef core fill:#ede9fe,stroke:#6d28d9,stroke-width:2px,color:#0f172a

  class Src,Reconstruct io
  class T1L,T1T,T2L,T2T,T3L,T3T,T4L,T4T trivia
  class T1X,T2X,T3X,T4X core
```

**Deterministic Split Rule (`Lexer`):**
1. After scanning a token's core `text`, the lexer scans **same-line** horizontal whitespace (`' '`, `'\x09'`, `'\x0c'`) and **same-line** comments (`(* ... *)` that do not follow a newline) up to **and including** the first line ending (`LF` `0x0A` or `CRLF` `0x0D 0x0A`). All of these attach to the current token's **`trailing_trivia`**.
2. All subsequent blank lines, standalone block comments, `(** ... *)` docstrings, `#` line directives, and indentation whitespace before the next token attach to that next token's **`leading_trivia`**.
3. Any trailing comments or blank lines after the final token in the file attach to `eof.leading_trivia` on the terminal `Token.Eof` sentinel.

Because of this invariant, `Cst_printer.print` requires **zero formatting logic**: it simply flattens the CST back to `Token.t list` and concatenates `leading_trivia + text + trailing_trivia` for every token!

### 5.3 OCaml 5.5 Lexical Disambiguation (`Lexer`)

`lib/lexer.ml` accurately scans the full OCaml 5.5 lexical grammar:
- **Nested Comments with Embedded Strings:** OCaml comments nest arbitrarily (`(* outer (* "*) inside string" *) outer *)`). The comment scanner tracks nesting depth *and* scans string literals (`"..."`) and quoted strings (`{id|...|id}`) inside comments so `"*)"` inside a commented-out string never prematurely closes a comment!
- **Docstrings vs Empty Comments:** `(** ... *)` (3+ characters inside delimiters where the third char is not `*` closing `(**)`) is classified as `Trivia.Doc_comment`, whereas `(**)` and `(*** ... *)` are classified according to OCaml `odoc` lexical rules.
- **Quoted Strings:** `{|...|}` and `{delim|...|delim}` with arbitrary lowercase `[a-z_]*` delimiters.
- **Character vs Type-Variable Quotes:** Distinguishes `'a'` / `'\x0a'` / `'\123'` (`Char_lit`) from polymorphic type variables `'a` / `'key` (`Quote` + `Lident`) and prime-suffixed identifiers `x'`.
- **Attributes & Labels:** Distinguishes `[@` (`Lbracket_at`), `[@@` (`Lbracket_atat`), `[@@@` (`Lbracket_atatat`), labeled arguments `~foo:` (`Label "foo"`), optional arguments `?bar:` (`Opt_label "bar"`), and binding operators (`let*`, `let+`, `and*`, `and+`).

### 5.4 Semi-Structured Hybrid CST (`Cst`, `Cst_parser`, `Cst_printer`)

Rather than modeling all ~180 expression forms of OCaml (which `cdd-ocaml` never needs to mutate), `Cst.structure_item` uses a **semi-structured hybrid CST**:

```mermaid
flowchart TD
  Root["Cst.source_file<br/>{ items : structure_item list; eof : Token.t }"]

  TypeGrp["Type_decl_group<br/>(type ... and ...)"]
  ClassGrp["Class_decl_group<br/>(class ... and ...)"]
  CodecGrp["Codec_decl_group<br/>(let/val *_to_json / *_of_json)"]
  ModDecl["Module_decl<br/>(module M = struct/sig ... end)"]
  RawItem["Raw_structure_item<br/>(Token.t list — 100% intact)"]

  RecKind["Record_type<br/>{ lbrace; fields : record_field list; rbrace }"]
  OtherKind["Other_type<br/>(Variants / GADTs / Aliases as Token.t list)"]

  CfVal["Cf_val<br/>(val [mutable] x : typ)"]
  CfMeth["Cf_method<br/>(getters, setters & custom methods)"]
  CfOther["Cf_other<br/>(inherit / initializer / constraint)"]

  Root --> TypeGrp
  Root --> ClassGrp
  Root --> CodecGrp
  Root --> ModDecl
  Root --> RawItem

  TypeGrp --> RecKind
  TypeGrp --> OtherKind

  ClassGrp --> CfVal
  ClassGrp --> CfMeth
  ClassGrp --> CfOther

  ModDecl -.->|"recursive mod_items"| TypeGrp
  ModDecl -.->|"recursive mod_items"| ClassGrp
  ModDecl -.->|"recursive mod_items"| CodecGrp

  classDef root fill:#dbeafe,stroke:#1d4ed8,stroke-width:2px,color:#0f172a
  classDef deep fill:#dcfce7,stroke:#15803d,stroke-width:1.5px,color:#0f172a
  classDef raw fill:#f1f5f9,stroke:#475569,stroke-width:1.5px,color:#0f172a
  classDef modNode fill:#ede9fe,stroke:#6d28d9,stroke-width:1.5px,color:#0f172a

  class Root root
  class TypeGrp,ClassGrp,CodecGrp,RecKind,CfVal,CfMeth deep
  class ModDecl modNode
  class RawItem,OtherKind,CfOther raw
```

- **`Type_decl_group of type_decl list`:** Deeply parses record declarations (`Record_type { lbrace; fields; rbrace }`, field `mutable` flags, structured `type_expr`, field `[@...]` attributes, semicolons, and declaration `[@@...]` attributes), while storing variant/alias/GADT/OCaml-5.5-external types losslessly in `Other_type of Token.t list`.
- **`Class_decl_group of class_decl list`:** Deeply parses `class ... = object ... end` (in `.ml`) and `class ... : ... object ... end` (in `.mli`), including labeled constructor `class_param`s, `Cf_val` instance variables, `Cf_method` getters/setters/custom methods, and `Cf_other` (`inherit`, `initializer`, `constraint`).
- **`Codec_decl_group of codec_binding list`:** Recognizes `let [rec] <udt>_(to_json|of_json|to_json_string|of_json_string) ...` (in `.ml`) and `val <udt>_(to_json|...) : ...` (in `.mli`), isolating the header keyword (`cb_lead_kw`), function identifier, and body tokens (`cb_body_tokens`).
- **`Module_decl`:** Recursively descends into `module Name ... = struct ... end` and `module Name : sig ... end` so UDTs and codecs inside submodules are extracted and synchronized seamlessly.
- **`Raw_structure_item of Token.t list`:** Every other top-level construct (`open`, `include`, functors, exceptions, custom `let` functions, standalone `[@@@...]` attributes) is balanced across `struct..end`, `sig..end`, `object..end`, `begin..end`, `(..)`, `[..]`, `{..}` delimiters and stored 100% intact.

---

## 6. Layer 4: Bidirectional UDT Synthesis & Extraction

### 6.1 Record & Class Code Synthesis (`Json_to_udt`)

Given a `Schema_ir.schema_bundle`, `Json_to_udt` synthesizes idiomatic `.ml` (`emit_ml`) and `.mli` (`emit_mli`) declarations:

- **Records:** Identical syntax in `.ml` and `.mli`:
  ```ocaml
  (** Summary docstring. *)
  type user = {
    id : int;  (** Field docstring. *)
    display_name : string option [@json.key "displayName"];  (** Field docstring. *)
  }
  ```
- **Classes (`.ml` vs `.mli`):**
  - In `.ml`: Labeled constructor parameters `~(field : typ)` terminated by `()` feed private-by-convention backing variables `val [mutable] <field>_ : <typ> = <field>`, exposed via public typed getter methods `method <field> : <typ> = <field>_` (carrying any `[@json.key]` / `[@json.nullable]` attributes) and, when `mutable_field = true`, typed setters `method set_<field> (v : <typ>) : unit = <field>_ <- v`.
  - In `.mli`: Emits curried constructor type arrows `<field>:<typ> -> ... -> unit -> object ... end` with `val [mutable] <field>_ : <typ>` and `method <field> : <typ>`.

### 6.2 Warning-50-Safe Docstring Placement

OCaml's `odoc` parser (`Warning 50: unexpected documentation comment`) enforces subtle rules that naive code generators frequently violate:
1. **Record fields:** Placing `(** ... *)` *after* `;` on the same line unambiguously attaches the docstring to the preceding record field without conflicting with `[@json.key]` attributes before `;`.
2. **Empty `object end` classes:** Writing `object end` with a single space (`" "`) ensures there is no floating docstring inside an empty class body.
3. **Sanitizing `"*)"` in JSON descriptions:** `Trivia.format_docstring` safely escapes any `"*)"` sequence inside upstream JSON Schema `"description"` strings (`"* )"`), preventing comment-injection syntax errors in generated OCaml files!

### 6.3 Semantic UDT Extraction (`Udt_to_json`)

`Udt_to_json.extract_schema` walks `Cst.source_file` (recursing into `Module_decl` blocks) to reconstruct `Schema_ir.schema_bundle`:
- **Records:** Reads `rf_mutable`, `rf_name`, `rf_type`, `[@json.key]` / `[@key]`, `[@json.nullable]` (distinguishing `required = true` nullable `'a option` from `required = false` optional `'a option`), and leading or trailing `(** ... *)` docstrings (stripping `@param` / `@return` tags via `clean_doc_prose` so JSON Schema `"description"` fields contain clean prose).
- **Empty Object Types:** Recognizes `type t = unit [@@json.empty_object]` as a zero-field `Record` UDT and `class t () = object end` as a zero-field `Class` UDT.
- **Classes:** Matches zero-parameter getter methods (`method <name> : <typ>`) with corresponding constructor labels and `val mutable <name>_` backing fields (ignoring `set_<name>` setter methods and multi-argument business methods).

---

## 7. Layer 5: Standalone `Json_runtime` & Codec Generator

### 7.1 Self-Contained `Codec_runtime`

`Codec_runtime.emit_ml ()` and `Codec_runtime.emit_mli ()` emit a self-contained, strict-warning-clean, 100% `odoc`-documented `module Json_runtime` containing:
- `type json` (`Null | Bool | Int | Float | String | Array | Object`)
- `type decode_error` (`Type_mismatch | Missing_field | Invalid_json`)
- `parse_string : string -> (json, decode_error) result`
- `to_string : ?pretty:bool -> json -> string`
- Primitive & combinator decoders: `expect_object`, `find_field`, `decode_bool`, `decode_int`, `decode_float`, `decode_string`, `decode_nullable`, `decode_list`.

Every generated file with `--standalone` is verified by `test_codec_gen.ml` to pass `tools/check_doc_coverage.exe` with **zero violations** and compile + execute under real `ocamlc` with `-w +A-4-40-42-44 -warn-error +A-4-40-42-44`!

### 7.2 Strongly-Typed Codec Synthesis (`Codec_gen`)

- **$O(1)$ Breadcrumb Path Tracking:** Decoder functions pass `rev_path : string list` downward by prepending the current property key (`"shipping" :: path`) or array index (`"[2]" :: path`) in $O(1)$ time without allocating formatted strings on the happy path. `List.rev` is called **only** on the cold error path when constructing `Type_mismatch` or `Missing_field`.
- **Flavor Polymorphism:** Records access fields via `value.field` and construct `{ field = f_0; ... }`; Classes access properties via `value#field` and construct `new cls ~field:f_0 ()`.
- **Mutual Recursion:** When `Schema_ir.has_cycle bundle.definitions` is `true`, `Codec_gen` groups all `<udt>_to_json` functions into a single `let rec ... and ...` block and all `<udt>_of_json` functions into a second `let rec ... and ...` block, followed by `<udt>_to_json_string` and `<udt>_of_json_string` wrappers.

---

## 8. Layer 6: Surgical Trivia-Preserving Synchronizer (`Patcher`)

`lib/patcher.ml` is the heart of Capability 3 (`cdd-ocaml sync`). Rather than regenerating files from scratch, `Patcher.sync_cst` performs targeted CST surgery.

### 8.1 Per-Declaration Formatting Style Detection

Before touching a declaration, `Patcher` inspects the CST:
- `detect_file_newline` checks whether any `Trivia.Newline` in the file uses `CRLF` (`"\x0d\x0a"`) vs `LF` (`"\x0a"`).
- `detect_record_style` inspects the first existing `record_field` to capture:
  - `indent` (e.g., `"  "`, `"    "`, or `"\x09"`),
  - `colon_prefix` and `colon_suffix` (e.g., `" : "` vs `": "`),
  - `trailing_semi` (whether the final field before `}` ends with `;`).
- `detect_class_style` captures member indentation inside `object ... end`.

### 8.2 Surgical Record Field Patching & Semicolon Trivia Transfer

When synchronizing an existing `Record_type { lbrace; fields; rbrace }` against target `Schema_ir.udt`:

```mermaid
flowchart TD
  Start["Existing Cst.record_field list +<br/>Target Schema_ir.udt"]
  Index["Index existing fields by canonical JSON key:<br/>Option.value ~default:rf_name.text (extract_json_key_attr rf_attrs)"]
  Match{"Target field key exists<br/>in CST index?"}

  Keep["Update Kept Field in Place:<br/>- Preserve rf_name.leading_trivia & rf_mutable<br/>- Reuse rf_type if semantically equal<br/>- Keep custom [@...] attrs; sync [@json.*]<br/>- Preserve rf_semi.trailing_trivia"]
  Add["Synthesize New Field:<br/>- Format with detected udt_style<br/>- Attach Warning-50-safe docstring"]
  Drop["Omit Removed CST Fields"]
  Semi["Normalize Final Semicolon:<br/>Transfer inline comment + newline trivia<br/>when adding or stripping ';'"]
  Done(["Patched Record_type CST"])

  Start --> Index --> Match
  Match -->|"Yes"| Keep --> Semi
  Match -->|"No (Added)"| Add --> Semi
  Index -.->|"Unmatched old key"| Drop --> Semi
  Semi --> Done

  classDef io fill:#f1f5f9,stroke:#475569,stroke-width:1.5px,color:#0f172a
  classDef cst fill:#ede9fe,stroke:#6d28d9,stroke-width:1.5px,color:#0f172a
  classDef patch fill:#fce7f3,stroke:#be185d,stroke-width:1.5px,color:#0f172a
  classDef emit fill:#dcfce7,stroke:#15803d,stroke-width:1.5px,color:#0f172a

  class Start,Done io
  class Index,Match cst
  class Keep,Drop,Semi patch
  class Add emit
```

1. **Canonical Key Indexing:** Each existing `Cst.record_field` is indexed by `Option.value ~default:rf.rf_name.text (Cst.extract_json_key_attr rf.rf_attrs)`. Thus even if a field was renamed in OCaml, matching by its JSON wire key finds the exact existing CST node!
2. **Updating Kept Fields in Place:**
   - `rf_mutable` is preserved from the existing CST node (or added if `ir_field.mutable_field` is set).
   - `rf_name.leading_trivia` (which owns any comment or docstring above the field and its exact indentation) is preserved verbatim.
   - `rf_type` is replaced *only* if `Udt_to_json.cst_type_to_ir rf.rf_type` differs semantically from `ir_field.field_type`—meaning custom parenthesization or qualified type paths (`Json.t` vs `Json_runtime.json`) stay untouched when types haven't changed!
   - Non-managed user attributes (e.g. `[@custom]`) in `rf_attrs` are retained while `[@json.key]` and `[@json.nullable]` are synchronized.
   - Inline comments in `rf_semi.trailing_trivia` (e.g. `; (* primary key *)`) are preserved on the field!
3. **Semicolon Normalization on Insertions/Deletions:**
   - If the previous final field had no `;` (`trailing_semi = false`) and a new field is appended after it, `Patcher` synthesizes a `;` token on the previous field and transfers its trailing inline comment + newline onto the new `;` token so no inline comment is displaced.
   - Conversely, if the final field is deleted and `trailing_semi = false`, the new final field's `;` is cleanly stripped while transferring its `trailing_trivia` onto the last token of the field's type/attributes.
4. **Empty <-> Non-Empty Transitions:** Smoothly transitions between `type t = unit [@@json.empty_object]` and `type t = { ... }` while preserving `td_lead_kw.leading_trivia` (header docstrings and comments).

### 8.3 Surgical Class Synchronization

When synchronizing an existing `Cst.class_decl`:
- Synchronizes labeled constructor parameters (`cd_params`) in `.ml` or arrow types (`cd_pre_object`) in `.mli`, keeping the trailing `()` unit parameter.
- Updates kept `Cf_val` backing fields and `Cf_method` getters/setters in place, preserving their leading docstrings/comments and custom attributes.
- Appends newly added property `val`/`method` pairs and removes deleted property `val`/`method`/`set_*` members.
- **Preserves all custom class items:** Any `Cf_other` (`inherit`, `initializer`, `constraint`) and any `Cf_method` that is not a managed property getter/setter (such as multi-parameter methods `method validate ctx = ...` or `private` helpers) remain completely untouched in their relative positions!

### 8.4 Surgical Codec Subroutine Replacement

When `options.sync_codecs = true`:
- Each existing `Cst.codec_binding` in a `Codec_decl_group` has its body regenerated via `Codec_gen.emit_single_binding ~include_doc:false` (for `.ml`) or `Codec_gen.emit_single_sig ~include_doc:false` (for `.mli`), parsed back into fresh CST tokens, and **spliced with**:
  - the original `cb_lead_kw.leading_trivia` (preserving all comments/docstrings *above* the codec function), and
  - the final token's original `trailing_trivia` (preserving any same-line comment *after* the codec function).
- Any missing codec roles for existing or newly added UDTs are appended cleanly at the end of the module/file, and if `options.standalone = true` and `module Json_runtime` is not yet present in the CST, `Codec_runtime` is prepended before the first UDT declaration.

### 8.5 Idempotence & Convergence Guarantee

For any valid `Schema_ir.schema_bundle` $B$ and valid OCaml CST $C$:

```ocaml
let c1 = Patcher.sync_cst b c in
Result.bind c1 (Patcher.sync_cst b) = c1
```

```mermaid
flowchart LR
  C0(["Initial CST (C)"])
  C1{{"Synchronized CST (C1)<br/>Fixed Point"}}
  Check{"sync --check:<br/>String.equal src out?"}
  Ok0(["Exit 0<br/>(Zero Drift)"])
  Err1(["Exit 1<br/>(Drift_detected)"])

  C0 -->|"Patcher.sync_cst B"| C1
  C1 -->|"Patcher.sync_cst B (C1 == C1)"| C1
  C1 -->|"Cst_printer.print"| Check
  Check -->|"true"| Ok0
  Check -->|"false"| Err1

  classDef io fill:#f1f5f9,stroke:#475569,stroke-width:1.5px,color:#0f172a
  classDef fix fill:#dbeafe,stroke:#1d4ed8,stroke-width:2px,color:#0f172a
  classDef gate fill:#fef9c3,stroke:#ca8a04,stroke-width:1.5px,color:#0f172a
  classDef pass fill:#dcfce7,stroke:#15803d,stroke-width:1.5px,color:#0f172a
  classDef fail fill:#fce7f3,stroke:#be185d,stroke-width:1.5px,color:#0f172a

  class C0 io
  class C1 fix
  class Check gate
  class Ok0 pass
  class Err1 fail
```

On the second run, every target UDT exists, every field's IR type and managed attributes already match $B$ (so CST type/attribute tokens are reused verbatim), and codec token sequences match byte-for-byte. This property is directly exploited by `cdd-ocaml sync --check`, which computes `String.equal ocaml_src updated` to detect schema drift with zero false positives.

---

## 9. Layer 7: Functional CLI & Capability Injection (`bin/`)

The CLI executable is split into three modules to achieve 100% deterministic testability without mocking frameworks:

```mermaid
flowchart LR
  OsEnv["OS Runtime (bin/main.ml)<br/>Sys.argv + binary Stdlib channels"]
  TestEnv["Unit Suite (test/test_cli.ml)<br/>In-memory Hashtbl virtual FS"]

  IoCap["Cli_runner.io<br/>Capability Record"]
  Runner["Cli_runner.run ~io argv"]
  Parser["Cli_args.parse<br/>(Pure ADT Parser)"]
  Sdk["Cdd_ocaml<br/>(Pure SDK Facade)"]
  Exit(["Deterministic Exit Code<br/>0: Ok | 1: Domain/Drift | 2: CLI/IO"])

  OsEnv -->|"Cli_runner.default_io"| IoCap
  TestEnv -->|"mocked read/write/stdio"| IoCap
  IoCap --> Runner
  Runner --> Parser
  Runner --> Sdk
  Runner --> Exit

  classDef env fill:#f1f5f9,stroke:#475569,stroke-width:1.5px,color:#0f172a
  classDef cli fill:#ffedd5,stroke:#c2410c,stroke-width:1.5px,color:#0f172a
  classDef pure fill:#dbeafe,stroke:#1d4ed8,stroke-width:1.5px,color:#0f172a
  classDef out fill:#dcfce7,stroke:#15803d,stroke-width:1.5px,color:#0f172a

  class OsEnv,TestEnv env
  class IoCap,Runner cli
  class Parser,Sdk pure
  class Exit out
```

1. **`Cli_args` (`bin/cli_args.ml/.mli`):** Pure parser `parse : string list -> (command, Error.t) result` converting raw `argv` strings into a closed ADT (`Help | Version | From_json _ | To_json _ | Gen_codecs _ | Sync _`). Validates flag arity and mutual exclusions (`--output` vs `--in-place` vs `--check`) without touching the OS.
2. **`Cli_runner` (`bin/cli_runner.ml/.mli`):** Parameterized over an explicit capability record:
   ```ocaml
   type io = {
     read_file : string -> (string, string) result;
     write_file : string -> string -> (unit, string) result;
     read_stdin : unit -> (string, string) result;
     write_stdout : string -> unit;
     write_stderr : string -> unit;
   }
   ```
   `Cli_runner.run ~io argv` executes any command and maps outcomes to exit codes `0` (success), `1` (domain error or `Drift_detected`), or `2` (`Cli_usage_error` or `File_io_error`). Unit tests inject an in-memory `Hashtbl`-backed `io` table to test every error branch (including simulated disk read/write failures!), while `Cli_runner.default_io` binds real binary `In_channel` / `Out_channel` streams.
3. **`Main` (`bin/main.ml/.mli`):** Single entrypoint `Stdlib.exit (Cdd_ocaml_cli.Cli_runner.run_sys_argv ())`, tested end-to-end as a real OS child process in `test/test_cli.ml`.

---

## 10. Quality Engineering & Custom Verification Tooling (`tools/` & `test/`)

### `tools/check_doc_coverage.exe`
A standalone static analyzer written in OCaml 5.5 that scans every `.ml` and `.mli` file in `lib/`, `bin/`, and `tools/` to enforce:
1. **Top-of-file module header docstring** (`(** ... *)` as the very first item in every `.ml` and `.mli`).
2. **100% item docstring attachment** on every `module`, `module type`, `type` / `and`, record field (`x : t;`), variant constructor (`| Ctor`), `class` / `and`, `val`, `method`, `external`, `exception`, and top-level/nested-module `let` / `and` binding.
3. **Parameter & Return Tag Completeness:** Multi-parameter functions and `.mli` arrow signatures are audited for `@param` and `@return` tags inside their docstrings.
4. **Safety Ban Enforcement:** Flags any occurrence of `Obj.magic`, `failwith`, `invalid_arg`, `Option.get`, `List.hd`, `List.tl`, `[@warning ...]`, `[@@warning ...]`, `[@@@warning ...]`, or `[@coverage off]` as a hard build failure.

### `tools/check_coverage.exe`
Audits dynamic test coverage generated by `bisect_ppx_ng`:
1. Parses `coverage.xml` (Cobertura format) to verify `line-rate="1.0"` and zero uncovered `<line hits="0">` entries across all `lib/` and `bin/` modules.
2. Parses `coverage.summary` (`bisect-ppx-report summary --per-file`) to verify **100.00%** expression/branch visitation points (`N/N` points visited in every single instrumented module).
3. Cross-checks the filesystem directory listing of `lib/` and `bin/` against the XML `<class filename="...">` manifest so an unreferenced `.ml` file can never silently evade coverage measurement.

### Test Suite Architecture (`test/`)
11 self-contained executables built atop `Test_runner` (`test/test_runner.ml`):
- `test_quality_tools`: Verifies both positive and negative detection paths of `check_doc_coverage` and `check_coverage`.
- `test_span_error`, `test_naming`, `test_json`, `test_schema_infer`: Exhaustive unit and edge-case tests for Layers 1–2.
- `test_lexer_cst`: Verifies byte-for-byte `reconstruct` and `Cst_printer.print` identity across complex OCaml 5.5 constructs, nested comments, quoted strings, CRLF files, `.mli` signatures, and lexical/parse error paths.
- `test_json_to_udt`, `test_udt_to_json`: Verifies bidirectional Record & Class translation, `.ml`/`.mli` emission, recursion, keywords, empty objects, and unsupported-construct diagnostics.
- `test_codec_gen`: Invokes **`ocamlc`** in a temporary sandbox directory to compile generated standalone Record and Class `.mli` + `.ml` files under strict `-w +A-4-40-42-44 -warn-error +A-4-40-42-44`, executes the compiled bytecode binary to verify runtime JSON round-tripping and `decode_error` breadcrumbs, and runs `check_doc_coverage.exe` on the generated code!
- `test_patcher`: Verifies surgical preservation of headers, inline comments, nested comments, docstrings, custom functions, custom class methods, 4-space/CRLF formatting, `.mli` syncing, and multi-pass idempotence.
- `test_cli`: Combines in-memory `Cli_runner.io` tests with real `Unix.create_process` OS subprocess execution of `bin/main.exe`.

---

## 11. Complexity, Performance & Determinism

| Pipeline Stage | Time Complexity | Space Complexity | Notes |
| :--- | :--- | :--- | :--- |
| `Json.parse` | $O(N)$ | $O(N)$ | Single-pass cursor over $N$ input bytes. |
| `Schema_ir.sort_definitions` | $O(V + E)$ | $O(V)$ | Post-order DFS over $V$ UDTs and $E$ `T_ref` edges. |
| `Lexer.tokenize` | $O(M)$ | $O(M)$ | Single linear pass over $M$ OCaml source bytes. |
| `Cst_parser.parse_tokens` | $O(T)$ | $O(T)$ | Single pass over $T$ lexical tokens with bounded lookahead. |
| `Cst_printer.print` | $O(M)$ | $O(M)$ | Direct `Buffer` accumulation of token slices. |
| `Patcher.sync_cst` | $O(T + F^2)$ | $O(T + U)$ | $F$ = fields per UDT (typically $< 100$); $U$ = generated tokens. |

**Determinism:** Neither hash-table iteration order, random state, timestamps, nor environment variables ever influence output ordering. Given identical byte inputs, `cdd-ocaml` produces identical byte outputs on every OS and architecture.

---

## 12. Extensibility Guide

### Adding a New Primitive or Format Type (e.g., `int64` or `uri`)
1. **`Schema_ir`:** Add the constructor (e.g., `T_int64`) to `Schema_ir.typ` in `lib/schema_ir.mli` & `lib/schema_ir.ml`, updating `equal_typ` and `typ_to_ocaml_string`.
2. **`Json_schema` & `Json_infer`:** Map the JSON Schema `"format"` (e.g., `"int64"`) to/from the new `Schema_ir.typ` variant in `lib/json_schema.ml` and `lib/json_infer.ml`.
3. **`Cst` & `Udt_to_json`:** Recognize the OCaml type token (`int64` / `Int64.t`) in `Cst_parser` and map it in `Udt_to_json.cst_type_to_ir`.
4. **`Codec_runtime` & `Codec_gen`:** Add the runtime helper in `lib/codec_runtime.ml` and wire `encode_expr` / `decoder_fn_expr` in `lib/codec_gen.ml`.
5. **Quality Gates:** Document all new variants/functions (`make doc-check`) and add full positive + error branch tests (`make coverage`).

### Adding a New Managed Field Attribute (e.g., `[@json.default ...]`)
1. **`Schema_ir.field`:** Add `default_value : Json.t option` to `Schema_ir.field`.
2. **`Cst`:** Add an attribute extractor helper alongside `Cst.extract_json_key_attr`.
3. **`Json_to_udt` & `Udt_to_json`:** Emit and extract the attribute during Record/Class translation.
4. **`Codec_gen` & `Patcher`:** Use `default_value` when decoding missing keys in `Codec_gen` and include the attribute name in `Patcher`'s managed-attribute filter so user attributes remain untouched while `[@json.default]` stays synchronized.
