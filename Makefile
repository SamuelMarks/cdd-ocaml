.PHONY: all build test doc doc-check coverage lint fmt fmt-check doc-shield test-shield shields clean help

export PATH := $(PATH):/opt/homebrew/bin:/usr/local/bin:$(HOME)/.local/bin

ifndef DUNE
  TOOLCHAIN_MODE := $(shell if [ -n "$$OPAM_SWITCH_PREFIX" ] && command -v dune >/dev/null 2>&1; then echo direct; elif [ -d _opam/.opam-switch ] && [ -x _opam/bin/dune ] && command -v opam >/dev/null 2>&1; then echo local_switch; elif [ -x _opam/opam-root/default/bin/dune ] && command -v opam >/dev/null 2>&1; then echo local_root; elif command -v opam >/dev/null 2>&1 && BIN="$$(opam var bin 2>/dev/null)" && [ -n "$$BIN" ] && [ -x "$$BIN/dune" ]; then echo global_opam; elif command -v dune >/dev/null 2>&1; then echo direct; elif command -v opam >/dev/null 2>&1; then echo bootstrap_local_root; else echo direct; fi)
  DUNE := dune
  ifeq ($(TOOLCHAIN_MODE),local_switch)
    DUNE := opam exec --switch=. -- dune
    BISECT_REPORT ?= opam exec --switch=. -- bisect-ppx-report
  endif
  ifeq ($(TOOLCHAIN_MODE),local_root)
    DUNE := opam exec --root=_opam/opam-root --switch=default -- dune
    BISECT_REPORT ?= opam exec --root=_opam/opam-root --switch=default -- bisect-ppx-report
  endif
  ifeq ($(TOOLCHAIN_MODE),bootstrap_local_root)
    DUNE := opam exec --root=_opam/opam-root --switch=default -- dune
    BISECT_REPORT ?= opam exec --root=_opam/opam-root --switch=default -- bisect-ppx-report
    AUTO_BOOTSTRAP_OPAM := 1
  endif
  ifeq ($(TOOLCHAIN_MODE),global_opam)
    DUNE := opam exec -- dune
    BISECT_REPORT ?= opam exec -- bisect-ppx-report
  endif
  BISECT_REPORT ?= bisect-ppx-report
else
  BISECT_REPORT ?= $(shell if [ -n "$$OPAM_SWITCH_PREFIX" ] && command -v bisect-ppx-report >/dev/null 2>&1; then echo bisect-ppx-report; elif [ -d _opam/.opam-switch ] && [ -x _opam/bin/bisect-ppx-report ] && command -v opam >/dev/null 2>&1; then echo "opam exec --switch=. -- bisect-ppx-report"; elif [ -x _opam/opam-root/default/bin/bisect-ppx-report ] && command -v opam >/dev/null 2>&1; then echo "opam exec --root=_opam/opam-root --switch=default -- bisect-ppx-report"; elif command -v opam >/dev/null 2>&1 && BIN="$$(opam var bin 2>/dev/null)" && [ -n "$$BIN" ] && [ -x "$$BIN/bisect-ppx-report" ]; then echo "opam exec -- bisect-ppx-report"; else echo bisect-ppx-report; fi)
endif

ifeq ($(AUTO_BOOTSTRAP_OPAM),1)
  ENSURE_TOOLCHAIN = @sh -c 'set -e; if [ ! -x _opam/opam-root/default/bin/dune ]; then echo "[SETUP] Bootstrapping repo-local OPAM toolchain in _opam/opam-root..." >&2; mkdir -p _opam; if [ ! -f _opam/opam-root/config ]; then opam init --root=_opam/opam-root --bare --no-setup --disable-sandboxing -y; fi; if ! opam switch list --root=_opam/opam-root --short 2>/dev/null | grep -qx default; then COMPILER="ocaml-base-compiler.5.5.0"; if command -v ocamlc >/dev/null 2>&1; then V="$$(ocamlc -vnum 2>/dev/null || true)"; case "$$V" in 5.[5-9]*|[6-9].*) COMPILER="ocaml-system" ;; esac; fi; opam switch create default "$$COMPILER" --root=_opam/opam-root --no-install -y; fi; opam install --root=_opam/opam-root --switch=default . --deps-only --with-test --with-doc -y; fi'
else
  ENSURE_TOOLCHAIN = @:
endif

CLEAN_COVERAGE_CMD = find . \( -path ./_opam -o -path ./.git \) -prune -o -type f -name '*.coverage' -exec rm -f {} + && rm -f coverage.xml coverage.summary

all: build doc doc-check fmt-check coverage

build:
	$(ENSURE_TOOLCHAIN)
	$(DUNE) build @all

test:
	$(ENSURE_TOOLCHAIN)
	$(DUNE) runtest

doc:
	$(ENSURE_TOOLCHAIN)
	$(DUNE) build @doc

doc-check:
	$(ENSURE_TOOLCHAIN)
	$(DUNE) exec tools/check_doc_coverage.exe -- lib bin tools test

coverage:
	$(ENSURE_TOOLCHAIN)
	$(CLEAN_COVERAGE_CMD)
	$(DUNE) runtest --instrument-with bisect_ppx_ng --force
	$(BISECT_REPORT) summary --per-file --coverage-path _build/default | tee coverage.summary
	$(BISECT_REPORT) cobertura coverage.xml --coverage-path _build/default
	$(DUNE) exec tools/check_coverage.exe -- coverage.xml --summary coverage.summary

doc-shield:
	$(ENSURE_TOOLCHAIN)
	$(DUNE) exec tools/update_shields.exe -- --readme README.md --doc-dirs lib,bin,tools

test-shield:
	$(ENSURE_TOOLCHAIN)
	@sh -c 'set -e; cleanup() { find . \( -path ./_opam -o -path ./.git \) -prune -o -type f -name "*.coverage" -exec rm -f {} +; rm -f coverage.xml coverage.summary; }; trap cleanup EXIT; cleanup; $(DUNE) runtest --instrument-with bisect_ppx_ng --force; $(BISECT_REPORT) summary --per-file --coverage-path _build/default > coverage.summary; $(BISECT_REPORT) cobertura coverage.xml --coverage-path _build/default; $(DUNE) exec tools/update_shields.exe -- --readme README.md --coverage-summary coverage.summary --coverage-xml coverage.xml; $(DUNE) exec tools/check_coverage.exe -- coverage.xml --summary coverage.summary'

shields: doc-shield test-shield

lint: build doc doc-check fmt-check
	@sh -c 'if command -v opam >/dev/null 2>&1; then opam lint cdd-ocaml.opam; fi'

fmt:
	$(ENSURE_TOOLCHAIN)
	$(DUNE) build @fmt --auto-promote
	$(DUNE) build cdd-ocaml.opam
	@sh -c 'if [ -f .ocamlformat ] && command -v ocamlformat >/dev/null 2>&1; then find lib bin tools test -name "*.ml" -exec ocamlformat --inplace {} + && find lib bin tools test -name "*.mli" -exec ocamlformat --inplace {} +; fi'
	$(DUNE) exec tools/format_code.exe -- --write .

fmt-check:
	$(ENSURE_TOOLCHAIN)
	$(DUNE) build @fmt
	$(DUNE) build cdd-ocaml.opam
	@sh -c 'if [ -f .ocamlformat ] && command -v ocamlformat >/dev/null 2>&1; then find lib bin tools test -name "*.ml" -exec ocamlformat --check {} + && find lib bin tools test -name "*.mli" -exec ocamlformat --check {} +; fi'
	$(DUNE) exec tools/format_code.exe -- --check .

clean:
	@sh -c 'if [ "$(AUTO_BOOTSTRAP_OPAM)" = "1" ] && [ ! -x _opam/opam-root/default/bin/dune ]; then rm -rf _build; else $(DUNE) clean; fi'
	$(CLEAN_COVERAGE_CMD)

help:
	@echo "Usage: make [target ...]"
	@echo ""
	@echo "Targets:"
	@echo "  all          Build, generate docs, check docs/formatting, and verify 100% coverage (default)"
	@echo "  build        Build library, CLI executable, quality tools, and test suite"
	@echo "  test         Run unit and CLI integration test suites"
	@echo "  doc          Generate odoc HTML API documentation"
	@echo "  doc-check    Enforce 100% documentation coverage across lib, bin, and tools"
	@echo "  coverage     Run instrumented tests and enforce 100% test coverage"
	@echo "  doc-shield   Update the Doc Coverage shield in README.md"
	@echo "  test-shield  Update the Test Coverage shield in README.md and clean coverage files"
	@echo "  shields      Update both Doc Coverage and Test Coverage shields in README.md"
	@echo "  lint         Run build, doc, doc-check, fmt-check, and opam lint"
	@echo "  fmt          Auto-format Dune, OPAM, OCaml, Makefile, Batch, and Markdown files"
	@echo "  fmt-check    Verify canonical formatting across workspace files"
	@echo "  clean        Remove _build and coverage artifacts"
	@echo "  help         Show this help message"
