@echo off
setlocal EnableExtensions DisableDelayedExpansion

REM ============================================================================
REM cdd-ocaml -- Windows Batch Build & Verification Orchestrator
REM Equivalent to the root POSIX Makefile for native Windows cmd.exe workflows.
REM ============================================================================

pushd "%~dp0" >nul 2>nul
if errorlevel 1 (
  echo make.bat: *** Failed to enter repository root directory "%~dp0".>&2
  exit /b 2
)

set "TOOLS_RESOLVED=0"
set "RAN_TARGET=0"

:parse_args
if "%~1"=="" goto :after_args
set "CURRENT_ARG=%~1"
if /i "%CURRENT_ARG:~0,5%"=="DUNE=" (
  set "DUNE=%CURRENT_ARG:~5%"
  shift
  goto :parse_args
)
if /i "%CURRENT_ARG:~0,14%"=="BISECT_REPORT=" (
  set "BISECT_REPORT=%CURRENT_ARG:~14%"
  shift
  goto :parse_args
)
set "RAN_TARGET=1"
call :run_target "%~1"
if errorlevel 1 goto :fail_exit
shift
goto :parse_args

:after_args
if "%RAN_TARGET%"=="0" (
  call :run_target "all"
  if errorlevel 1 goto :fail_exit
)
goto :ok_exit

:ok_exit
popd >nul 2>nul
endlocal & exit /b 0

:fail_exit
set "EXIT_CODE=%ERRORLEVEL%"
popd >nul 2>nul
endlocal & exit /b %EXIT_CODE%

REM ----------------------------------------------------------------------------
REM Target Dispatcher
REM ----------------------------------------------------------------------------
:run_target
if /i "%~1"=="all" goto :target_all
if /i "%~1"=="build" goto :target_build
if /i "%~1"=="test" goto :target_test
if /i "%~1"=="doc" goto :target_doc
if /i "%~1"=="doc-check" goto :target_doc_check
if /i "%~1"=="coverage" goto :target_coverage
if /i "%~1"=="doc-shield" goto :target_doc_shield
if /i "%~1"=="test-shield" goto :target_test_shield
if /i "%~1"=="shields" goto :target_shields
if /i "%~1"=="lint" goto :target_lint
if /i "%~1"=="fmt" goto :target_fmt
if /i "%~1"=="fmt-check" goto :target_fmt_check
if /i "%~1"=="clean" goto :target_clean
if /i "%~1"=="help" goto :target_help
if /i "%~1"=="--help" goto :target_help
if /i "%~1"=="-h" goto :target_help
if /i "%~1"=="/?" goto :target_help
if /i "%~1"=="/h" goto :target_help
echo make.bat: *** No rule to make target '%~1'. Stop.>&2
exit /b 2

REM ----------------------------------------------------------------------------
REM Tool Discovery (Equivalent to DUNE ?= ... and BISECT_REPORT ?= ...)
REM ----------------------------------------------------------------------------
:ensure_tools
if "%TOOLS_RESOLVED%"=="1" exit /b 0
call :resolve_dune
call :resolve_bisect_report
set "TOOLS_RESOLVED=1"
exit /b 0

:resolve_dune
if defined DUNE exit /b 0
if defined OPAM_SWITCH_PREFIX (
  where dune >nul 2>nul
  if not errorlevel 1 (
    set "DUNE=dune"
    exit /b 0
  )
)
if exist "_opam\.opam-switch" (
  if exist "_opam\bin\dune.exe" (
    where opam >nul 2>nul
    if not errorlevel 1 (
      set "DUNE=opam exec --switch=. -- dune"
      exit /b 0
    )
    set "DUNE=_opam\bin\dune.exe"
    exit /b 0
  )
  if exist "_opam\bin\dune" (
    where opam >nul 2>nul
    if not errorlevel 1 (
      set "DUNE=opam exec --switch=. -- dune"
      exit /b 0
    )
    set "DUNE=_opam\bin\dune"
    exit /b 0
  )
)
if exist "_opam\opam-root\default\bin\dune.exe" (
  where opam >nul 2>nul
  if not errorlevel 1 (
    set "DUNE=opam exec --root=_opam/opam-root --switch=default -- dune"
    exit /b 0
  )
)
if exist "_opam\opam-root\default\bin\dune" (
  where opam >nul 2>nul
  if not errorlevel 1 (
    set "DUNE=opam exec --root=_opam/opam-root --switch=default -- dune"
    exit /b 0
  )
)
where opam >nul 2>nul
if not errorlevel 1 (
  call opam var bin >nul 2>nul
  if not errorlevel 1 (
    set "DUNE=opam exec -- dune"
    exit /b 0
  )
)
where dune >nul 2>nul
if not errorlevel 1 (
  set "DUNE=dune"
  exit /b 0
)
where opam >nul 2>nul
if errorlevel 1 goto :resolve_dune_fallback
echo [SETUP] Bootstrapping repo-local OPAM toolchain in _opam/opam-root...>&2
if not exist "_opam" mkdir "_opam"
if not exist "_opam\opam-root\config" (
  call opam init --root=_opam/opam-root --bare --no-setup --disable-sandboxing -y
  if errorlevel 1 goto :resolve_dune_fallback
)
call opam switch create default ocaml-base-compiler.5.5.0 --root=_opam/opam-root --no-install -y >nul 2>nul
call opam install --root=_opam/opam-root --switch=default . --deps-only --with-test --with-doc -y
if errorlevel 1 goto :resolve_dune_fallback
set "DUNE=opam exec --root=_opam/opam-root --switch=default -- dune"
exit /b 0

:resolve_dune_fallback
set "DUNE=dune"
exit /b 0

:resolve_bisect_report
if defined BISECT_REPORT exit /b 0
if defined OPAM_SWITCH_PREFIX (
  where bisect-ppx-report >nul 2>nul
  if not errorlevel 1 (
    set "BISECT_REPORT=bisect-ppx-report"
    exit /b 0
  )
)
if exist "_opam\.opam-switch" (
  if exist "_opam\bin\bisect-ppx-report.exe" (
    where opam >nul 2>nul
    if not errorlevel 1 (
      set "BISECT_REPORT=opam exec --switch=. -- bisect-ppx-report"
      exit /b 0
    )
    set "BISECT_REPORT=_opam\bin\bisect-ppx-report.exe"
    exit /b 0
  )
  if exist "_opam\bin\bisect-ppx-report" (
    where opam >nul 2>nul
    if not errorlevel 1 (
      set "BISECT_REPORT=opam exec --switch=. -- bisect-ppx-report"
      exit /b 0
    )
    set "BISECT_REPORT=_opam\bin\bisect-ppx-report"
    exit /b 0
  )
)
if exist "_opam\opam-root\default\bin\bisect-ppx-report.exe" (
  where opam >nul 2>nul
  if not errorlevel 1 (
    set "BISECT_REPORT=opam exec --root=_opam/opam-root --switch=default -- bisect-ppx-report"
    exit /b 0
  )
)
if exist "_opam\opam-root\default\bin\bisect-ppx-report" (
  where opam >nul 2>nul
  if not errorlevel 1 (
    set "BISECT_REPORT=opam exec --root=_opam/opam-root --switch=default -- bisect-ppx-report"
    exit /b 0
  )
)
where opam >nul 2>nul
if not errorlevel 1 (
  call opam var bin >nul 2>nul
  if not errorlevel 1 (
    set "BISECT_REPORT=opam exec -- bisect-ppx-report"
    exit /b 0
  )
)
where bisect-ppx-report >nul 2>nul
if not errorlevel 1 (
  set "BISECT_REPORT=bisect-ppx-report"
  exit /b 0
)
if exist "_opam\opam-root\config" (
  set "BISECT_REPORT=opam exec --root=_opam/opam-root --switch=default -- bisect-ppx-report"
  exit /b 0
)
set "BISECT_REPORT=bisect-ppx-report"
exit /b 0

REM ----------------------------------------------------------------------------
REM Internal Helpers
REM ----------------------------------------------------------------------------
:clean_coverage_artifacts
if exist "_build" (
  for /r "_build" %%F in (*.coverage) do (
    if exist "%%~fF" del /f /q "%%~fF" >nul 2>nul
  )
)
for %%F in (*.coverage) do (
  if exist "%%~fF" del /f /q "%%~fF" >nul 2>nul
)
if exist "coverage.xml" del /f /q "coverage.xml" >nul 2>nul
if exist "coverage.summary" del /f /q "coverage.summary" >nul 2>nul
exit /b 0

:ocamlformat_inplace
if not exist ".ocamlformat" exit /b 0
where ocamlformat >nul 2>nul
if errorlevel 1 exit /b 0
for %%D in (lib bin tools test) do (
  if exist "%%D" (
    for /r "%%D" %%F in (*.ml) do (
      call ocamlformat --inplace "%%~fF"
      if errorlevel 1 exit /b 1
    )
  )
)
for %%D in (lib bin tools test) do (
  if exist "%%D" (
    for /r "%%D" %%F in (*.mli) do (
      call ocamlformat --inplace "%%~fF"
      if errorlevel 1 exit /b 1
    )
  )
)
exit /b 0

:ocamlformat_check
if not exist ".ocamlformat" exit /b 0
where ocamlformat >nul 2>nul
if errorlevel 1 exit /b 0
for %%D in (lib bin tools test) do (
  if exist "%%D" (
    for /r "%%D" %%F in (*.ml) do (
      call ocamlformat --check "%%~fF"
      if errorlevel 1 exit /b 1
    )
  )
)
for %%D in (lib bin tools test) do (
  if exist "%%D" (
    for /r "%%D" %%F in (*.mli) do (
      call ocamlformat --check "%%~fF"
      if errorlevel 1 exit /b 1
    )
  )
)
exit /b 0

REM ----------------------------------------------------------------------------
REM Targets
REM ----------------------------------------------------------------------------
:target_all
call :ensure_tools
call :target_build
if errorlevel 1 exit /b %ERRORLEVEL%
call :target_doc
if errorlevel 1 exit /b %ERRORLEVEL%
call :target_doc_check
if errorlevel 1 exit /b %ERRORLEVEL%
call :target_fmt_check
if errorlevel 1 exit /b %ERRORLEVEL%
call :target_coverage
if errorlevel 1 exit /b %ERRORLEVEL%
exit /b 0

:target_build
call :ensure_tools
call %DUNE% build @all
if errorlevel 1 exit /b %ERRORLEVEL%
exit /b 0

:target_test
call :ensure_tools
call %DUNE% runtest
if errorlevel 1 exit /b %ERRORLEVEL%
exit /b 0

:target_doc
call :ensure_tools
call %DUNE% build @doc
if errorlevel 1 exit /b %ERRORLEVEL%
exit /b 0

:target_doc_check
call :ensure_tools
call %DUNE% exec tools/check_doc_coverage.exe -- lib bin tools test
if errorlevel 1 exit /b %ERRORLEVEL%
exit /b 0

:target_coverage
call :ensure_tools
call :clean_coverage_artifacts
call %DUNE% runtest --instrument-with bisect_ppx_ng --force
if errorlevel 1 exit /b %ERRORLEVEL%
call %BISECT_REPORT% summary --per-file --coverage-path _build/default > coverage.summary
if errorlevel 1 exit /b %ERRORLEVEL%
type coverage.summary
if errorlevel 1 exit /b %ERRORLEVEL%
call %BISECT_REPORT% cobertura coverage.xml --coverage-path _build/default
if errorlevel 1 exit /b %ERRORLEVEL%
call %DUNE% exec tools/check_coverage.exe -- coverage.xml --summary coverage.summary
if errorlevel 1 exit /b %ERRORLEVEL%
exit /b 0

:target_doc_shield
call :ensure_tools
call %DUNE% exec tools/update_shields.exe -- --readme README.md --doc-dirs lib,bin,tools
if errorlevel 1 exit /b %ERRORLEVEL%
exit /b 0

:target_test_shield
call :ensure_tools
call :clean_coverage_artifacts
call %DUNE% runtest --instrument-with bisect_ppx_ng --force
if errorlevel 1 goto :test_shield_fail
call %BISECT_REPORT% summary --per-file --coverage-path _build/default > coverage.summary
if errorlevel 1 goto :test_shield_fail
call %BISECT_REPORT% cobertura coverage.xml --coverage-path _build/default
if errorlevel 1 goto :test_shield_fail
call %DUNE% exec tools/update_shields.exe -- --readme README.md --coverage-summary coverage.summary --coverage-xml coverage.xml
if errorlevel 1 goto :test_shield_fail
call %DUNE% exec tools/check_coverage.exe -- coverage.xml --summary coverage.summary
if errorlevel 1 goto :test_shield_fail
call :clean_coverage_artifacts
exit /b 0

:test_shield_fail
set "TEST_SHIELD_RC=%ERRORLEVEL%"
call :clean_coverage_artifacts
exit /b %TEST_SHIELD_RC%

:target_shields
call :ensure_tools
call :target_doc_shield
if errorlevel 1 exit /b %ERRORLEVEL%
call :target_test_shield
if errorlevel 1 exit /b %ERRORLEVEL%
exit /b 0

:target_lint
call :ensure_tools
call :target_build
if errorlevel 1 exit /b %ERRORLEVEL%
call :target_doc
if errorlevel 1 exit /b %ERRORLEVEL%
call :target_doc_check
if errorlevel 1 exit /b %ERRORLEVEL%
call :target_fmt_check
if errorlevel 1 exit /b %ERRORLEVEL%
where opam >nul 2>nul
if errorlevel 1 exit /b 0
call opam lint cdd-ocaml.opam
if errorlevel 1 exit /b %ERRORLEVEL%
exit /b 0

:target_fmt
call :ensure_tools
call %DUNE% build @fmt --auto-promote
if errorlevel 1 exit /b %ERRORLEVEL%
call %DUNE% build cdd-ocaml.opam
if errorlevel 1 exit /b %ERRORLEVEL%
call :ocamlformat_inplace
if errorlevel 1 exit /b %ERRORLEVEL%
call %DUNE% exec tools/format_code.exe -- --write .
if errorlevel 1 exit /b %ERRORLEVEL%
exit /b 0

:target_fmt_check
call :ensure_tools
call %DUNE% build @fmt
if errorlevel 1 exit /b %ERRORLEVEL%
call %DUNE% build cdd-ocaml.opam
if errorlevel 1 exit /b %ERRORLEVEL%
call :ocamlformat_check
if errorlevel 1 exit /b %ERRORLEVEL%
call %DUNE% exec tools/format_code.exe -- --check .
if errorlevel 1 exit /b %ERRORLEVEL%
exit /b 0

:target_clean
call :ensure_tools
call %DUNE% clean
if errorlevel 1 exit /b %ERRORLEVEL%
call :clean_coverage_artifacts
exit /b 0

:target_help
echo Usage: make.bat [target ...]
echo(
echo Targets:
echo   all          Build, generate docs, check docs/formatting, and verify 100%% coverage (default)
echo   build        Build library, CLI executable, quality tools, and test suite
echo   test         Run unit and CLI integration test suites
echo   doc          Generate odoc HTML API documentation
echo   doc-check    Enforce 100%% documentation coverage across lib, bin, and tools
echo   coverage     Run instrumented tests and enforce 100%% test coverage
echo   doc-shield   Update the Doc Coverage shield in README.md
echo   test-shield  Update the Test Coverage shield in README.md and clean coverage files
echo   shields      Update both Doc Coverage and Test Coverage shields in README.md
echo   lint         Run build, doc, doc-check, fmt-check, and opam lint
echo   fmt          Auto-format Dune, OPAM, OCaml, Makefile, Batch, and Markdown files
echo   fmt-check    Verify canonical formatting across workspace files
echo   clean        Remove _build and coverage artifacts
echo   help         Show this help message
exit /b 0
