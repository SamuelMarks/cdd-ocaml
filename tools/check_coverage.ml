(** Automated test coverage gate verifying 100% function, line, and branch coverage. *)

(** Summary of a coverage failure discovered in Cobertura XML, Bisect summary, or source audit. *)
type gap = {
  source : string;  (** File path or report section where coverage fell below 100%. *)
  detail : string;  (** Specific uncovered line, branch/expression ratio, or missing module detail. *)
}

(** Extracts an XML attribute value [attr="..."] from a single XML tag line.
    @param attr Attribute name to extract (e.g., ["filename"] or ["hits"]).
    @param line XML tag string.
    @return [Some value] when found, otherwise [None]. *)
let extract_xml_attr attr line =
  let pat = attr ^ "=\x22" in
  let plen = String.length pat in
  let llen = String.length line in
  let rec find i =
    if i + plen > llen then None
    else if String.equal (String.sub line i plen) pat then
      let vstart = i + plen in
      let rec find_end j =
        if j >= llen then None
        else if line.[j] = '\x22' then
          Some (String.sub line vstart (j - vstart))
        else find_end (j + 1)
      in
      find_end vstart
    else find (i + 1)
  in
  find 0

(** Checks whether [path] starts with any prefix in [prefixes].
    @param prefixes Allowed directory prefixes (e.g., [["lib/"; "bin/"]]).
    @param path Normalized relative file path.
    @return [true] if [path] matches at least one prefix. *)
let matches_any_prefix prefixes path =
  List.exists (fun p -> String.starts_with ~prefix:p path) prefixes

(** Splits XML text into individual [`<...>`] tag strings regardless of line breaks.
    @param xml_content Raw XML document string.
    @return Ordered list of trimmed XML tag strings. *)
let split_xml_tags xml_content =
  let len = String.length xml_content in
  let rec loop i acc =
    if i >= len then List.rev acc
    else if xml_content.[i] = '<' then
      let rec find_gt j =
        if j >= len then len
        else if xml_content.[j] = '>' then j + 1
        else find_gt (j + 1)
      in
      let next_i = find_gt (i + 1) in
      let tag = String.sub xml_content i (next_i - i) in
      loop next_i (tag :: acc)
    else loop (i + 1) acc
  in
  loop 0 []

(** Verifies Cobertura XML content for 100% line and condition coverage across target prefixes.
    @param target_prefixes Directory prefixes (e.g. [["lib/"; "bin/"]]) that must achieve 100% coverage.
    @param xml_content Raw Cobertura XML report content.
    @return Ordered list of coverage [gap] records (empty when 100% covered). *)
let check_cobertura_xml ~target_prefixes xml_content =
  let tags = split_xml_tags xml_content in
  let current_file = ref None in
  let seen_target_class = ref false in
  let gaps = ref [] in
  List.iter
    (fun raw_line ->
      let line = String.trim raw_line in
      if String.starts_with ~prefix:"<class " line then (
        match extract_xml_attr "filename" line with
        | Some fname when matches_any_prefix target_prefixes fname ->
            seen_target_class := true;
            current_file := Some fname;
            (match extract_xml_attr "line-rate" line with
            | Some rate -> (
                match float_of_string_opt rate with
                | Some r when r < 1.0 ->
                    gaps :=
                      {
                        source = fname;
                        detail =
                          Printf.sprintf "Cobertura class line-rate is %s (< 1.0)"
                            rate;
                      }
                      :: !gaps
                | _ -> ())
            | None -> ())
        | _ -> current_file := None)
      else if String.starts_with ~prefix:"</class>" line then
        current_file := None
      else if String.starts_with ~prefix:"<line " line then
        match !current_file with
        | None -> ()
        | Some fname -> (
            let lnum =
              Option.value ~default:"?" (extract_xml_attr "number" line)
            in
            (match extract_xml_attr "hits" line with
            | Some "0" ->
                gaps :=
                  {
                    source = fname;
                    detail = Printf.sprintf "Uncovered executable line %s (0 hits)" lnum;
                  }
                  :: !gaps
            | _ -> ());
            match
              ( extract_xml_attr "branch" line,
                extract_xml_attr "condition-coverage" line )
            with
            | Some "true", Some cond
              when not (String.starts_with ~prefix:"100%" cond) ->
                gaps :=
                  {
                    source = fname;
                    detail =
                      Printf.sprintf
                        "Incomplete branch coverage on line %s (%s)" lnum cond;
                  }
                  :: !gaps
            | _ -> ()))
    tags;
  if not !seen_target_class then
    gaps :=
      {
        source = "<cobertura>";
        detail = "No instrumented target modules found in Cobertura XML report";
      }
      :: !gaps;
  List.rev !gaps

(** Verifies [bisect-ppx-report summary --per-file] output for 100% expression/branch point coverage.
    @param target_prefixes Directory prefixes (e.g. [["lib/"; "bin/"]]) that must achieve 100% point coverage.
    @param summary_content Raw text output of [bisect-ppx-report summary --per-file].
    @return Ordered list of coverage [gap] records (empty when every point in every target file is visited). *)
let check_bisect_summary ~target_prefixes summary_content =
  let lines = String.split_on_char '\x0a' summary_content in
  let gaps = ref [] in
  List.iter
    (fun raw_line ->
      let norm =
        String.map
          (fun c -> match c with '\x09' | '\x0d' -> ' ' | _ -> c)
          raw_line
      in
      let tokens =
        String.split_on_char ' ' norm
        |> List.filter (fun s -> not (String.is_empty s))
      in
      (* Typical summary row: `100.00%   42/42   lib/span.ml` or `lib/span.ml ...` *)
      let file_tok_opt =
        List.find_opt
          (fun tok ->
            Filename.check_suffix tok ".ml"
            && matches_any_prefix target_prefixes tok)
          tokens
      in
      match file_tok_opt with
      | None -> ()
      | Some fname ->
          let rec check_toks ts =
            match ts with
            | [] -> false
            | ("100.00%" | "100%" | "none") :: _ -> true
            | ("100.00" | "100") :: "%" :: _ -> true
            | _ :: rest -> check_toks rest
          in
          let has_100 = check_toks tokens in
          if not has_100 then
            gaps :=
              {
                source = fname;
                detail =
                  Printf.sprintf
                    "Expression/branch point coverage below 100%%: %s"
                    (String.trim raw_line);
              }
              :: !gaps)
    lines;
  List.rev !gaps

(** Checks whether an [.ml] source file contains executable `let` value/function definitions.
    @param content Full OCaml source text.
    @return [true] when the file contains at least one executable `let` definition. *)
let has_executable_let content =
  let norm =
    String.map
      (fun c ->
        match c with '\x09' | '\x0a' | '\x0d' | '(' | ')' -> ' ' | _ -> c)
      content
  in
  let words = String.split_on_char ' ' norm in
  List.exists (fun w -> String.equal w "let") words

(** Recursively lists [.ml] implementation files inside [dir].
    @param dir Directory root to scan.
    @return Sorted list of relative [.ml] paths. *)
let rec list_ml_files dir =
  if not (Sys.file_exists dir) then []
  else if Sys.is_directory dir then
    let entries = Sys.readdir dir |> Array.to_list |> List.sort String.compare in
    List.concat_map
      (fun e -> list_ml_files (Filename.concat dir e))
      entries
  else if
    Filename.check_suffix dir ".ml"
    && not (Filename.check_suffix dir ".pp.ml")
  then [ dir ]
  else []

(** Reads a file completely into a string.
    @param path Path to read.
    @return [Ok content] or [Error message]. *)
let read_file_safe path =
  try
    let ic = open_in_bin path in
    let n = in_channel_length ic in
    let s = really_input_string ic n in
    close_in ic;
    Ok s
  with Sys_error msg -> Error msg

(** Verifies that every executable [.ml] file under [target_dirs] appears in the Cobertura report.
    @param target_dirs Directories containing implementation [.ml] modules.
    @param xml_content Raw Cobertura XML report content.
    @return List of [gap] records for any [.ml] module missing from instrumentation output. *)
let check_all_modules_instrumented ~target_dirs xml_content =
  let ml_files = List.concat_map list_ml_files target_dirs in
  List.filter_map
    (fun path ->
      match read_file_safe path with
      | Error msg ->
          Some { source = path; detail = "Unable to read module: " ^ msg }
      | Ok content ->
          if
            String.includes ~affix:"[@coverage off]" content
            || String.includes ~affix:"[@@@coverage off]" content
            || String.includes ~affix:"BISECT-IGNORE" content
          then
            Some
              {
                source = path;
                detail = "Module contains forbidden coverage exclusion directive";
              }
          else if not (has_executable_let content) then None
          else
            let needle = "filename=\x22" ^ path ^ "\x22" in
            if String.includes ~affix:needle xml_content then None
            else
              Some
                {
                  source = path;
                  detail =
                    "Executable module missing from Cobertura coverage report (untested)";
                })
    ml_files

(** Parses command-line arguments for [check_coverage].
    @param argv Raw argument list excluding executable name.
    @return [Ok (xml_path, summary_opt, dirs)] or [Error usage_msg]. *)
let parse_cli argv =
  let rec loop args xml_opt sum_opt dirs =
    match args with
    | [] -> (
        match xml_opt with
        | Some x -> Ok (x, sum_opt, dirs)
        | None ->
            Error
              "Usage: check_coverage.exe <cobertura.xml> [--summary <summary.txt>] [--dirs dir1,dir2]")
    | "--summary" :: s :: rest -> loop rest xml_opt (Some s) dirs
    | "--dirs" :: d :: rest ->
        let parsed =
          String.split_on_char ',' d |> List.filter (fun x -> x <> "")
        in
        loop rest xml_opt sum_opt parsed
    | flag :: _ when String.starts_with ~prefix:"-" flag ->
        Error ("Unknown flag: " ^ flag)
    | pos :: rest -> (
        match xml_opt with
        | None -> loop rest (Some pos) sum_opt dirs
        | Some _ -> Error ("Unexpected extra positional argument: " ^ pos))
  in
  loop argv None None [ "lib"; "bin" ]

(** CLI entrypoint validating Cobertura XML, optional summary report, and source directories.
    @param argv Command-line arguments: [<cobertura.xml> [--summary <summary.txt>] [--dirs dir1,dir2]].
    @return Process exit code ([0] for 100.00% coverage, [1] on coverage gaps, [2] on usage/IO error). *)
let run argv =
  match parse_cli argv with
  | Error msg ->
      Printf.eprintf "[COVERAGE ERROR] %s\x0a%!" msg;
      2
  | Ok (xml_path, summary_opt, dirs) -> (
      let prefixes =
        List.map
          (fun d -> if String.ends_with ~suffix:"/" d then d else d ^ "/")
          dirs
      in
      match read_file_safe xml_path with
      | Error msg ->
          Printf.eprintf "[COVERAGE IO ERROR] %s: %s\x0a%!" xml_path msg;
          2
      | Ok xml_content -> (
          let xml_gaps =
            check_cobertura_xml ~target_prefixes:prefixes xml_content
          in
          let mod_gaps =
            check_all_modules_instrumented ~target_dirs:dirs xml_content
          in
          let summary_res =
            match summary_opt with
            | None -> Ok []
            | Some spath -> (
                match read_file_safe spath with
                | Error msg -> Error (spath ^ ": " ^ msg)
                | Ok scontent ->
                    Ok
                      (check_bisect_summary ~target_prefixes:prefixes scontent))
          in
          match summary_res with
          | Error msg ->
              Printf.eprintf "[COVERAGE IO ERROR] %s\x0a%!" msg;
              2
          | Ok sum_gaps ->
              let all_gaps = xml_gaps @ sum_gaps @ mod_gaps in
              if all_gaps <> [] then (
                List.iter
                  (fun g ->
                    Printf.eprintf "[COVERAGE GAP] %s: %s\x0a%!" g.source
                      g.detail)
                  all_gaps;
                Printf.eprintf
                  "[COVERAGE FAILED] %d coverage gap(s) detected (100.00%% required).\x0a%!"
                  (List.length all_gaps);
                1)
              else (
                Printf.printf
                  "[COVERAGE PASS] 100.00%% function, line, and branch coverage verified.\x0a%!";
                0)))

(** Entrypoint when invoked as [check_coverage.exe]. *)
let () =
  if Array.length Sys.argv > 0 && Filename.check_suffix Sys.argv.(0) "check_coverage.exe"
  then
    let args =
      Array.to_list (Array.sub Sys.argv 1 (Array.length Sys.argv - 1))
    in
    exit (run args)
