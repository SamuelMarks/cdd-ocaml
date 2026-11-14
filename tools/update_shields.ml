(** Automated generator and in-place updater for `% doc coverage` and `% test coverage` shields in [README.md]. *)

(** Supported coverage shield categories managed in [README.md]. *)
type shield_kind =
  | Doc_coverage  (** Documentation coverage badge (`% doc coverage`). *)
  | Test_coverage  (** Test coverage badge (`% test coverage`). *)

(** Parsed command-line options for [update_shields]. *)
type cli_config = {
  readme_path : string;  (** Target Markdown file path (default ["README.md"]). *)
  doc_dirs : string list option;  (** Optional directories to audit for [% doc coverage]. *)
  summary_path : string option;  (** Optional Bisect summary report path for [% test coverage]. *)
  xml_path : string option;  (** Optional Cobertura XML report path for [% test coverage]. *)
  check_only : bool;  (** When [true], verify shields without modifying [readme_path]. *)
}

(** Selects the canonical Shields.io color name for a coverage percentage.
    @param pct Coverage percentage in [0.0 .. 100.0].
    @return Shields.io badge color identifier. *)
let shield_color pct =
  if pct >= 100.0 then "brightgreen"
  else if pct >= 90.0 then "green"
  else if pct >= 80.0 then "yellowgreen"
  else if pct >= 70.0 then "yellow"
  else if pct >= 60.0 then "orange"
  else "red"

(** Clamps a floating-point coverage percentage to [[0.0, 100.0]].
    @param pct Raw percentage value.
    @return Clamped percentage in [[0.0, 100.0]]. *)
let clamp_pct pct =
  if pct < 0.0 then 0.0 else if pct > 100.0 then 100.0 else pct

(** Formats a coverage percentage cleanly (stripping redundant trailing decimal zeros).
    @param pct Coverage percentage in [0.0 .. 100.0].
    @return Formatted numeric percentage string without trailing [`%`] (e.g., ["100"] or ["97.5"]). *)
let format_percentage pct =
  let c = clamp_pct pct in
  let raw = Printf.sprintf "%.2f" c in
  if String.ends_with ~suffix:".00" raw then
    String.sub raw 0 (String.length raw - 3)
  else if String.ends_with ~suffix:"0" raw then
    String.sub raw 0 (String.length raw - 1)
  else raw

(** Builds a complete Markdown shield line for [kind] and [pct].
    @param kind Shield category ([Doc_coverage] or [Test_coverage]).
    @param pct Coverage percentage in [0.0 .. 100.0].
    @return Single Markdown badge line linking to [#quality-gates--verification]. *)
let render_shield kind pct =
  let pct_str = format_percentage pct in
  let color = shield_color pct in
  match kind with
  | Doc_coverage ->
      Printf.sprintf
        "[![Doc Coverage: %s%%](https://img.shields.io/badge/doc%%20coverage-%s%%25-%s.svg)](#quality-gates--verification)"
        pct_str pct_str color
  | Test_coverage ->
      Printf.sprintf
        "[![Test Coverage: %s%%](https://img.shields.io/badge/test%%20coverage-%s%%25-%s.svg)](#quality-gates--verification)"
        pct_str pct_str color

(** Checks whether a single Markdown line represents an existing shield for [kind].
    @param kind Shield category to match.
    @param line Single line from [README.md].
    @return [true] when [line] is an existing badge for [kind]. *)
let is_matching_shield_line kind line =
  let lower = String.lowercase_ascii (String.trim line) in
  if not (String.starts_with ~prefix:"[![" lower) then false
  else
    match kind with
    | Doc_coverage ->
        String.starts_with ~prefix:"[![doc coverage" lower
        || String.includes ~affix:"/badge/doc%20coverage-" lower
        || String.includes ~affix:"/badge/doc_coverage-" lower
        || String.includes ~affix:"/badge/odoc-" lower
    | Test_coverage ->
        String.starts_with ~prefix:"[![test coverage" lower
        || String.includes ~affix:"/badge/test%20coverage-" lower
        || String.includes ~affix:"/badge/test_coverage-" lower
        || String.includes ~affix:"/badge/coverage-" lower

(** Checks whether a line is any Markdown linked badge (`[![...](...)]...`).
    @param line Single line from [README.md].
    @return [true] if trimmed [line] begins with [`[![`]. *)
let is_any_badge_line line =
  String.starts_with ~prefix:"[![" (String.trim line)

(** Checks whether a line is a License shield line so new coverage shields can precede it.
    @param line Single line from [README.md].
    @return [true] when [line] is a license badge. *)
let is_license_badge_line line =
  let lower = String.lowercase_ascii (String.trim line) in
  String.starts_with ~prefix:"[![license" lower

(** Normalizes CRLF/CR line endings to LF and splits text into lines without a trailing empty element after final LF.
    @param text Raw Markdown content.
    @return List of LF-free lines. *)
let split_normalized_lines text =
  let len = String.length text in
  let buf = Buffer.create len in
  let rec norm i =
    if i < len then (
      let c = text.[i] in
      if c = '\x0d' then (
        Buffer.add_char buf '\x0a';
        let next_i =
          if i + 1 < len && text.[i + 1] = '\x0a' then i + 2 else i + 1
        in
        norm next_i)
      else (
        Buffer.add_char buf c;
        norm (i + 1)))
  in
  norm 0;
  let s = Buffer.contents buf in
  let raw_lines = String.split_on_char '\x0a' s in
  match List.rev raw_lines with
  | "" :: rev_rest -> List.rev rev_rest
  | _ -> raw_lines

(** Inserts [new_line] into [lines] when no matching shield line existed previously.
    @param lines Normalized lines of [README.md].
    @param new_line Rendered Markdown shield line to insert.
    @return Updated list of lines containing [new_line]. *)
let insert_new_shield lines new_line =
  let has_any_badge = List.exists is_any_badge_line lines in
  if has_any_badge then
    let has_license = List.exists is_license_badge_line lines in
    if has_license then
      let rec before_license ls inserted acc =
        match ls with
        | [] -> List.rev acc
        | h :: rest when (not inserted) && is_license_badge_line h ->
            before_license rest true (h :: new_line :: acc)
        | h :: rest -> before_license rest inserted (h :: acc)
      in
      before_license lines false []
    else
      let last_badge_idx =
        let rec find_last ls idx last =
          match ls with
          | [] -> last
          | h :: rest ->
              let next_last = if is_any_badge_line h then idx else last in
              find_last rest (idx + 1) next_last
        in
        find_last lines 0 0
      in
      let rec after_last ls idx acc =
        match ls with
        | [] -> List.rev acc
        | h :: rest ->
            let acc2 =
              if idx = last_badge_idx then new_line :: h :: acc else h :: acc
            in
            after_last rest (idx + 1) acc2
      in
      after_last lines 0 []
  else
    (* No badges exist yet: insert after `# Title` (and optional `> ...` lead block). *)
    match lines with
    | [] -> [ new_line ]
    | h :: rest when String.starts_with ~prefix:"#" (String.trim h) ->
        let rec take_intro rs acc =
          match rs with
          | "" :: r2 -> take_intro r2 ("" :: acc)
          | q :: r2 when String.starts_with ~prefix:">" (String.trim q) ->
              take_intro r2 (q :: acc)
          | _ -> (List.rev acc, rs)
        in
        let intro, remainder = take_intro rest [ h ] in
        let trimmed_intro =
          match List.rev intro with
          | "" :: rev_prefix -> List.rev rev_prefix
          | _ -> intro
        in
        let sep_after =
          match remainder with "" :: _ | [] -> [] | _ -> [ "" ]
        in
        trimmed_intro @ [ ""; new_line ] @ sep_after @ remainder
    | _ -> new_line :: "" :: lines

(** Adds or updates the specified coverage shield inside [readme_content].
    @param kind Shield category to insert or update in place.
    @param pct Coverage percentage in [0.0 .. 100.0].
    @param readme_content Existing UTF-8 [README.md] text.
    @return Updated [README.md] text with LF line endings and single trailing newline. *)
let upsert_shield kind pct readme_content =
  let badge = render_shield kind pct in
  let lines = split_normalized_lines readme_content in
  let replaced = ref false in
  let updated =
    List.map
      (fun line ->
        if (not !replaced) && is_matching_shield_line kind line then (
          replaced := true;
          badge)
        else line)
      lines
  in
  let final_lines =
    if !replaced then updated else insert_new_shield lines badge
  in
  String.concat "\x0a" final_lines ^ "\x0a"

(** Attempts to parse a `<covered>/<total>` ratio token such as ["3578/3578"].
    @param tok Whitespace-delimited token.
    @return [Some (covered, total)] when valid, otherwise [None]. *)
let parse_ratio_token tok =
  match String.split_on_char '/' tok with
  | [ a; b ] -> (
      match (int_of_string_opt a, int_of_string_opt b) with
      | Some cov, Some tot when cov >= 0 && tot >= 0 && cov <= tot ->
          Some (cov, tot)
      | _ -> None)
  | _ -> None

(** Computes a coverage percentage from `(covered, total)` counts, capping `< 100%` ratios at [99.99].
    @param covered Covered point count.
    @param total Total instrumentable point count.
    @return Percentage in [[0.0, 100.0]]. *)
let ratio_to_pct covered total =
  if total <= 0 then 100.0
  else if covered >= total then 100.0
  else
    let raw = 100.0 *. float_of_int covered /. float_of_int total in
    if raw >= 100.0 then 99.99 else raw

(** Extracts overall expression/point coverage percentage from [bisect-ppx-report summary] text.
    @param summary_content Raw output of [bisect-ppx-report summary --per-file].
    @return [Ok percentage] in [0.0 .. 100.0] or [Error reason]. *)
let parse_bisect_percentage summary_content =
  let lines = String.split_on_char '\x0a' summary_content in
  let project_ratio = ref None in
  let sum_cov = ref 0 in
  let sum_tot = ref 0 in
  let saw_any = ref false in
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
      let ratio_opt = List.find_map parse_ratio_token tokens in
      match ratio_opt with
      | None -> ()
      | Some (c, t) ->
          if String.includes ~affix:"Project coverage" norm then
            project_ratio := Some (c, t)
          else (
            saw_any := true;
            sum_cov := !sum_cov + c;
            sum_tot := !sum_tot + t))
    lines;
  match !project_ratio with
  | Some (c, t) -> Ok (ratio_to_pct c t)
  | None ->
      if !saw_any then Ok (ratio_to_pct !sum_cov !sum_tot)
      else Error "No '<covered>/<total>' point ratios found in Bisect summary"

(** Extracts an XML attribute value [attr="..."] from a tag snippet.
    @param attr Attribute name.
    @param tag XML tag string.
    @return [Some value] or [None]. *)
let extract_xml_attr attr tag =
  let pat = attr ^ "=\x22" in
  let plen = String.length pat in
  let tlen = String.length tag in
  let rec find i =
    if i + plen > tlen then None
    else if String.equal (String.sub tag i plen) pat then
      let start = i + plen in
      let rec find_q j =
        if j >= tlen then None
        else if tag.[j] = '\x22' then Some (String.sub tag start (j - start))
        else find_q (j + 1)
      in
      find_q start
    else find (i + 1)
  in
  find 0

(** Extracts overall line/branch coverage percentage from a Cobertura XML report.
    @param xml_content Raw Cobertura XML document string.
    @return [Ok percentage] in [0.0 .. 100.0] or [Error reason]. *)
let parse_cobertura_percentage xml_content =
  let idx_opt =
    let pat = "<coverage " in
    let plen = String.length pat in
    let xlen = String.length xml_content in
    let rec find i =
      if i + plen > xlen then None
      else if String.equal (String.sub xml_content i plen) pat then Some i
      else find (i + 1)
    in
    find 0
  in
  match idx_opt with
  | None -> Error "Missing '<coverage ...>' root element in Cobertura XML"
  | Some start -> (
      let xlen = String.length xml_content in
      let rec find_gt j =
        if j >= xlen then xlen
        else if xml_content.[j] = '>' then j + 1
        else find_gt (j + 1)
      in
      let tag = String.sub xml_content start (find_gt start - start) in
      match extract_xml_attr "line-rate" tag with
      | None -> Error "Missing 'line-rate' attribute on '<coverage>' element"
      | Some lr_s -> (
          match float_of_string_opt lr_s with
          | None -> Error ("Invalid 'line-rate' float: " ^ lr_s)
          | Some lr ->
              let rate =
                match extract_xml_attr "branch-rate" tag with
                | Some br_s -> (
                    match float_of_string_opt br_s with
                    | Some br -> min lr br
                    | None -> lr)
                | None -> lr
              in
              let gaps =
                Check_coverage.check_cobertura_xml
                  ~target_prefixes:[ "lib/"; "bin/" ] xml_content
              in
              let pct = clamp_pct (rate *. 100.0) in
              if gaps <> [] && pct >= 100.0 then Ok 99.99 else Ok pct))

(** Reads a file safely in binary mode.
    @param path File path to read.
    @return [Ok contents] or [Error detail]. *)
let read_file_safe path =
  try
    let ic = open_in_bin path in
    let n = in_channel_length ic in
    let s = really_input_string ic n in
    close_in ic;
    Ok s
  with Sys_error msg -> Error msg

(** Writes a file safely in binary mode.
    @param path Destination file path.
    @param content Full UTF-8 text to write.
    @return [Ok ()] or [Error detail]. *)
let write_file_safe path content =
  try
    let oc = open_out_bin path in
    output_string oc content;
    close_out oc;
    Ok ()
  with Sys_error msg -> Error msg

(** Parses CLI flags for [update_shields].
    @param argv Raw CLI arguments excluding executable name.
    @return [Ok cli_config] or [Error usage_msg]. *)
let parse_cli argv =
  let rec loop args cfg =
    match args with
    | [] ->
        if
          cfg.doc_dirs = None && cfg.summary_path = None && cfg.xml_path = None
        then
          Error
            "Specify at least one of --doc-dirs <dirs>, --coverage-summary <file>, or --coverage-xml <file>"
        else Ok cfg
    | "--readme" :: r :: rest -> loop rest { cfg with readme_path = r }
    | "--doc-dirs" :: d :: rest ->
        let dirs =
          String.split_on_char ',' d |> List.filter (fun s -> s <> "")
        in
        loop rest { cfg with doc_dirs = Some dirs }
    | "--coverage-summary" :: s :: rest ->
        loop rest { cfg with summary_path = Some s }
    | "--coverage-xml" :: x :: rest -> loop rest { cfg with xml_path = Some x }
    | "--check" :: rest -> loop rest { cfg with check_only = true }
    | flag :: _ -> Error ("Unknown or incomplete argument: " ^ flag)
  in
  loop argv
    {
      readme_path = "README.md";
      doc_dirs = None;
      summary_path = None;
      xml_path = None;
      check_only = false;
    }

(** Computes the test coverage percentage from configured summary and/or Cobertura XML files.
    @param summary_path Optional Bisect summary path.
    @param xml_path Optional Cobertura XML path.
    @return [Ok (Some pct)], [Ok None], or [Error reason]. *)
let resolve_test_pct ~summary_path ~xml_path =
  match (summary_path, xml_path) with
  | None, None -> Ok None
  | Some spath, xml_opt -> (
      match read_file_safe spath with
      | Error msg -> Error (spath ^ ": " ^ msg)
      | Ok scontent -> (
          match parse_bisect_percentage scontent with
          | Error e -> Error e
          | Ok pct -> (
              match xml_opt with
              | None -> Ok (Some pct)
              | Some xpath -> (
                  match read_file_safe xpath with
                  | Error msg -> Error (xpath ^ ": " ^ msg)
                  | Ok xcontent ->
                      let gaps =
                        Check_coverage.check_cobertura_xml
                          ~target_prefixes:[ "lib/"; "bin/" ] xcontent
                      in
                      if gaps <> [] && pct >= 100.0 then Ok (Some 99.99)
                      else Ok (Some pct)))))
  | None, Some xpath -> (
      match read_file_safe xpath with
      | Error msg -> Error (xpath ^ ": " ^ msg)
      | Ok xcontent -> (
          match parse_cobertura_percentage xcontent with
          | Error e -> Error e
          | Ok pct -> Ok (Some pct)))

(** CLI entrypoint computing and adding/updating documentation and/or test coverage shields in [README.md].
    @param argv Command-line arguments ([--readme <file>] [--doc-dirs <d1,d2>] [--coverage-summary <file>] [--coverage-xml <file>] [--check]).
    @return Process exit code ([0] on success, [1] on drift in [--check], [2] on CLI/IO/parse error). *)
let run argv =
  match parse_cli argv with
  | Error msg ->
      Printf.eprintf "[SHIELDS ERROR] %s\x0a%!" msg;
      2
  | Ok cfg -> (
      match read_file_safe cfg.readme_path with
      | Error msg ->
          Printf.eprintf "[SHIELDS IO ERROR] %s: %s\x0a%!" cfg.readme_path msg;
          2
      | Ok orig_readme -> (
          let doc_res =
            match cfg.doc_dirs with
            | None -> Ok None
            | Some dirs -> (
                match Check_doc_coverage.compute_stats dirs with
                | Error e -> Error e
                | Ok st -> Ok (Some st.percentage))
          in
          match doc_res with
          | Error e ->
              Printf.eprintf "[SHIELDS DOC ERROR] %s\x0a%!" e;
              2
          | Ok doc_pct_opt -> (
              match
                resolve_test_pct ~summary_path:cfg.summary_path
                  ~xml_path:cfg.xml_path
              with
              | Error e ->
                  Printf.eprintf "[SHIELDS COVERAGE ERROR] %s\x0a%!" e;
                  2
              | Ok test_pct_opt ->
                  let step1 =
                    match test_pct_opt with
                    | None -> orig_readme
                    | Some pct ->
                        Printf.printf
                          "[SHIELDS] Computed test coverage: %s%%\x0a%!"
                          (format_percentage pct);
                        upsert_shield Test_coverage pct orig_readme
                  in
                  let updated =
                    match doc_pct_opt with
                    | None -> step1
                    | Some pct ->
                        Printf.printf
                          "[SHIELDS] Computed doc coverage: %s%%\x0a%!"
                          (format_percentage pct);
                        upsert_shield Doc_coverage pct step1
                  in
                  if String.equal orig_readme updated then (
                    Printf.printf "[SHIELDS] %s shields are up to date.\x0a%!"
                      cfg.readme_path;
                    0)
                  else if cfg.check_only then (
                    Printf.eprintf
                      "[SHIELDS DRIFT] %s coverage shields are out of date.\x0a%!"
                      cfg.readme_path;
                    1)
                  else
                    match write_file_safe cfg.readme_path updated with
                    | Error msg ->
                        Printf.eprintf "[SHIELDS IO ERROR] %s: %s\x0a%!"
                          cfg.readme_path msg;
                        2
                    | Ok () ->
                        Printf.printf
                          "[SHIELDS] Updated coverage shield(s) in %s.\x0a%!"
                          cfg.readme_path;
                        0)))

(** Entrypoint when invoked as [update_shields.exe]. *)
let () =
  if Array.length Sys.argv > 0 && Filename.check_suffix Sys.argv.(0) "update_shields.exe"
  then
    let args =
      Array.to_list (Array.sub Sys.argv 1 (Array.length Sys.argv - 1))
    in
    exit (run args)
