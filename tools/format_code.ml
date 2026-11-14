(** Lossless-string-safe OCaml 5.5, Dune, Makefile, Windows batch, config, and Markdown formatter and format verifier. *)

(** Execution mode for [format_code]. *)
type mode =
  | Write  (** Rewrite non-canonical files in place and exit [0]. *)
  | Check  (** Verify all files match canonical formatting without modifying disk; exit [1] on drift. *)

(** Classification of supported repository file formats. *)
type file_kind =
  | Ocaml_source  (** OCaml [.ml], [.mli], [.mll], or [.mly] source file. *)
  | Makefile_kind  (** POSIX [Makefile] or [*.mk] recipe file requiring leading tabs. *)
  | Markdown_kind  (** Markdown documentation file ([*.md], [*.mld]). *)
  | Windows_script  (** Windows [*.bat], [*.cmd], or [*.ps1] script requiring CRLF line endings. *)
  | Generic_text  (** Dune, OPAM, YAML, JSON, shell, or dotfile text configuration. *)

(** Checks whether [sub] matches [src] at byte offset [pos].
    @param src Full input string.
    @param pos Byte index to test.
    @param sub Expected substring.
    @return [true] if [sub] appears at [pos]. *)
let starts_with_at src pos sub =
  let slen = String.length src in
  let mlen = String.length sub in
  if pos + mlen > slen then false
  else
    let rec loop k =
      if k = mlen then true
      else if src.[pos + k] <> sub.[k] then false
      else loop (k + 1)
    in
    loop 0

(** Attempts to scan an OCaml quoted string literal [{delim|...|delim}] starting at [pos].
    @param src Full OCaml source text.
    @param pos Index pointing at ['{'].
    @return [Some end_pos] right after the closing ['}'] if valid, otherwise [None]. *)
let scan_quoted_string src pos =
  let len = String.length src in
  let rec read_delim i =
    if i >= len then None
    else
      let c = src.[i] in
      if c = '|' then Some (String.sub src (pos + 1) (i - pos - 1), i + 1)
      else if (c >= 'a' && c <= 'z') || c = '_' then read_delim (i + 1)
      else None
  in
  match read_delim (pos + 1) with
  | None -> None
  | Some (delim, body_start) ->
      let closing = "|" ^ delim ^ "}" in
      let clen = String.length closing in
      let rec find_close j =
        if j + clen > len then Some len
        else if starts_with_at src j closing then Some (j + clen)
        else find_close (j + 1)
      in
      find_close body_start

(** Scans a standard OCaml double-quoted string literal ["..."] starting at [pos].
    @param src Full OCaml source text.
    @param pos Index pointing at opening ['"'].
    @return Byte offset immediately following the closing ['"'] (or [String.length src] if unterminated). *)
let scan_double_quoted src pos =
  let len = String.length src in
  let rec loop i =
    if i >= len then len
    else
      let c = src.[i] in
      if c = '\x22' then i + 1
      else if Char.code c = 0x5c then
        if i + 1 < len then loop (i + 2) else len
      else loop (i + 1)
  in
  loop (pos + 1)

(** Strips trailing spaces and tabs from the end of a [Buffer.t] back to the most recent [LF].
    @param keep_two_spaces When [true], preserves an exact two-space Markdown line break suffix.
    @param buf Mutable output buffer being constructed.
    @return Unit. *)
let trim_line_end ~keep_two_spaces buf =
  let s = Buffer.contents buf in
  let slen = String.length s in
  let rec find_trim idx =
    if idx <= 0 then 0
    else
      match s.[idx - 1] with
      | ' ' | '\x09' -> find_trim (idx - 1)
      | _ -> idx
  in
  let trimmed_end = find_trim slen in
  if trimmed_end < slen then (
    let trailing = String.sub s trimmed_end (slen - trimmed_end) in
    Buffer.truncate buf trimmed_end;
    if keep_two_spaces && trimmed_end > 0 && s.[trimmed_end - 1] <> '\x0a'
       && String.equal trailing "  "
    then Buffer.add_string buf "  ")

(** Trims trailing blank lines from [s] and ensures a single trailing [LF] for non-empty content.
    @param s Formatted text content.
    @return Canonical EOF-normalized text. *)
let finalize_eof s =
  let len = String.length s in
  let rec strip_nl i =
    if i <= 0 then 0
    else if s.[i - 1] = '\x0a' then strip_nl (i - 1)
    else i
  in
  let core_end = strip_nl len in
  if core_end = 0 then ""
  else String.sub s 0 core_end ^ "\x0a"

(** Canonically formats an OCaml source/interface string while preserving string and quoted-string literals verbatim.
    @param content Raw OCaml [.ml] or [.mli] text.
    @return Formatted OCaml text with LF line endings, 2-space indentation, trimmed trailing spaces, and single final LF. *)
let format_ocaml_string content =
  let len = String.length content in
  let buf = Buffer.create len in
  let rec loop i at_bol =
    if i >= len then (
      trim_line_end ~keep_two_spaces:false buf;
      finalize_eof (Buffer.contents buf))
    else
      let c = content.[i] in
      if c = '\x0d' then
        let next_i =
          if i + 1 < len && content.[i + 1] = '\x0a' then i + 2 else i + 1
        in
        (trim_line_end ~keep_two_spaces:false buf;
         Buffer.add_char buf '\x0a';
         loop next_i true)
      else if c = '\x0a' then (
        trim_line_end ~keep_two_spaces:false buf;
        Buffer.add_char buf '\x0a';
        loop (i + 1) true)
      else if at_bol && c = '\x09' then (
        Buffer.add_string buf "  ";
        loop (i + 1) true)
      else if at_bol && c = ' ' then (
        Buffer.add_char buf ' ';
        loop (i + 1) true)
      else if c = '\x22' && not (i >= 1 && content.[i - 1] = '\x27' && i + 1 < len && content.[i + 1] = '\x27') then
        let end_i = scan_double_quoted content i in
        (Buffer.add_substring buf content i (end_i - i);
         loop end_i false)
      else if c = '{' then
        match scan_quoted_string content i with
        | Some end_i ->
            Buffer.add_substring buf content i (end_i - i);
            loop end_i false
        | None ->
            Buffer.add_char buf c;
            loop (i + 1) false
      else (
        Buffer.add_char buf c;
        loop (i + 1) false)
  in
  loop 0 true

(** Canonically formats a structured configuration, Makefile, or Markdown string.
    @param preserve_indent_tabs Keep leading tab indentation (required for Makefiles).
    @param preserve_md_breaks Keep intentional two-space Markdown hard line breaks.
    @param content Raw UTF-8 text.
    @return Canonically formatted UTF-8 text with LF line endings and single final LF. *)
let format_text_string ~preserve_indent_tabs ~preserve_md_breaks content =
  let len = String.length content in
  let buf = Buffer.create len in
  let rec loop i at_bol =
    if i >= len then (
      trim_line_end ~keep_two_spaces:preserve_md_breaks buf;
      finalize_eof (Buffer.contents buf))
    else
      let c = content.[i] in
      if c = '\x0d' then
        let next_i =
          if i + 1 < len && content.[i + 1] = '\x0a' then i + 2 else i + 1
        in
        (trim_line_end ~keep_two_spaces:preserve_md_breaks buf;
         Buffer.add_char buf '\x0a';
         loop next_i true)
      else if c = '\x0a' then (
        trim_line_end ~keep_two_spaces:preserve_md_breaks buf;
        Buffer.add_char buf '\x0a';
        loop (i + 1) true)
      else if at_bol && c = '\x09' then (
        if preserve_indent_tabs then Buffer.add_char buf '\x09'
        else Buffer.add_string buf "  ";
        loop (i + 1) true)
      else if at_bol && c = ' ' then (
        Buffer.add_char buf ' ';
        loop (i + 1) true)
      else (
        Buffer.add_char buf c;
        loop (i + 1) false)
  in
  loop 0 true

(** Canonically formats a Windows batch or PowerShell script with CRLF line endings.
    @param content Raw UTF-8 script text.
    @return Canonically formatted UTF-8 text with 2-space indentation, trimmed trailing spaces, and CRLF line endings. *)
let format_windows_script content =
  let normalized =
    format_text_string ~preserve_indent_tabs:false ~preserve_md_breaks:false
      content
  in
  let len = String.length normalized in
  let buf = Buffer.create (len + 32) in
  for i = 0 to len - 1 do
    let c = normalized.[i] in
    if c = '\x0a' then Buffer.add_string buf "\x0d\x0a"
    else Buffer.add_char buf c
  done;
  Buffer.contents buf

(** Classifies a file path into its formatting category, or [None] for ignored/unsupported files.
    @param path Candidate file path.
    @return [Some file_kind] when formattable, otherwise [None]. *)
let classify_file path =
  let base = Filename.basename path in
  if
    Filename.check_suffix base ".ml"
    || Filename.check_suffix base ".mli"
    || Filename.check_suffix base ".mll"
    || Filename.check_suffix base ".mly"
  then Some Ocaml_source
  else if
    String.equal base "Makefile"
    || String.equal base "GNUmakefile"
    || Filename.check_suffix base ".mk"
  then Some Makefile_kind
  else if
    Filename.check_suffix base ".md"
    || Filename.check_suffix base ".markdown"
    || Filename.check_suffix base ".mld"
  then Some Markdown_kind
  else if
    Filename.check_suffix base ".bat"
    || Filename.check_suffix base ".cmd"
    || Filename.check_suffix base ".ps1"
  then Some Windows_script
  else if
    String.equal base "dune"
    || String.equal base "dune-project"
    || String.equal base "dune-workspace"
    || String.equal base ".gitignore"
    || String.equal base ".gitattributes"
    || String.equal base ".editorconfig"
    || Filename.check_suffix base ".dune"
    || Filename.check_suffix base ".opam"
    || Filename.check_suffix base ".yml"
    || Filename.check_suffix base ".yaml"
    || Filename.check_suffix base ".json"
    || Filename.check_suffix base ".sh"
  then Some Generic_text
  else None

(** Determines whether a directory basename should be skipped during workspace traversal.
    @param base Directory basename.
    @return [true] for build, VCS, switch, coverage, and cache directories. *)
let is_ignored_dir base =
  String.equal base ".git"
  || String.equal base "_build"
  || String.equal base "_opam"
  || String.equal base "_coverage"
  || String.equal base "_doc"
  || String.equal base "dist"
  || String.equal base "release"
  || String.equal base "release-assets"
  || String.equal base "node_modules"
  || String.equal base ".cache"

(** Recursively collects formattable files under [root].
    @param root File or directory path.
    @return Sorted list of [(path, file_kind)] pairs. *)
let rec collect_files root =
  if not (Sys.file_exists root) then []
  else if Sys.is_directory root then
    let base = Filename.basename root in
    if is_ignored_dir base then []
    else
      let entries = Sys.readdir root |> Array.to_list |> List.sort String.compare in
      List.concat_map
        (fun entry ->
          let child =
            if String.equal root "." then entry else Filename.concat root entry
          in
          collect_files child)
        entries
  else
    match classify_file root with
    | Some k -> [ (root, k) ]
    | None -> []

(** Reads a file safely in binary mode.
    @param path File path to read.
    @return [Ok bytes] or [Error msg]. *)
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
    @param content Exact byte string to write.
    @return [Ok ()] or [Error msg]. *)
let write_file_safe path content =
  try
    let oc = open_out_bin path in
    output_string oc content;
    close_out oc;
    Ok ()
  with Sys_error msg -> Error msg

(** Formats [content] according to [kind].
    @param kind Classified file type.
    @param content Raw file content.
    @return Canonically formatted content. *)
let format_by_kind kind content =
  match kind with
  | Ocaml_source -> format_ocaml_string content
  | Makefile_kind ->
      format_text_string ~preserve_indent_tabs:true ~preserve_md_breaks:false
        content
  | Markdown_kind ->
      format_text_string ~preserve_indent_tabs:false ~preserve_md_breaks:true
        content
  | Windows_script -> format_windows_script content
  | Generic_text ->
      format_text_string ~preserve_indent_tabs:false ~preserve_md_breaks:false
        content

(** Parses CLI arguments for [format_code].
    @param argv Raw CLI arguments excluding executable name.
    @return [Ok (mode, paths)] or [Error usage_msg]. *)
let parse_cli argv =
  let rec loop args cur_mode paths =
    match args with
    | [] ->
        let final_paths = if paths = [] then [ "." ] else List.rev paths in
        Ok (cur_mode, final_paths)
    | "--write" :: rest -> loop rest Write paths
    | "--check" :: rest -> loop rest Check paths
    | flag :: _ when String.starts_with ~prefix:"-" flag ->
        Error
          ("Unknown flag: " ^ flag
         ^ " (Usage: format_code.exe [--write | --check] [paths...])")
    | p :: rest -> loop rest cur_mode (p :: paths)
  in
  loop argv Write []

(** CLI entrypoint formatting or checking workspace files.
    @param argv Command-line arguments ([--write | --check] followed by optional target file/directory paths).
    @return Process exit code ([0] on pass/write, [1] on format drift in [--check], [2] on CLI/IO error). *)
let run argv =
  match parse_cli argv with
  | Error msg ->
      Printf.eprintf "[FMT ERROR] %s\x0a%!" msg;
      2
  | Ok (mode, roots) -> (
      let missing = List.filter (fun r -> not (Sys.file_exists r)) roots in
      match missing with
      | m :: _ ->
          Printf.eprintf "[FMT ERROR] Path does not exist: %s\x0a%!" m;
          2
      | [] ->
          let targets = List.concat_map collect_files roots in
          let rec process items drifted modified =
            match items with
            | [] -> (
                match mode with
                | Write ->
                    Printf.printf
                      "[FMT] Auto-format complete (%d/%d file(s) updated).\x0a%!"
                      modified (List.length targets);
                    0
                | Check ->
                    let drift_list = List.rev drifted in
                    if drift_list <> [] then (
                      List.iter
                        (fun p ->
                          Printf.eprintf "[FMT DRIFT] %s requires formatting\x0a%!" p)
                        drift_list;
                      Printf.eprintf
                        "[FMT FAILED] %d file(s) failed formatting check.\x0a%!"
                        (List.length drift_list);
                      1)
                    else (
                      Printf.printf
                        "[FMT PASS] Canonical formatting verified across %d file(s).\x0a%!"
                        (List.length targets);
                      0))
            | (path, kind) :: rest -> (
                match read_file_safe path with
                | Error msg ->
                    Printf.eprintf "[FMT IO ERROR] %s: %s\x0a%!" path msg;
                    2
                | Ok raw ->
                    let formatted = format_by_kind kind raw in
                    if String.equal raw formatted then
                      process rest drifted modified
                    else
                      match mode with
                      | Check -> process rest (path :: drifted) modified
                      | Write -> (
                          match write_file_safe path formatted with
                          | Error msg ->
                              Printf.eprintf "[FMT IO ERROR] %s: %s\x0a%!" path
                                msg;
                              2
                          | Ok () ->
                              Printf.printf "[FMT] Formatted %s\x0a%!" path;
                              process rest drifted (modified + 1)))
          in
          process targets [] 0)

(** Entrypoint when invoked as [format_code.exe]. *)
let () =
  if Array.length Sys.argv > 0 && Filename.check_suffix Sys.argv.(0) "format_code.exe"
  then
    let args =
      Array.to_list (Array.sub Sys.argv 1 (Array.length Sys.argv - 1))
    in
    exit (run args)
