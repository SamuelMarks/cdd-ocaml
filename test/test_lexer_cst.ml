(** Lossless round-trip, unit, and property tests for [Trivia], [Token], [Lexer], [Cst], [Cst_parser], and [Cst_printer]. *)

open Cdd_ocaml

(** Asserts that [src] lexes, parses into a [Cst.source_file], and prints back byte-for-byte identically.
    @param label Diagnostic test case name.
    @param src Input OCaml 5.5 source text.
    @return Parsed [Cst.source_file] for further structural assertions. *)
let assert_roundtrip label src =
  let toks =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:(label ^ " lex")
      (Lexer.tokenize ~source_name:"test.ml" src)
  in
  Test_runner.assert_string_eq ~msg:(label ^ " lex reconstruct") src
    (Lexer.reconstruct toks);
  let cst =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:(label ^ " cst parse")
      (Cst_parser.parse ~source_name:"test.ml" src)
  in
  Test_runner.assert_string_eq ~msg:(label ^ " cst print") src
    (Cst_printer.print cst);
  cst

(** Exercises all [Trivia] and [Token] helper functions and equality branches.
    @param () Unit argument.
    @return Unit. *)
let test_trivia_and_token () =
  let kinds =
    [
      Trivia.Whitespace;
      Trivia.Newline;
      Trivia.Block_comment;
      Trivia.Doc_comment;
      Trivia.Line_directive;
    ]
  in
  List.iter
    (fun k ->
      let t = Trivia.make_synthetic k "txt" in
      Test_runner.assert_bool_eq ~msg:"triv self eq" true (Trivia.equal t t);
      Test_runner.assert_string_eq ~msg:"triv to_string" "txt"
        (Trivia.to_string t))
    kinds;
  Test_runner.assert_bool_eq ~msg:"triv diff kind" false
    (Trivia.equal
       (Trivia.make_synthetic Trivia.Whitespace " ")
       (Trivia.make_synthetic Trivia.Newline " "));
  Test_runner.assert_bool_eq ~msg:"triv diff text" false
    (Trivia.equal
       (Trivia.make_synthetic Trivia.Whitespace " ")
       (Trivia.make_synthetic Trivia.Whitespace "  "));
  let short_doc = Trivia.make_synthetic Trivia.Doc_comment "(**)" in
  Test_runner.assert_equal ~eq:(Option.equal String.equal)
    ~pp:(fun _ -> "opt")
    ~msg:"short synthetic doc" (Some "")
    (Trivia.extract_docstring_body short_doc);
  let full_doc = Trivia.make_synthetic Trivia.Doc_comment "(** hello *)" in
  let ws = Trivia.make_synthetic Trivia.Whitespace "  " in
  Test_runner.assert_equal ~eq:(Option.equal String.equal)
    ~pp:(fun _ -> "opt")
    ~msg:"last_docstring_in_list" (Some "hello")
    (Trivia.last_docstring_in_list [ short_doc; full_doc; ws ]);
  Test_runner.assert_string_eq ~msg:"format empty doc" "  (** *)"
    (Trivia.format_docstring ~indent:"  " "   ");
  Test_runner.assert_string_eq ~msg:"format single doc with *)" "(** a * ) b *)"
    (Trivia.format_docstring "a *) b");
  Test_runner.assert_string_eq ~msg:"format multi doc"
    "  (** line1\x0a      line2 *)"
    (Trivia.format_docstring ~indent:"  " "line1\x0aline2");
  let syn_tok =
    Token.make_synthetic ~leading:[ ws ] ~trailing:[ ws ] Token.Kw_let "let"
  in
  Test_runner.assert_string_eq ~msg:"token to_string" "  let  "
    (Token.to_string syn_tok)

(** Exercises every OCaml 5.5 keyword, literal, operator, comment, and lexer error branch.
    @param () Unit argument.
    @return Unit. *)
let test_lexer_exhaustive () =
  let all_Constructs =
    String.concat "\x0a"
      [
        "#!/usr/bin/env ocaml";
        "# 10 \x22gen.ml\x22\x0d";
        "#42";
        "(**) (* normal (* nested \x22*)\x22 {|*)|} {a_b|*)|a_b} {x} *) *) (** doc *) (** * star *)";
        "type and nonrec rec mutable of class object end val method inherit initializer";
        "private virtual let in fun function match with module struct end sig end begin end open";
        "include external exception true false if then else effect";
        "ident\x09Upper\x0c~lbl: ?opt: ~coerced:> ~ ? ~1 ?1 `Poly `lower ` ";
        "let* x = 1 and+ y = 2 in 0 42 3.14 1..10 1e5 2E+3 4e-2 0x1.fp+3 0X10P2 0xFF 1e";
        "\x22str \x5c\x22 esc\x22 {|quoted|} {sql|select 1|sql} 'a' '\x5cn' '\x5cx41' '\x5ctoo_long_esc 'tyvar 'too_long_char";
        "{ } ( ) [ ] [@a] [@@b] [@@@c] ; ;; , # : . = | * -> !pref ~-neg ?~q + @";
        " \x09\x0c\x0d'\x5cab";
      ]
  in
  let _ = assert_roundtrip "all_constructs" (all_Constructs ^ "\x0d\x0a") in
  let _ = assert_roundtrip "empty_file" "" in
  let _ = assert_roundtrip "only_trivia" "  (* just comment *)\x0a  " in
  let _ =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"open brace at eof lex"
      (Lexer.tokenize "{")
  in
  let bad_lex =
    [
      "(* unclosed";
      "(* \x22unclosed str in comment";
      "(* {|unclosed quoted in comment";
      "\x22unclosed string";
      "\x22trailing backslash\x5c";
      "{delim|unclosed quoted";
    ]
  in
  List.iter
    (fun bad ->
      let _ =
        Test_runner.assert_err
          ~pp_ok:(fun _ -> "tokens")
          ~msg:("lex must reject: " ^ bad)
          (Lexer.tokenize bad)
      in
      ())
    bad_lex

(** Exercises all CST nodes: records, classes, codecs, submodules, OCaml 5.5 syntax, attributes, and error branches.
    @param () Unit argument.
    @return Unit. *)
let test_cst_comprehensive () =
  let rich_ml =
    String.concat "\x0a"
      [
        "(** Rich OCaml 5.5 test module. *)";
        "";
        "[@@@ocaml.text \x22floating\x22]";
        "";
        "type nonrec 'a rich_rec = {";
        "  mutable id : int [@json.key \x22$id\x5c\x22\x5c\x5c\x5cn\x5cr\x5ct\x5cz\x22] [@other]; (* inline *)";
        "  flag : bool;";
        "  score : float;";
        "  name : string;";
        "  empty_u : unit;";
        "  raw_j1 : json;";
        "  raw_j2 : Json.t;";
        "  raw_j3 : Json_runtime.json;";
        "  raw_j4 : Cdd_ocaml.Json.t;";
        "  sub_r : Sub.item;";
        "  plain_r : other_udt;";
        "  opt_list : (int option) list;";
        "  tup_raw : (int * string);";
        "  comma_raw : (int, string);";
        "  res_raw : (int, string) result;";
        "  fn_paren : int -> (string);";
        "  fn_raw : int -> string option;";
        "  non_item_br : int [@@wrong_level];";
        "  unclosed_grp : (int) + (int)";
        "} [@@json.empty_object] [@@nested [1; [2]]]";
        "and trailing_semi_rec = { only_f : int; }";
        "and rec_item_attr = { k : int } [@item_attr]";
        "and sum_t = A of int | B";
        "and ext_t = external \x22caml_ext\x22";
        "and weird_brace = { 123 }";
        "and abstract_t;;";
        "";
        "class virtual sample_cls ~a:(a : int) ~k:v ~b ?c:c ?c2:(c2 = 1) ?d ~(e : string) ?(f = 2) ~(()) (g : bool) pos () = fun z -> object (self)";
        "  val x : int = a [@attr]";
        "  inherit base_cls";
        "  val mutable y = b";
        "  val untyped_bad : = 0";
        "  val! bang_val = 1";
        "  method get_x : int = x [@key \x22xKey\x22]";
        "  method untyped_m = x";
        "  method private helper (n : int) : int = n + z";
        "  method! bang_m = 1";
        "  initializer ()";
        "  constraint 'a = int";
        "end [@@cls_attr]";
        "and empty_cls () = object end";
        "class cls_item_attr () = object end [@item_attr]";
        "";
        "let e1 = x let e2 = M.A let e3 = 1 let e4 = 1.0 let e5 = \x22s\x22 let e6 = {|q|} let e7 = 'c' let e8 = true let e9 = false let e10 = `Tag let e11 = () let e12 = [] let e13 = { k = 1 } module E14 = struct end";
        "let mixed_codec_and_op = 1 and ( + ) a b = a";
        "";
        "class alias_cls = empty_cls";
        "class type cls_type_example = object method m : int end";
        "";
        "(* Banner above codecs *)";
        "let rec rich_rec_to_json x = x";
        "and rich_rec_of_json y = y";
        "let rich_rec_to_json_string s = s";
        "let rich_rec_of_json_string s = s";
        "(* Banner below codecs *)";
        "";
        "let user_helper (module M : S) (poly_f : 'a. 'a -> 'a) =";
        "  let pre = poly_f 1 in";
        "  let type local_rec = { k : int } in";
        "  { k = pre }";
        "";
        "module Sub : sig";
        "  type item = { v : int }";
        "  class c_sig : int -> object val v : int method get_v : int end";
        "  val item_to_json : item -> json";
        "  val poly_id : 'a. 'a -> 'a";
        "  val mod_exp : (module S) -> int";
        "  val plain_val : int";
        "end = struct";
        "  type item = { v : int }";
        "  class c_sig (x : int) = object val v : int = x method get_v : int = v end";
        "  let item_to_json x = x";
        "  let poly_id : 'a. 'a -> 'a = fun x -> x";
        "  let mod_exp (module M : S) = 0";
        "  let plain_val = 5";
        "end [@@mod_attr]";
        "";
        "module type S_sig = sig type t end";
        "module AliasMod = Sub";
        "";
      ]
  in
  let cst = assert_roundtrip "rich_ml" rich_ml in
  (* Verify print_item and attribute helper functions on parsed Type_decl_group. *)
  List.iter
    (fun item ->
      let s = Cst_printer.print_item item in
      Test_runner.assert_true ~msg:"item slice non-empty"
        (not (String.is_empty s));
      match item with
      | Cst.Type_decl_group (td :: _) -> (
          Test_runner.assert_bool_eq ~msg:"has json.empty_object" true
            (Cst.has_attr_named "json.empty_object" td.td_attrs);
          Test_runner.assert_bool_eq ~msg:"not missing.attr" false
            (Cst.has_attr_named "missing.attr" td.td_attrs);
          match td.td_kind with
          | Cst.Record_type { fields = rf :: _; _ } ->
              let key_opt = Cst.extract_json_key_attr rf.rf_attrs in
              Test_runner.assert_equal ~eq:(Option.equal String.equal)
                ~pp:(Option.fold ~none:"None" ~some:Fun.id)
                ~msg:"extracted escaped json.key"
                (Some "$id\x22\x5c\x0a\x0d\x09\x5cz") key_opt;
              let non_str_attr =
                {
                  Cst.attr_open =
                    Token.make_synthetic Token.Lbracket_at "[@";
                  attr_payload =
                    [ Token.make_synthetic (Token.Lident "key") "key" ];
                  attr_close = Token.make_synthetic Token.Rbracket "]";
                }
              in
              let empty_attr =
                {
                  Cst.attr_open =
                    Token.make_synthetic Token.Lbracket_at "[@";
                  attr_payload = [];
                  attr_close = Token.make_synthetic Token.Rbracket "]";
                }
              in
              Test_runner.assert_bool_eq ~msg:"non-string key attr ignored" true
                (Option.is_none
                   (Cst.extract_json_key_attr [ empty_attr; non_str_attr ]))
          | Cst.Record_type { fields = []; _ } | Cst.Other_type _ ->
              Test_runner.fail "expected non-empty Record_type")
      | _ -> ())
    cst.items;
  (* Degenerate fallback syntax slices that still round-trip losslessly. *)
  let _ =
    assert_roundtrip "degenerate_fallbacks"
      "type = 1\x0aclass = 1\x0aclass c_no_sep x\x0alet ( + ) a b = a\x0aval ( + ) : int -> int\x0a[@unmatched_kind]\x0a"
  in
  (* Standalone type string parser. *)
  let te =
    Test_runner.assert_ok ~pp_err:Error.to_string ~msg:"parse_type_string"
      (Cst_parser.parse_type_string "(string option) list")
  in
  Test_runner.assert_string_eq ~msg:"type_expr roundtrip"
    "(string option) list"
    (Token.list_to_string (Cst.type_expr_tokens te));
  (* Parser error branches. *)
  let _ =
    Test_runner.assert_err
      ~pp_ok:(fun _ -> "cst")
      ~msg:"missing EOF token"
      (Cst_parser.parse_tokens [])
  in
  let _ =
    Test_runner.assert_err
      ~pp_ok:(fun _ -> "te")
      ~msg:"empty type string"
      (Cst_parser.parse_type_string "   ")
  in
  let bad_cst =
    [
      "type t = {";
      "let f = (1 + 2";
      "let a = [1; 2";
      "class c = object";
      "let f = (1 ]";
      "end";
    ]
  in
  List.iter
    (fun s ->
      let _ =
        Test_runner.assert_err ~pp_ok:Cst_printer.print
          ~msg:("must fail balance: " ^ s)
          (Cst_parser.parse s)
      in
      ())
    bad_cst

(** Property-based randomized round-trip test generating diverse trivia + UDT + codec files.
    @param () Unit argument.
    @return Unit. *)
let test_property_roundtrip () =
  let rng = Test_runner.make_rng 20261114 in
  for iter = 1 to 30 do
    let sp1 = Test_runner.rng_string rng ~alphabet:" \x09" ~len:3 in
    let sp2 = Test_runner.rng_string rng ~alphabet:" " ~len:4 in
    let nl = if iter mod 2 = 0 then "\x0a" else "\x0d\x0a" in
    let cbody = Test_runner.rng_string rng ~alphabet:"abcdef_123 " ~len:8 in
    let snippet =
      String.concat nl
        [
          sp1 ^ "(* rand " ^ cbody ^ " *)";
          "type r_" ^ Int.to_string iter ^ " = {";
          sp2 ^ "f1 : int; (* inline " ^ cbody ^ " *)";
          sp2 ^ "f2 : string option";
          "}";
          "let r_" ^ Int.to_string iter ^ "_to_json v = v";
          "";
        ]
    in
    let _ = assert_roundtrip ("prop_" ^ Int.to_string iter) snippet in
    ()
  done

(** Entrypoint for Lexer and CST tests. *)
let () =
  Test_runner.run_suite "lexer_cst"
    [
      Test_runner.test "trivia_and_token" test_trivia_and_token;
      Test_runner.test "lexer_exhaustive" test_lexer_exhaustive;
      Test_runner.test "cst_comprehensive" test_cst_comprehensive;
      Test_runner.test "property_roundtrip" test_property_roundtrip;
    ]
