(** Unit tests for [Naming] snake_case conversion, keyword escaping, and deduplication. *)

open Cdd_ocaml

(** Verifies snake_case normalization across camelCase, acronyms, symbols, digits, and empty keys.
    @param () Unit argument.
    @return Unit. *)
let test_snake_case () =
  Test_runner.assert_string_eq ~msg:"camelCase" "first_name"
    (Naming.to_snake_case "firstName");
  Test_runner.assert_string_eq ~msg:"PascalCase" "user_profile"
    (Naming.to_snake_case "UserProfile");
  Test_runner.assert_string_eq ~msg:"HTTP acronym" "http_response_code"
    (Naming.to_snake_case "HTTPResponseCode");
  Test_runner.assert_string_eq ~msg:"trailing acronym" "user_id"
    (Naming.to_snake_case "userID");
  Test_runner.assert_string_eq ~msg:"digit to upper" "oauth2_token"
    (Naming.to_snake_case "oauth2Token");
  Test_runner.assert_string_eq ~msg:"kebab and sep runs" "a_b_c"
    (Naming.to_snake_case "--A--B__c--");
  Test_runner.assert_string_eq ~msg:"dollar prefix" "dollar_schema"
    (Naming.to_snake_case "$schema");
  Test_runner.assert_string_eq ~msg:"at prefix" "at_context"
    (Naming.to_snake_case "@context");
  Test_runner.assert_string_eq ~msg:"leading digit" "f_123_abc"
    (Naming.to_snake_case "123_abc");
  Test_runner.assert_string_eq ~msg:"empty fallback" "field"
    (Naming.to_snake_case "___")

(** Verifies OCaml 5.5 keyword detection, identifier sanitization, module capitalization, and deduplication.
    @param () Unit argument.
    @return Unit. *)
let test_keywords_and_dedup () =
  Test_runner.assert_bool_eq ~msg:"effect is OCaml 5 keyword" true
    (Naming.is_ocaml_keyword "effect");
  Test_runner.assert_bool_eq ~msg:"external is keyword" true
    (Naming.is_ocaml_keyword "external");
  Test_runner.assert_bool_eq ~msg:"user is not keyword" false
    (Naming.is_ocaml_keyword "user");
  Test_runner.assert_string_eq ~msg:"escape type" "type_"
    (Naming.sanitize_ocaml_ident "type");
  Test_runner.assert_string_eq ~msg:"escape class" "class_"
    (Naming.sanitize_ocaml_ident "Class");
  Test_runner.assert_string_eq ~msg:"preserve normal" "user_name"
    (Naming.sanitize_ocaml_ident "userName");
  Test_runner.assert_string_eq ~msg:"module name" "User_account"
    (Naming.sanitize_module_name "userAccount");
  let deduped =
    Naming.deduplicate_field_names
      [ "userId"; "user_id"; "user-id"; "type"; "Type" ]
  in
  let expected =
    [
      ("user_id", "userId");
      ("user_id_2", "user_id");
      ("user_id_3", "user-id");
      ("type_", "type");
      ("type__2", "Type");
    ]
  in
  Test_runner.assert_equal
    ~eq:(List.equal (fun (a1, b1) (a2, b2) -> String.equal a1 a2 && String.equal b1 b2))
    ~pp:(fun xs ->
      String.concat ", "
        (List.map (fun (a, b) -> Printf.sprintf "(%s,%s)" a b) xs))
    ~msg:"deduplicate collisions" expected deduped

(** Entrypoint for [Naming] unit tests. *)
let () =
  Test_runner.run_suite "naming"
    [
      Test_runner.test "snake_case" test_snake_case;
      Test_runner.test "keywords_and_dedup" test_keywords_and_dedup;
    ]
