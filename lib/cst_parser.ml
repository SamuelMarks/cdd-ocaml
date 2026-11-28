(** Lossless full-fidelity OCaml 5.5 Concrete Syntax Tree parser. *)

open Result_syntax

(** Validates balanced brackets, parentheses, braces, and [struct]/[sig]/[object]/[begin]..[end] blocks.
    @param core_toks Tokens prior to [Token.Eof].
    @param eof_span Span of the [Token.Eof] token for unclosed-delimiter diagnostics.
    @return [Ok ()] when balanced or [Error Ocaml_parse_error]. *)
let validate_balanced core_toks eof_span =
  let rec loop ts stack =
    match ts with
    | [] -> (
        match stack with
        | [] -> Ok ()
        | (expected_close, _open_sp) :: _ ->
            Error
              (Error.make ~span:eof_span
                 (Error.Ocaml_parse_error
                    { expected = expected_close; found = "EOF" })))
    | tok :: rest -> (
        match tok.Token.kind with
        | Token.Lparen -> loop rest ((")", tok.span) :: stack)
        | Token.Lbrace -> loop rest (("}", tok.span) :: stack)
        | Token.Lbracket
        | Token.Lbracket_at
        | Token.Lbracket_atat
        | Token.Lbracket_atatat ->
            loop rest (("]", tok.span) :: stack)
        | Token.Kw_struct | Token.Kw_sig | Token.Kw_object | Token.Kw_begin ->
            loop rest (("end", tok.span) :: stack)
        | Token.Rparen -> check_close ")" tok rest stack
        | Token.Rbrace -> check_close "}" tok rest stack
        | Token.Rbracket -> check_close "]" tok rest stack
        | Token.Kw_end -> check_close "end" tok rest stack
        | _ -> loop rest stack)
  and check_close closer tok rest stack =
    match stack with
    | (exp, _) :: stack_rest when String.equal exp closer ->
        loop rest stack_rest
    | (exp, _) :: _ ->
        Error
          (Error.make ~span:tok.Token.span
             (Error.Ocaml_parse_error { expected = exp; found = tok.text }))
    | [] ->
        Error
          (Error.make ~span:tok.Token.span
             (Error.Ocaml_parse_error
                { expected = "top-level item"; found = tok.text }))
  in
  loop core_toks []

(** Checks whether a token kind is any opening square bracket or attribute opener.
    @param kind Token kind to inspect.
    @return [true] for [[], [[@], [[@@], or [[@@@]. *)
let is_any_open_bracket kind =
  match kind with
  | Token.Lbracket
  | Token.Lbracket_at
  | Token.Lbracket_atat
  | Token.Lbracket_atatat ->
      true
  | _ -> false

(** Computes updated [(paren_depth, block_depth)] after consuming [tok].
    @param p_d Current parenthesis/bracket/brace depth.
    @param b_d Current [struct]/[sig]/[object]/[begin]..[end] depth.
    @param tok Token consumed.
    @return Updated [(p_d', b_d')]. *)
let step_depths p_d b_d tok =
  if is_any_open_bracket tok.Token.kind then (p_d + 1, b_d)
  else
    match tok.Token.kind with
    | Token.Lparen | Token.Lbrace -> (p_d + 1, b_d)
    | Token.Rparen | Token.Rbrace | Token.Rbracket -> (p_d - 1, b_d)
    | Token.Kw_struct | Token.Kw_sig | Token.Kw_object | Token.Kw_begin ->
        (p_d, b_d + 1)
    | Token.Kw_end -> (p_d, b_d - 1)
    | _ -> (p_d, b_d)

(** Checks whether [tok] can terminate a complete top-level OCaml declaration.
    @param tok Most recent token in the current item.
    @return [true] when [tok] is an identifier, literal, or closing delimiter/block keyword. *)
let can_end_declaration tok =
  match tok.Token.kind with
  | Token.Lident _
  | Token.Uident _
  | Token.Int_lit _
  | Token.Float_lit _
  | Token.String_lit _
  | Token.Quoted_string_lit _
  | Token.Char_lit _
  | Token.Kw_true
  | Token.Kw_false
  | Token.Polymorphic_variant _
  | Token.Rparen
  | Token.Rbracket
  | Token.Rbrace
  | Token.Kw_end ->
      true
  | _ -> false

(** Checks whether [tok] can start a new top-level structure or signature item at depth 0.
    @param tok Candidate token.
    @return [true] for top-level declaration keywords and floating [[@@@...]] attributes. *)
let is_top_starter tok =
  match tok.Token.kind with
  | Token.Kw_type
  | Token.Kw_class
  | Token.Kw_let
  | Token.Kw_val
  | Token.Kw_module
  | Token.Kw_open
  | Token.Kw_include
  | Token.Kw_external
  | Token.Kw_exception
  | Token.Lbracket_atatat ->
      true
  | _ -> false

(** Splits a balanced core token list into raw non-empty top-level item slices.
    @param toks Balanced core tokens (excluding [Token.Eof]).
    @return Ordered list of non-empty token slices, one per structure/signature item. *)
let split_top_slices toks =
  let flush cur_rev acc =
    match List.rev cur_rev with [] -> acc | slice -> slice :: acc
  in
  let rec loop ts p_d b_d cur_rev acc =
    match ts with
    | [] -> List.rev (flush cur_rev acc)
    | ({ Token.kind = Token.Double_semicolon; _ } as dsemi) :: rest
      when p_d = 0 && b_d = 0 ->
        let acc1 = flush cur_rev acc in
        loop rest 0 0 [] ([ dsemi ] :: acc1)
    | tok :: rest -> (
        match cur_rev with
        | prev :: _
          when p_d = 0 && b_d = 0 && is_top_starter tok
               && can_end_declaration prev ->
            let acc1 = flush cur_rev acc in
            let p2, b2 = step_depths 0 0 tok in
            loop rest p2 b2 [ tok ] acc1
        | _ ->
            let p2, b2 = step_depths p_d b_d tok in
            loop rest p2 b2 (tok :: cur_rev) acc)
  in
  loop toks 0 0 [] []

(** Splits a non-empty token slice `(first, rest)` at depth 0 on tokens matching [pred]
    (when preceded by a token satisfying [can_end_declaration]).
    @param pred Predicate identifying group-continuation keywords (such as [and]).
    @param first Head token of the input slice.
    @param rest Remaining tokens of the input slice.
    @return Non-empty list of non-empty [(head_tok, tail_toks)] pairs. *)
let split_nonempty_group pred first rest =
  let p0, b0 = step_depths 0 0 first in
  let rec loop ts p_d b_d cur_head cur_tail_rev prev_tok acc =
    match ts with
    | [] -> List.rev ((cur_head, List.rev cur_tail_rev) :: acc)
    | tok :: rem
      when p_d = 0 && b_d = 0 && pred tok && can_end_declaration prev_tok ->
        let p2, b2 = step_depths 0 0 tok in
        loop rem p2 b2 tok [] tok
          ((cur_head, List.rev cur_tail_rev) :: acc)
    | tok :: rem ->
        let p2, b2 = step_depths p_d b_d tok in
        loop rem p2 b2 cur_head (tok :: cur_tail_rev) tok acc
  in
  loop rest p0 b0 first [] first []

(** Backward scan state used by [strip_trailing_attrs] over balanced token lists. *)
type attr_scan =
  | Attr_searching of int * Token.t list  (** Nesting depth and accumulated payload tokens. *)
  | Attr_matched of Token.t * Token.t list * Token.t list  (** Matched [(open_tok, payload, remaining_forward)]. *)
  | Attr_rejected  (** Closing bracket belonged to a non-matching bracket/attribute construct. *)

(** Checks whether [kind] is the item-level [[@] attribute opener.
    @param kind Token kind to inspect.
    @return [true] for [Token.Lbracket_at]. *)
let is_item_attr_open kind =
  match kind with Token.Lbracket_at -> true | _ -> false

(** Checks whether [kind] is the declaration-level [[@@] attribute opener.
    @param kind Token kind to inspect.
    @return [true] for [Token.Lbracket_atat]. *)
let is_decl_attr_open kind =
  match kind with Token.Lbracket_atat -> true | _ -> false

(** Collects trailing attributes matching [open_pred] (e.g., [[@@...]] or [[@...]]) from the end of a balanced token list.
    @param open_pred Predicate matching the opening attribute token kind.
    @param toks Balanced token list.
    @return Pair [(prefix_tokens, parsed_attributes)]. *)
let strip_trailing_attrs open_pred toks =
  let rec peel rev_ts attrs =
    match rev_ts with
    | ({ Token.kind = Token.Rbracket; _ } as rbr) :: rest_rev -> (
        let step st t =
          match st with
          | Attr_matched (op, pay, rem_fwd) ->
              Attr_matched (op, pay, t :: rem_fwd)
          | Attr_rejected -> Attr_rejected
          | Attr_searching (depth, payload) ->
              if is_any_open_bracket t.Token.kind then
                if depth = 0 then
                  if open_pred t.Token.kind then Attr_matched (t, payload, [])
                  else Attr_rejected
                else Attr_searching (depth - 1, t :: payload)
              else
                let d2 =
                  match t.Token.kind with
                  | Token.Rbracket -> depth + 1
                  | _ -> depth
                in
                Attr_searching (d2, t :: payload)
        in
        match List.fold_left step (Attr_searching (0, [])) rest_rev with
        | Attr_matched (open_tok, payload, rem_fwd) ->
            let attr =
              {
                Cst.attr_open = open_tok;
                attr_payload = payload;
                attr_close = rbr;
              }
            in
            peel (List.rev rem_fwd) (attr :: attrs)
        | _ -> (List.rev rev_ts, attrs))
    | _ -> (List.rev rev_ts, attrs)
  in
  peel (List.rev toks) []

(** Parses a balanced OCaml type expression token slice into a lossless [Cst.type_expr].
    @param ts Non-empty balanced token slice representing a type expression.
    @return Structured [Cst.type_expr] node whose [Cst.type_expr_tokens] equals [ts]. *)
let rec parse_type_tokens ts =
  let has_top_binary_type_op toks =
    let rec check rem p_d =
      match rem with
      | [] -> false
      | t :: r ->
          let is_bin =
            p_d = 0
            &&
            match t.Token.kind with
            | Token.Arrow | Token.Star -> true
            | _ -> false
          in
          if is_bin then true
          else
            let p2, _ = step_depths p_d 0 t in
            check r p2
    in
    check toks 0
  in
  match ts with
  | [ ({ Token.kind = Token.Lident "bool"; _ } as t) ] -> Cst.Te_bool t
  | [ ({ Token.kind = Token.Lident "int"; _ } as t) ] -> Cst.Te_int t
  | [ ({ Token.kind = Token.Lident "float"; _ } as t) ] -> Cst.Te_float t
  | [ ({ Token.kind = Token.Lident "string"; _ } as t) ] -> Cst.Te_string t
  | [ ({ Token.kind = Token.Lident "unit"; _ } as t) ] -> Cst.Te_unit t
  | [ { Token.kind = Token.Lident "json"; _ } ]
  | [
      { Token.kind = Token.Uident ("Json" | "Json_runtime"); _ };
      { Token.kind = Token.Dot; _ };
      { Token.kind = Token.Lident ("t" | "json"); _ };
    ]
  | [
      { Token.kind = Token.Uident "Cdd_ocaml"; _ };
      { Token.kind = Token.Dot; _ };
      { Token.kind = Token.Uident "Json"; _ };
      { Token.kind = Token.Dot; _ };
      { Token.kind = Token.Lident "t"; _ };
    ] ->
      Cst.Te_json ts
  | [ ({ Token.kind = Token.Lident name; _ } as t) ] -> Cst.Te_ref ([ t ], name)
  | [
      { Token.kind = Token.Uident _; _ };
      { Token.kind = Token.Dot; _ };
      { Token.kind = Token.Lident name; _ };
    ] ->
      Cst.Te_ref (ts, name)
  | _ -> (
      match List.rev ts with
      | ({ Token.kind = Token.Lident "option"; _ } as opt_kw)
        :: (_ :: _ as rev_init)
        when not (has_top_binary_type_op ts) ->
          let init = List.rev rev_init in
          Cst.Te_option { inner = parse_type_tokens init; option_kw = opt_kw }
      | ({ Token.kind = Token.Lident "list"; _ } as list_kw)
        :: (_ :: _ as rev_init)
        when not (has_top_binary_type_op ts) ->
          let init = List.rev rev_init in
          Cst.Te_list { inner = parse_type_tokens init; list_kw }
      | ({ Token.kind = Token.Rparen; _ } as rparen) :: rev_rest -> (
          match ts with
          | ({ Token.kind = Token.Lparen; _ } as lparen) :: _ ->
              let inner_len = List.length rev_rest - 1 in
              let inner_ts =
                List.filteri (fun idx _ -> idx > 0 && idx <= inner_len) ts
              in
              let _, closed_early =
                List.fold_left
                  (fun (d, early) t ->
                    let d2, _ = step_depths d 0 t in
                    (d2, early || d2 = 0))
                  (1, false) inner_ts
              in
              if
                (not closed_early)
                && not (List.is_empty inner_ts)
                && not (has_top_binary_type_op inner_ts)
              then
                Cst.Te_paren
                  { lparen; inner = parse_type_tokens inner_ts; rparen }
              else Cst.Te_raw ts
          | _ -> Cst.Te_raw ts)
      | _ -> Cst.Te_raw ts)

(** Attempts to parse the interior tokens of [{ ... }] as a list of [Cst.record_field] nodes.
    @param inner_toks Balanced tokens strictly between [{] and [}].
    @return [Some fields] when valid record fields, or [None] to fall back to [Other_type]. *)
let parse_record_fields inner_toks =
  let rec split_semis ts p_d b_d cur acc =
    match ts with
    | [] ->
        let last = List.rev cur in
        List.rev (if List.is_empty last then acc else (last, None) :: acc)
    | ({ Token.kind = Token.Semicolon; _ } as semi) :: rest
      when p_d = 0 && b_d = 0 ->
        split_semis rest 0 0 [] ((List.rev cur, Some semi) :: acc)
    | t :: rest ->
        let p2, b2 = step_depths p_d b_d t in
        split_semis rest p2 b2 (t :: cur) acc
  in
  let raw_entries = split_semis inner_toks 0 0 [] [] in
  let parse_one (ftoks, semi_opt) =
    let core_ftoks, rf_attrs =
      strip_trailing_attrs is_item_attr_open ftoks
    in
    let rf_mutable, after_mut =
      match core_ftoks with
      | ({ Token.kind = Token.Kw_mutable; _ } as m) :: r -> (Some m, r)
      | r -> (None, r)
    in
    match after_mut with
    | ({ Token.kind = Token.Lident _; _ } as rf_name)
      :: ({ Token.kind = Token.Colon; _ } as rf_colon)
      :: (_ :: _ as type_ts) ->
        Some
          {
            Cst.rf_mutable;
            rf_name;
            rf_colon;
            rf_type = parse_type_tokens type_ts;
            rf_attrs;
            rf_semi = semi_opt;
          }
    | _ -> None
  in
  let rec collect entries acc =
    match entries with
    | [] -> Some (List.rev acc)
    | e :: rest -> (
        match parse_one e with
        | Some rf -> collect rest (rf :: acc)
        | None -> None)
  in
  collect raw_entries []

(** Attempts to parse a single non-empty [type] or [and] segment into a [Cst.type_decl].
    @param lead_kw Leading [type] or [and] token.
    @param after_lead Remaining tokens of the segment.
    @return [Some type_decl] when structured, else [None]. *)
let parse_single_type_decl lead_kw after_lead =
  let core, td_attrs = strip_trailing_attrs is_decl_attr_open after_lead in
  let td_nonrec, after_nonrec =
    match core with
    | ({ Token.kind = Token.Kw_nonrec; _ } as nr) :: r -> (Some nr, r)
    | r -> (None, r)
  in
  let before_eq, eq_opt, rhs_toks =
    let rec find_eq ts p_d b_d bef =
      match ts with
      | [] -> (List.rev bef, None, [])
      | ({ Token.kind = Token.Equal; _ } as eq) :: r when p_d = 0 && b_d = 0 ->
          (List.rev bef, Some eq, r)
      | t :: r ->
          let p2, b2 = step_depths p_d b_d t in
          find_eq r p2 b2 (t :: bef)
    in
    find_eq after_nonrec 0 0 []
  in
  match List.rev before_eq with
  | ({ Token.kind = Token.Lident _; _ } as td_name) :: rev_params ->
      let td_params = List.rev rev_params in
      let td_kind =
        match (eq_opt, rhs_toks) with
        | Some _, ({ Token.kind = Token.Lbrace; _ } as lbrace) :: rest_rhs -> (
            match List.rev rest_rhs with
            | ({ Token.kind = Token.Rbrace; _ } as rbrace) :: rev_inner -> (
                let inner = List.rev rev_inner in
                match parse_record_fields inner with
                | Some fields -> Cst.Record_type { lbrace; fields; rbrace }
                | None -> Cst.Other_type rhs_toks)
            | _ -> Cst.Other_type rhs_toks)
        | _ -> Cst.Other_type rhs_toks
      in
      Some
        {
          Cst.td_lead_kw = lead_kw;
          td_nonrec;
          td_params;
          td_name;
          td_eq = eq_opt;
          td_kind;
          td_attrs;
        }
  | _ -> None

(** Consumes a balanced parenthesized token group starting right after [first_lparen].
    @param first_lparen Opening [(] token.
    @param rest Remaining balanced tokens.
    @return Pair [(paren_group_tokens, remaining_tokens)]. *)
let collect_paren_group first_lparen rest =
  let _, grp_rev, rem_rev =
    List.fold_left
      (fun (depth, g_acc, r_acc) t ->
        if depth = 0 then (0, g_acc, t :: r_acc)
        else
          let d2, _ = step_depths depth 0 t in
          (d2, t :: g_acc, r_acc))
      (1, [ first_lparen ], [])
      rest
  in
  (List.rev grp_rev, List.rev rem_rev)

(** Groups constructor parameter tokens before [=] or [:] on a [class] header into [Cst.class_param list].
    @param toks Parameter tokens strictly between class name and [=]/[:].
    @return Ordered list of [Cst.class_param] items preserving every token. *)
let parse_class_params toks =
  let rec loop ts acc =
    match ts with
    | [] -> List.rev acc
    | ({ Token.kind = Token.Label lbl | Token.Opt_label lbl; _ } as ltok)
      :: ({ Token.kind = Token.Lparen; _ } as lp)
      :: rest ->
        let grp, rem = collect_paren_group lp rest in
        loop rem ({ Cst.cp_label = Some lbl; cp_tokens = ltok :: grp } :: acc)
    | ({ Token.kind = Token.Label lbl | Token.Opt_label lbl; _ } as ltok)
      :: arg_tok :: rest ->
        loop rest
          ({ Cst.cp_label = Some lbl; cp_tokens = [ ltok; arg_tok ] } :: acc)
    | ({ Token.kind = Token.Tilde | Token.Question; _ } as sigil)
      :: ({ Token.kind = Token.Lparen; _ } as lp)
      :: rest ->
        let grp, rem = collect_paren_group lp rest in
        let lbl_opt =
          match grp with
          | _ :: { Token.kind = Token.Lident n; _ } :: _ -> Some n
          | _ -> None
        in
        loop rem ({ Cst.cp_label = lbl_opt; cp_tokens = sigil :: grp } :: acc)
    | ({ Token.kind = Token.Tilde | Token.Question; _ } as sigil)
      :: ({ Token.kind = Token.Lident n; _ } as id_tok)
      :: rest ->
        loop rest
          ({ Cst.cp_label = Some n; cp_tokens = [ sigil; id_tok ] } :: acc)
    | ({ Token.kind = Token.Lparen; _ } as lp) :: rest ->
        let grp, rem = collect_paren_group lp rest in
        loop rem ({ Cst.cp_label = None; cp_tokens = grp } :: acc)
    | single :: rest ->
        loop rest ({ Cst.cp_label = None; cp_tokens = [ single ] } :: acc)
  in
  loop toks []

(** Parses the interior of an [object ... end] block into [Cst.class_field list].
    @param body_toks Balanced tokens strictly between [object [self]] and [end].
    @return Ordered list of lossless [Cst.class_field] nodes. *)
let parse_class_fields body_toks =
  let is_cf_starter tok =
    match tok.Token.kind with
    | Token.Kw_val
    | Token.Kw_method
    | Token.Kw_inherit
    | Token.Kw_initializer
    | Token.Kw_other "constraint" ->
        true
    | _ -> false
  in
  let slices =
    match body_toks with
    | [] -> []
    | first :: rest ->
        List.map
          (fun (h, tl) -> h :: tl)
          (split_nonempty_group is_cf_starter first rest)
  in
  let parse_cf slice =
    match slice with
    | ({ Token.kind = Token.Kw_val; _ } as val_kw) :: rest -> (
        let core, val_attrs = strip_trailing_attrs is_item_attr_open rest in
        let mutable_kw, after_mut =
          match core with
          | ({ Token.kind = Token.Kw_mutable; _ } as m) :: r -> (Some m, r)
          | r -> (None, r)
        in
        match after_mut with
        | ({ Token.kind = Token.Lident _; _ } as val_name) :: rem ->
            let before_eq, val_rhs =
              let rec split_eq ts p_d b_d bef =
                match ts with
                | [] -> (List.rev bef, None)
                | ({ Token.kind = Token.Equal; _ } as eq) :: r
                  when p_d = 0 && b_d = 0 ->
                    (List.rev bef, Some (eq, r))
                | t :: r ->
                    let p2, b2 = step_depths p_d b_d t in
                    split_eq r p2 b2 (t :: bef)
              in
              split_eq rem 0 0 []
            in
            let colon_ok, val_colon_type =
              match before_eq with
              | [] -> (true, None)
              | ({ Token.kind = Token.Colon; _ } as col) :: (_ :: _ as tts) ->
                  (true, Some (col, parse_type_tokens tts))
              | _ -> (false, None)
            in
            if colon_ok then
              Cst.Cf_val
                {
                  val_kw;
                  mutable_kw;
                  val_name;
                  val_colon_type;
                  val_rhs;
                  val_attrs;
                }
            else Cst.Cf_other slice
        | _ -> Cst.Cf_other slice)
    | ({ Token.kind = Token.Kw_method; _ } as method_kw) :: rest -> (
        let core, method_attrs = strip_trailing_attrs is_item_attr_open rest in
        let private_kw, after_priv =
          match core with
          | ({ Token.kind = Token.Kw_private; _ } as p) :: r -> (Some p, r)
          | r -> (None, r)
        in
        match after_priv with
        | ({ Token.kind = Token.Lident _; _ } as method_name) :: rem ->
            let before_eq, method_rhs =
              let rec split_eq ts p_d b_d bef =
                match ts with
                | [] -> (List.rev bef, None)
                | ({ Token.kind = Token.Equal; _ } as eq) :: r
                  when p_d = 0 && b_d = 0 ->
                    (List.rev bef, Some (eq, r))
                | t :: r ->
                    let p2, b2 = step_depths p_d b_d t in
                    split_eq r p2 b2 (t :: bef)
              in
              split_eq rem 0 0 []
            in
            let method_params, method_colon_type =
              let rec find_top_colon ts p_d b_d p_acc =
                match ts with
                | [] -> (List.rev p_acc, None)
                | ({ Token.kind = Token.Colon; _ } as col) :: (_ :: _ as tts)
                  when p_d = 0 && b_d = 0 ->
                    (List.rev p_acc, Some (col, parse_type_tokens tts))
                | t :: r ->
                    let p2, b2 = step_depths p_d b_d t in
                    find_top_colon r p2 b2 (t :: p_acc)
              in
              find_top_colon before_eq 0 0 []
            in
            Cst.Cf_method
              {
                method_kw;
                private_kw;
                method_name;
                method_params;
                method_colon_type;
                method_rhs;
                method_attrs;
              }
        | _ -> Cst.Cf_other slice)
    | _ -> Cst.Cf_other slice
  in
  List.map parse_cf slices

(** Attempts to parse a single non-empty [class] or [and] segment into a [Cst.class_decl].
    @param lead_kw Leading [class] or [and] token.
    @param after_lead Remaining tokens of the segment.
    @return [Some class_decl] when it contains an [object ... end] body, else [None]. *)
let parse_single_class_decl lead_kw after_lead =
  let core, cd_attrs = strip_trailing_attrs is_decl_attr_open after_lead in
  let cd_virtual, after_virt =
    match core with
    | ({ Token.kind = Token.Kw_virtual; _ } as v) :: r -> (Some v, r)
    | r -> (None, r)
  in
  match after_virt with
  | ({ Token.kind = Token.Lident _; _ } as cd_name) :: after_name -> (
      let rec find_sep ts p_d b_d p_acc =
        match ts with
        | [] -> None
        | ({ Token.kind = Token.Equal | Token.Colon; _ } as sep) :: r
          when p_d = 0 && b_d = 0 ->
            Some (List.rev p_acc, sep, r)
        | t :: r ->
            let p2, b2 = step_depths p_d b_d t in
            find_sep r p2 b2 (t :: p_acc)
      in
      match find_sep after_name 0 0 [] with
      | None -> None
      | Some (param_ts, cd_sep, rhs_ts) -> (
          let rec find_obj ts p_d b_d pre_acc =
            match ts with
            | [] -> None
            | ({ Token.kind = Token.Kw_object; _ } as obj_kw) :: r
              when p_d = 0 && b_d = 0 ->
                Some (List.rev pre_acc, obj_kw, r)
            | t :: r ->
                let p2, b2 = step_depths p_d b_d t in
                find_obj r p2 b2 (t :: pre_acc)
          in
          match find_obj rhs_ts 0 0 [] with
          | None -> None
          | Some (cd_pre_object, cd_object_kw, after_obj) -> (
              match List.rev after_obj with
              | ({ Token.kind = Token.Kw_end; _ } as cd_end_kw) :: rev_mid ->
                  let mid = List.rev rev_mid in
                  let cd_self_pat, body_toks =
                    match mid with
                    | ({ Token.kind = Token.Lparen; _ } as lp) :: rest_mid ->
                        collect_paren_group lp rest_mid
                    | _ -> ([], mid)
                  in
                  Some
                    {
                      Cst.cd_lead_kw = lead_kw;
                      cd_virtual;
                      cd_name;
                      cd_params = parse_class_params param_ts;
                      cd_sep;
                      cd_pre_object;
                      cd_object_kw;
                      cd_self_pat;
                      cd_fields = parse_class_fields body_toks;
                      cd_end_kw;
                      cd_attrs;
                    }
              | _ -> None)))
  | _ -> None

(** Attempts to parse a [let ... and ...] or [val ...] slice into a [Cst.codec_binding list].
    @param lead_tok Leading [let] or [val] token.
    @param rest_slice Remaining balanced tokens of the item.
    @return [Some bindings] when every binding in the group is a recognized codec function, else [None]. *)
let try_parse_codec_group lead_tok rest_slice =
  match lead_tok.Token.kind with
  | Token.Kw_val -> (
      match rest_slice with
      | ({ Token.kind = Token.Lident fname; _ } as name_tok)
        :: (_ :: _ as body_tokens) -> (
          match Cst.classify_codec_ident fname with
          | Some (udt_name, role) ->
              Some
                [
                  {
                    Cst.cb_udt_name = udt_name;
                    cb_role = role;
                    cb_is_sig = true;
                    cb_lead_kw = lead_tok;
                    cb_rec_kw = None;
                    cb_name_tok = name_tok;
                    cb_body_tokens = body_tokens;
                  };
                ]
          | None -> None)
      | _ -> None)
  | _ ->
      let parts =
        split_nonempty_group
          (fun t -> match t.Token.kind with Token.Kw_and -> true | _ -> false)
          lead_tok rest_slice
      in
      let parse_one (lkw, after_kw) =
        let rec_kw, after_rec =
          match after_kw with
          | ({ Token.kind = Token.Kw_rec; _ } as rk) :: r -> (Some rk, r)
          | r -> (None, r)
        in
        match after_rec with
        | ({ Token.kind = Token.Lident fname; _ } as name_tok)
          :: (_ :: _ as body_tokens) -> (
            match Cst.classify_codec_ident fname with
            | Some (udt_name, role) ->
                Some
                  {
                    Cst.cb_udt_name = udt_name;
                    cb_role = role;
                    cb_is_sig = false;
                    cb_lead_kw = lkw;
                    cb_rec_kw = rec_kw;
                    cb_name_tok = name_tok;
                    cb_body_tokens = body_tokens;
                  }
            | None -> None)
        | _ -> None
      in
      let rec all_ok rem acc =
        match rem with
        | [] -> Some (List.rev acc)
        | s :: r -> (
            match parse_one s with
            | Some cb -> all_ok r (cb :: acc)
            | None -> None)
      in
      all_ok parts []

(** Recursively converts balanced item slices into structured [Cst.structure_item] nodes.
    @param slices Top-level or submodule-level balanced token slices.
    @return Ordered list of [Cst.structure_item] nodes. *)
let rec parse_slices slices = List.map parse_single_slice slices

(** Converts a single balanced item token slice into a [Cst.structure_item].
    @param slice Non-empty balanced token slice.
    @return Structured [Cst.structure_item] preserving 100% of [slice] tokens. *)
and parse_single_slice slice =
  match slice with
  | ({ Token.kind = Token.Kw_type; _ } as first_kw) :: rest_slice -> (
      let segs =
        split_nonempty_group
          (fun t -> match t.Token.kind with Token.Kw_and -> true | _ -> false)
          first_kw rest_slice
      in
      let rec all_types rem acc =
        match rem with
        | [] -> Some (List.rev acc)
        | (lead_kw, after_lead) :: r -> (
            match parse_single_type_decl lead_kw after_lead with
            | Some td -> all_types r (td :: acc)
            | None -> None)
      in
      match all_types segs [] with
      | Some tds -> Cst.Type_decl_group tds
      | None -> Cst.Raw_structure_item slice)
  | { Token.kind = Token.Kw_class; _ }
    :: { Token.kind = Token.Kw_type; _ }
    :: _ ->
      Cst.Raw_structure_item slice
  | ({ Token.kind = Token.Kw_class; _ } as first_kw) :: rest_slice -> (
      let segs =
        split_nonempty_group
          (fun t -> match t.Token.kind with Token.Kw_and -> true | _ -> false)
          first_kw rest_slice
      in
      let rec all_classes rem acc =
        match rem with
        | [] -> Some (List.rev acc)
        | (lead_kw, after_lead) :: r -> (
            match parse_single_class_decl lead_kw after_lead with
            | Some cd -> all_classes r (cd :: acc)
            | None -> None)
      in
      match all_classes segs [] with
      | Some cds -> Cst.Class_decl_group cds
      | None -> Cst.Raw_structure_item slice)
  | ({ Token.kind = Token.Kw_let | Token.Kw_val; _ } as lead_tok) :: rest_slice
    -> (
      match try_parse_codec_group lead_tok rest_slice with
      | Some cbs -> Cst.Codec_decl_group cbs
      | None -> Cst.Raw_structure_item slice)
  | ({ Token.kind = Token.Kw_module; _ } as mod_kw)
    :: ({ Token.kind = Token.Uident _; _ } as mod_name)
    :: rest -> (
      let rec find_struct_or_sig ts p_d b_d hdr_acc =
        match ts with
        | [] -> None
        | ({ Token.kind = Token.Kw_struct | Token.Kw_sig; _ } as open_kw) :: r
          when p_d = 0 && b_d = 0 ->
            Some (List.rev hdr_acc, open_kw, r)
        | t :: r ->
            let p2, b2 = step_depths p_d b_d t in
            find_struct_or_sig r p2 b2 (t :: hdr_acc)
      in
      match find_struct_or_sig rest 0 0 [] with
      | None -> Cst.Raw_structure_item slice
      | Some (mod_header_tokens, mod_open_kw, after_open) ->
          let _, _, matched_end, body_rev, tail_rev =
            List.fold_left
              (fun (p_d, b_d, found_end, b_acc, tl_acc) t ->
                match found_end with
                | Some _ -> (p_d, b_d, found_end, b_acc, t :: tl_acc)
                | None -> (
                    match t.Token.kind with
                    | Token.Kw_end when p_d = 0 && b_d = 0 ->
                        (0, 0, Some t, b_acc, [])
                    | _ ->
                        let p2, b2 = step_depths p_d b_d t in
                        (p2, b2, None, t :: b_acc, [])))
              (0, 0, None, [], []) after_open
          in
          let mod_end_kw = Option.value ~default:mod_open_kw matched_end in
          let inner_slices = split_top_slices (List.rev body_rev) in
          Cst.Module_decl
            {
              mod_kw;
              mod_name;
              mod_header_tokens;
              mod_open_kw;
              mod_items = parse_slices inner_slices;
              mod_end_kw;
              mod_tail_tokens = List.rev tail_rev;
            })
  | _ -> Cst.Raw_structure_item slice

(** Parses a pre-tokenized OCaml 5.5 token stream (ending with [Token.Eof]) into a [Cst.source_file].
    @param tokens Lossless token list produced by [Lexer.tokenize].
    @return [Ok source_file] or [Error Ocaml_parse_error] on unbalanced delimiters/blocks. *)
let parse_tokens tokens =
  match List.rev tokens with
  | ({ Token.kind = Token.Eof; _ } as eof) :: rev_core ->
      let core = List.rev rev_core in
      let+ () = validate_balanced core eof.span in
      let slices = split_top_slices core in
      { Cst.items = parse_slices slices; eof }
  | _ ->
      Error
        (Error.make
           (Error.Ocaml_parse_error
              { expected = "EOF sentinel token"; found = "missing EOF" }))

(** Lexes and parses an OCaml 5.5 implementation or interface string into a lossless [Cst.source_file].
    @param source_name Optional stream label for [Span.t] diagnostics (defaults to ["<ocaml>"]).
    @param input Full raw OCaml source string.
    @return [Ok source_file] (satisfying [Cst_printer.print sf = input]) or [Error err]. *)
let parse ?(source_name = "<ocaml>") input =
  let* tokens = Lexer.tokenize ~source_name input in
  parse_tokens tokens

(** Parses a standalone OCaml type expression string into a [Cst.type_expr] node.
    @param input OCaml type syntax snippet (e.g., ["int option list"]).
    @return [Ok type_expr] or [Error err]. *)
let parse_type_string input =
  let* tokens = Lexer.tokenize ~source_name:"<type>" input in
  match List.rev tokens with
  | ({ Token.kind = Token.Eof; _ } as eof) :: (_ :: _ as rev_core) ->
      let core = List.rev rev_core in
      let+ () = validate_balanced core eof.span in
      parse_type_tokens core
  | _ ->
      Error
        (Error.make
           (Error.Ocaml_parse_error
              { expected = "OCaml type expression"; found = "empty input" }))
