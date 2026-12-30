(** Shared REPL evaluation core (no terminal I/O). *)

open Lex
open Parser.ExprOrDefnParser
open Parser.ProgramParser
open Condense
open C_to_string
open Cexpr
open Module_expand
open Import_resolve
module TC = Typecheck

open Ceval

(** Prelude [defn list] and [List.length (condense_program prelude)] after a
    successful [merge_prelude]. User chunks are condensed as [prelude @ user] so
    [impl] sees [trait] from the prelude, then we drop the prelude prefix. *)
let prelude_defns_for_condense : Expr.defn list option ref = ref None

let prelude_condensed_defn_count : int ref = ref 0

let user_defns_for_condense : Expr.defn list ref = ref []
let user_condensed_defn_count : int ref = ref 0

let clear_prelude_condense_cache () =
  prelude_defns_for_condense := None;
  prelude_condensed_defn_count := 0;
  user_defns_for_condense := [];
  user_condensed_defn_count := 0

let list_drop n xs =
  let rec go n xs =
    if n <= 0 then xs else match xs with [] -> [] | _ :: t -> go (n - 1) t
  in
  go n xs

let condense_user_defns (user_defns : Expr.defn list) : c_defn list =
  let prelude =
    match !prelude_defns_for_condense with None -> [] | Some prel -> prel
  in
  let all = condense_program ~prelude:(List.length prelude) (prelude @ !user_defns_for_condense @ user_defns) in
  let prefix_count =
    !prelude_condensed_defn_count + !user_condensed_defn_count
  in
  list_drop prefix_count all

let remember_user_defns_for_condense (defs : Expr.defn list)
    (condensed : c_defn list) : unit =
  if defs <> [] then (
    user_defns_for_condense := !user_defns_for_condense @ defs;
    user_condensed_defn_count :=
      !user_condensed_defn_count + List.length condensed)

let is_internal_repl_binding name =
  String.starts_with ~prefix:"__forge_dict_" name
  || String.starts_with ~prefix:"__dict_" name

let filter_repl_bindings bindings =
  List.filter (fun (name, _) -> not (is_internal_repl_binding name)) bindings

(** A type error, as the user sees it. *)
let type_error_text (e : TC.type_error) : string =
  Diag.clean_type_error (TC.string_of_type_check_error e)

let process_condensed_defns ?after_step (static_env : static_env)
    (dynamic_env : env) (type_env : TC.type_env) (c_defns : c_defn list) :
    (static_env * env * TC.type_env * static_env * env * TC.type_env) TC.type_check_result
    =
  let rec go se te de acc_s acc_d acc_te = function
    | [] -> TC.Ok (se, de, te, acc_s, acc_d, acc_te)
    | cd :: rest -> (
        try
          Env_index.extend se;
          match TC.generate_defn se te cd with
          | TC.Error e -> TC.Error e
          | TC.Ok (nb, nte, _) ->
              let cd =
                TC.elaborate_defn ~rewrite_constrained_calls:true (nb @ se)
                  (nte @ te) cd
              in
              (match eval_defn cd de with
              | Error e ->
                  TC.Error
                    (TC.OtherError ("Evaluation failed: " ^ string_of_eval_error e))
              | Ok nd ->
                  let de' = nd @ de in
                  (match after_step with Some f -> f nb de' | None -> ());
                  go (nb @ se) (nte @ te) de' (acc_s @ nb) (acc_d @ nd)
                    (acc_te @ nte) rest)
        with
        | TC.TypeFailure -> TC.Error (TC.OtherError "Type inference failed")
        | Failure msg -> TC.Error (TC.OtherError msg)
        | e -> TC.Error (TC.OtherError (Printexc.to_string e)))
  in
  go static_env type_env dynamic_env [] [] [] c_defns

let merge_prelude (static_env : static_env) (dynamic_env : env) (type_env : TC.type_env) :
    (static_env * env * TC.type_env, string) result =
  let pre = Prelude.contents () in
  if String.trim pre = "" then (
    clear_prelude_condense_cache ();
    Ok (static_env, dynamic_env, type_env))
  else
    let input = pre |> String.to_seq |> List.of_seq in
    let tokens = Lex.lex input |> List.map (fun t -> t.token_type) in
    match Parser.ParserUtils.with_memory (fun () -> program_parser tokens) with
    | Some (program, []) ->
        if program = [] then (
          clear_prelude_condense_cache ();
          Ok (static_env, dynamic_env, type_env))
        else
          (try
             let c_defns = condense_program ~prelude:(List.length program) program in
             prelude_defns_for_condense := Some program;
             prelude_condensed_defn_count := List.length c_defns;
             match process_condensed_defns static_env dynamic_env type_env c_defns with
             | TC.Ok (se, de, te, _, _, _) -> Ok (se, de, te)
             | TC.Error e ->
                 clear_prelude_condense_cache ();
                 Error ("Prelude: " ^ TC.string_of_type_check_error e)
           with
          | Failure msg ->
              clear_prelude_condense_cache ();
              Error ("Prelude: " ^ msg)
          | TC.TypeFailure ->
              clear_prelude_condense_cache ();
              Error "Prelude: type inference failed"
          | e ->
              clear_prelude_condense_cache ();
              Error ("Prelude: " ^ Printexc.to_string e))
    | Some (_, rem) ->
        clear_prelude_condense_cache ();
        Error
          (Printf.sprintf "Prelude: %d token(s) left after parse" (List.length rem))
    | None ->
        clear_prelude_condense_cache ();
        Error "Prelude: parse failed"

type eval_outcome =
  | Ev_error of string
  | Ev_expr of { typ : string; value : string }
  | Ev_defs of { bindings : (string * string * string) list }
      (** (name, value string, type string) *)

let eval_user_input (static_env : static_env) (dynamic_env : env) (type_env : TC.type_env)
    (source : string) : eval_outcome * static_env * env * TC.type_env =
  let input = source |> String.to_seq |> List.of_seq in
  let tokens = lex input |> List.map (fun t -> t.token_type) in

  let collect_bindings new_static new_dynamic =
    filter_repl_bindings new_static
    |> List.map (fun (name, typ) ->
           let value = List.assoc name new_dynamic in
           (name, string_of_value value, string_of_c_type typ))
  in

  let fail msg = (Ev_error msg, static_env, dynamic_env, type_env) in
  try
    match Parser.ParserUtils.with_memory (fun () -> program_parser tokens) with
    | Some (program, []) when program <> [] ->
        let program =
          try resolve_program ~base_dir:(Sys.getcwd ()) program
          with Failure msg -> failwith msg
        in
        let c_defns = condense_user_defns program in
        (match process_condensed_defns static_env dynamic_env type_env c_defns with
        | TC.Error e -> fail (type_error_text e)
        | TC.Ok (se, de, te, new_s, new_d, _new_te) ->
            remember_user_defns_for_condense program c_defns;
            let bindings = collect_bindings new_s new_d in
            (Ev_defs { bindings }, se, de, te))
    | _ -> (
        match Parser.ParserUtils.with_memory (fun () -> expr_or_defn_parser tokens) with
        | None -> fail "Parsing failed"
        | Some (_, (tok :: _)) ->
            fail ("Parsing failed: syntax error near `" ^ Lex.source_of_token_type tok ^ "`")
        | Some (Expr expr, []) -> (
            let prelude =
              match !prelude_defns_for_condense with
              | None -> []
              | Some prel -> prel
            in
            let expr = expand_expr_in_context ~prelude ~user:!user_defns_for_condense expr in
            let c_expr = condense_expr expr in
            match TC.type_of_c_expr static_env type_env c_expr with
            | TC.Error e -> fail (type_error_text e)
            | TC.Ok t ->
                let c_expr =
                  TC.elaborate_expr ~rewrite_constrained_calls:true static_env
                    type_env c_expr
                in
                (match eval_c_expr c_expr dynamic_env with
                | Ok value ->
                    ( Ev_expr
                        { typ = string_of_c_type t; value = string_of_value value },
                      static_env,
                      dynamic_env,
                      type_env )
                | Error e -> fail (string_of_eval_error e)))
        | Some (Definition defn, []) -> (
            let defs =
              try resolve_program ~base_dir:(Sys.getcwd ()) [ defn ]
              with Failure msg -> failwith msg
            in
            let c_defns = condense_user_defns defs in
            match process_condensed_defns static_env dynamic_env type_env c_defns with
            | TC.Error e -> fail (type_error_text e)
            | TC.Ok (se, de, te, new_s, new_d, _new_te) ->
                remember_user_defns_for_condense defs c_defns;
                let bindings = collect_bindings new_s new_d in
                (Ev_defs { bindings }, se, de, te)))
  with
  | Failure msg -> fail msg
  | TC.TypeFailure -> fail "Type inference failed"
  | e -> fail (Printexc.to_string e)
