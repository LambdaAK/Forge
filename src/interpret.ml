(** Run a [.forge] file (with the standard prelude).

    Errors are reported on stderr as [error: <message>] and exit with status
    1; the program's own output stays on stdout. *)

let interpret (filename : string) =
  let fr = Compile_pipeline.front_end filename in
  let static_env = Build_env.build_full_static_env () in
  let dynamic_env = Ceval.initial_env () |> Ceval.unwrap_eval_result in
  let type_env : Typecheck.type_env = [] in
  (* The whole program is type-checked (and elaborated) before any of it
     runs, as in the native compiler. *)
  let _, _, _, elaborated =
    List.fold_left
      (fun (static_env, type_env, ctor_env, acc) defn ->
        match
          Exhaustiveness.generate_defn_checked ~warn:Diag.warn static_env type_env ctor_env defn
        with
        | Typecheck.Ok (new_bindings, new_type_env, new_ctor_env) ->
            let defn =
              Typecheck.elaborate_defn ~rewrite_constrained_calls:true
                (new_bindings @ static_env) (new_type_env @ type_env) defn
            in
            (new_bindings @ static_env, new_type_env @ type_env, new_ctor_env @ ctor_env, defn :: acc)
        | Typecheck.Error e -> Diag.die (Compile_pipeline.defn_type_error fr defn e))
      (static_env, type_env, [], [])
      fr.condensed
  in
  (* Index the environment every few definitions (see [Ceval.index_env]). *)
  ignore
    (List.fold_left
       (fun (dynamic_env, n) defn ->
         match Ceval.eval_defn defn dynamic_env with
         | exception Stack_overflow -> Diag.die Diag.runtime_stack_overflow
         | Ceval.Ok bindings ->
             let env = bindings @ dynamic_env in
             ((if n mod 16 = 15 then Ceval.index_env env else env), n + 1)
         | Ceval.Error e -> Diag.die (Diag.runtime_error_message e))
       (Ceval.index_env dynamic_env, 0)
       (* Values only know the names of their constructors. *)
       (Specialize.rename_duplicate_constructors (List.rev elaborated)))

(** Run [filename]; [args] is what the program's [args ()] gives. *)
let run ?(args = []) (filename : string) : unit =
  Ceval.program_args := args;
  Ceval.tune_gc ();
  try
    interpret filename;
    flush stdout
  with e -> (
    match Diag.message_of_exn ~file:filename e with
    | Some msg -> Diag.die msg
    | None -> Diag.die ("internal error: " ^ Printexc.to_string e))
