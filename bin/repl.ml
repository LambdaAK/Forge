(* The REPL alone; see also [forge repl]. *)

let () =
  Language.Ceval.tune_gc ();
  match Sys.argv with
  | [| _ |] -> Language.Repl_main.run_repl ()
  | [| _; file |] -> Language.Repl_main.run_repl ~preload_file:file ()
  | _ ->
      prerr_endline "usage: repl [file_to_preload]";
      prerr_endline "  Start the REPL, optionally preloading definitions from a file";
      exit 2
