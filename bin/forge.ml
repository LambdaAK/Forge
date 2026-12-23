(* The [forge] command. *)

open Language

let version = "0.3.0"

let usage =
  "usage: forge <command>\n\n\
   commands:\n\
  \  run FILE [ARG ...]            run a program with the interpreter\n\
  \  build FILE [-o OUT] [--emit]  compile it to an executable (needs clang and the\n\
  \                                Boehm GC); --emit keeps the IR and assembly\n\
  \  check FILE                    report errors and warnings without running it\n\
  \  repl [FILE]                   start a REPL, after loading FILE if given\n\
  \  version                       print the version\n\
  \  help                          print this message\n"

let fail msg =
  prerr_endline ("error: " ^ msg);
  prerr_string ("\n" ^ usage);
  exit 2

let build (args : string list) : unit =
  let rec go src out emit = function
    | [] -> (src, out, emit)
    | "-o" :: o :: rest -> go src (Some o) emit rest
    | [ "-o" ] -> fail "`-o` needs a file name"
    | "--emit" :: rest -> go src out true rest
    | a :: _ when String.starts_with ~prefix:"-" a -> fail ("unknown option " ^ a)
    | a :: rest -> if src = None then go (Some a) out emit rest else fail ("unexpected argument " ^ a)
  in
  match go None None false args with
  | None, _, _ -> fail "`forge build` needs a file"
  | Some src, out, emit -> (
      let out = match out with Some o -> o | None -> Filename.remove_extension (Filename.basename src) in
      if String.equal out (Filename.basename src) then fail "the program needs another name: use `-o`";
      match Compile_pipeline.compile ~quiet:(not emit) ~keep:emit src out with
      | Ok () -> ()
      | Error msg -> Diag.die msg)

let () =
  match List.tl (Array.to_list Sys.argv) with
  | "run" :: file :: args -> Interpret.run ~args file
  | [ "run" ] -> fail "`forge run` needs a file"
  | "build" :: args -> build args
  | [ "check"; file ] -> (
      match Compile_pipeline.check file with Ok () -> () | Error msg -> Diag.die msg)
  | "check" :: _ -> fail "`forge check` needs one file"
  | [ "repl" ] ->
      Ceval.tune_gc ();
      Repl_main.run_repl ()
  | [ "repl"; file ] ->
      Ceval.tune_gc ();
      Repl_main.run_repl ~preload_file:file ()
  | "repl" :: _ -> fail "`forge repl` takes at most one file"
  | [ ("version" | "--version" | "-v") ] -> print_endline ("forge " ^ version)
  | [] | [ ("help" | "--help" | "-h") ] -> print_string usage
  | cmd :: _ -> fail ("unknown command " ^ cmd)
