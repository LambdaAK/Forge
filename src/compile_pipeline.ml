open Lex
open Condense
open Import_resolve
open Typecheck
open Build_env
open Min_ir
open Llvm_emit

type typechecked_envs =
  Cexpr.static_env * Typecheck.type_env * Typecheck.constructor_env

let read_file filename =
  let ch = open_in filename in
  let rec read acc =
    try read (acc ^ input_line ch ^ "\n")
    with End_of_file ->
      close_in ch;
      acc
  in
  read ""

let read_program_source ?(prelude = true) (src_path : string) : string =
  let raw = read_file src_path in
  Prelude.prepend_to_source ~enabled:prelude raw

(** A program after the front end: its condensed definitions, and what is
    needed to say where each one is ([source] is the user's file with the
    prelude prepended, [delta] bytes / [prefix_lines] lines of it). *)
type front = {
  file : string;
  source : string;
  delta : int;
  prefix_lines : int;
  condensed : Cexpr.c_defn list;
}

(** [(file, line)] of a recorded position (see {!Loc}). *)
let source_line ~(file : string) ~(prefix_lines : int) (l : Loc.t) : string * int =
  match l.Loc.file with
  | Some f -> (f, l.line)
  | None when l.line <= prefix_lines -> (Loc.prelude_file, l.line)
  | None -> (file, l.line - prefix_lines)

(** The file and line of the name [d] defines: from the spans recorded while
    condensing, which cover the user's own file, else where [d] starts. *)
let rec defn_line (fr : front) (d : Cexpr.c_defn) : (string * int) option =
  let start =
    Stdlib.Option.map
      (source_line ~file:fr.file ~prefix_lines:fr.prefix_lines)
      (Loc.CDefnTbl.find_opt Loc.c_defns d)
  in
  match start with
  | Some (f, _) when not (String.equal f fr.file) -> start
  | _ -> (
      match (user_defn_line fr d, start) with
      | Some l, Some (_, first) when l < first || l >= next_defn_line fr first -> start
      | Some l, _ -> Some (fr.file, l)
      | None, _ -> start)

(** Where the definition after the one at line [first] of the user's file
    starts. The spans can be those of a later use of the same names. *)
and next_defn_line (fr : front) (first : int) : int =
  Loc.CDefnTbl.fold
    (fun _ l next ->
      match source_line ~file:fr.file ~prefix_lines:fr.prefix_lines l with
      | f, line when String.equal f fr.file && line > first -> min line next
      | _ -> next)
    Loc.c_defns max_int

(** {!defn_line} for a definition of the user's own file, from the spans. *)
and user_defn_line (fr : front) (d : Cexpr.c_defn) : int option =
  let rec first_id (p : Cexpr.c_pat) : Cexpr.c_pat option =
    match p with
    | Cexpr.CIdPat _ -> Some p
    | Cexpr.CVectorPat ps -> List.find_map first_id ps
    | Cexpr.CConsPat (a, b) -> ( match first_id a with Some x -> Some x | None -> first_id b)
    | Cexpr.CRecordPat fs -> List.find_map (fun (_, q) -> first_id q) fs
    | Cexpr.CVariantPat (_, Some q) -> first_id q
    | _ -> None
  in
  let pat =
    match d with
    | Cexpr.CDefn (p, _, _, _, _, _) | Cexpr.CDefnRec (p, _, _, _, _, _) -> Some p
    | Cexpr.CDefnMutRec ((p, _, _, _, _, _) :: _) -> Some p
    | _ -> None
  in
  (* Else the first identifier of the body (for [let () = ...]). *)
  let rec first_pos (e : Cexpr.c_expr) : int option =
    let open Cexpr in
    let first l = List.find_map first_pos l in
    match e with
    | EId (_, Some (lo, _)) -> Some lo
    | EFunction (_, _, b) -> first_pos b
    | EBind (_, _, a, b, _) | EBindRec (_, _, a, b, _) | EApp (a, b) | EBop (_, a, b)
    | EListEnumeration (a, b) ->
        first [ a; b ]
    | ETernary (a, b, c) -> first [ a; b; c ]
    | ESwitch (a, brs, _) -> first (a :: List.map snd brs)
    | EVector es -> first es
    | ERecordLit fs -> first (List.map snd fs)
    | EFieldAccess (a, _) -> first_pos a
    | _ -> None
  in
  let body_line () =
    match d with
    | Cexpr.CDefn (Cexpr.CIdPat x, _, _, _, _, _) when String.starts_with ~prefix:"__forge_dict_" x ->
        None (* an [impl]: where it starts *)
    | Cexpr.CDefn (_, _, _, body, _, _) | Cexpr.CDefnRec (_, _, _, body, _, _) -> (
        match first_pos body with
        | Some lo when lo >= fr.delta && lo <= String.length fr.source ->
            Some (Diag.lines_in_prefix fr.source lo + 1 - fr.prefix_lines)
        | _ -> None)
    | _ -> None
  in
  match Stdlib.Option.bind pat first_id with
  | None -> body_line ()
  | Some p -> (
      match Condense.PatTbl.find_opt Condense.pat_spans p with
      | Some (lo, _) when lo >= fr.delta && lo <= String.length fr.source ->
          Some (Diag.lines_in_prefix fr.source lo + 1 - fr.prefix_lines)
      | _ -> body_line ())

(** A type error in [d]: [file:line: type error in `f`: <what clashed>],
    without the echo of the whole (desugared) definition. *)
let defn_type_error (fr : front) (d : Cexpr.c_defn) (e : Typecheck.type_error) : string =
  let msg = Diag.clean_type_error (Typecheck.string_of_type_check_error e) in
  let name =
    match d with
    | Cexpr.CDefn (Cexpr.CIdPat x, _, _, _, _, _) | Cexpr.CDefnRec (Cexpr.CIdPat x, _, _, _, _, _)
    | Cexpr.CDefnMutRec ((Cexpr.CIdPat x, _, _, _, _, _) :: _) ->
        if String.starts_with ~prefix:"__forge_dict_" x then
          match String.split_on_char '_' (Diag.strip_prefix ~prefix:"__forge_dict_" x) with
          | cls :: _ -> Some ("an impl of " ^ cls)
          | [] -> None
        else if String.starts_with ~prefix:"__" x || x = "()" then None
        else Some ("`" ^ x ^ "`")
    | _ -> None
  in
  let what = match name with Some n -> "type error in " ^ n ^ ": " ^ msg | None -> "type error: " ^ msg in
  match defn_line fr d with
  | Some (f, l) -> (
      let hint =
        if String.equal f fr.file then
          let user = String.sub fr.source fr.delta (String.length fr.source - fr.delta) in
          Diag.missing_semicolon ~source:user ~line:l
        else None
      in
      let msg = Printf.sprintf "%s:%d: %s" f l what in
      match hint with Some h -> msg ^ "\n  hint: " ^ h | None -> msg)
  | None -> what

let rec typecheck_and_elaborate_defns ?front static_env type_env ctor_env
    (acc : Cexpr.c_defn list) (defns : Cexpr.c_defn list) :
    (Cexpr.c_defn list * typechecked_envs, string) result =
  match defns with
  | [] -> Ok (List.rev acc, (static_env, type_env, ctor_env))
  | defn :: rest -> (
      match
        Exhaustiveness.generate_defn_checked ~warn:Diag.warn static_env type_env ctor_env defn
      with
      | Ok (new_bindings, new_type_env, new_ctor_env) ->
          let static_env' = new_bindings @ static_env in
          let type_env' = new_type_env @ type_env in
          let ctor_env' = new_ctor_env @ ctor_env in
          let elaborated_defn =
            Typecheck.elaborate_defn ~rewrite_constrained_calls:true static_env' type_env'
              defn
          in
          typecheck_and_elaborate_defns ?front static_env' type_env' ctor_env'
            (elaborated_defn :: acc) rest
      | Error e -> (
          match front with
          | Some fr -> Error (defn_type_error fr defn e)
          | None -> Error (Diag.type_error_message e)))

(** Lex, parse, resolve imports and condense [src_path] (with the prelude
    unless [~prelude:false]). *)
let front_end ?(prelude = true) (src_path : string) : front =
  let user_raw =
    try read_file src_path with Sys_error msg -> failwith ("cannot read " ^ msg)
  in
  let file_contents = Prelude.prepend_to_source ~enabled:prelude user_raw in
  let delta = String.length file_contents - String.length user_raw in
  let prefix_lines = Diag.lines_in_prefix file_contents delta in
  Loc.reset ();
  Loc.enabled := true;
  Loc.resolve := source_line ~file:src_path ~prefix_lines;
  Fun.protect ~finally:(fun () -> Loc.enabled := false) @@ fun () ->
  try
  let full_tokens =
    Diag.with_source_lines ~file:src_path ~prefix_lines (fun () ->
        lex (file_contents |> String.to_seq |> List.of_seq))
  in
  Condense.set_id_queue_from_tokens full_tokens;
  let program =
    Diag.with_source_lines ~file:src_path ~prefix_lines (fun () ->
        Parser.parse_program_tokens ~boundary:delta full_tokens)
  in
  let prelude_n =
    if delta <= 0 then 0
    else
      let frag = String.sub file_contents 0 delta in
      let n = Prelude.defn_count_for_source_fragment frag in
      if n > 0 then n else Prelude.defn_count_when_parsed ()
  in
  let program =
    resolve_program ~root_file:src_path ~prelude:prelude_n ~base_dir:(Filename.dirname src_path) program
  in
  let condensed_program =
    condense_program
      ~unique_types:true
      ?user_id_byte_min_after_prelude:(if delta = 0 then None else Some (prelude_n, delta))
      program
  in
  Condense.clear_id_queue ();
  { file = src_path; source = file_contents; delta; prefix_lines; condensed = condensed_program }
  with Failure msg when !Loc.current <> None ->
    let f, l = source_line ~file:src_path ~prefix_lines (Stdlib.Option.get !Loc.current) in
    raise (Diag.Located (f, l, msg))

(** Front end + lowering: parse, resolve imports, condense, typecheck,
    elaborate and lower [src_path] (with the prelude unless [~prelude:false])
    to Min IR. Errors are user-facing messages. *)
let rec min_ir_of_file ?(prelude = true) (src_path : string) :
    (Min_ir.prog, string) result =
  try min_ir_of_file_exn ~prelude src_path with
  | e -> (
      Condense.clear_id_queue ();
      match Diag.message_of_exn ~file:src_path e with
      | Some msg -> Error msg
      | None -> Error ("internal compiler error: " ^ Printexc.to_string e))

and min_ir_of_file_exn ~prelude (src_path : string) : (Min_ir.prog, string) result =
  let fr = front_end ~prelude src_path in
  let condensed_program = fr.condensed in
  let static_env = build_full_static_env () in
  match typecheck_and_elaborate_defns ~front:fr static_env [] [] [] condensed_program with
  | Error _ as e -> e
  | Ok (elaborated, _) -> (
      (* Dictionaries are resolved statically, every polymorphic definition is
         copied per type, and the typed monomorphic program is lowered. *)
      match Mono.program (Specialize.program (Mono.builtin_defns () @ elaborated)) with
      | exception Specialize.Ambiguous msg -> Error msg
      | exception (Specialize.Unsupported msg | Mono.Unsupported msg) ->
          Error ("the native compiler does not support this program yet: " ^ msg)
      | typed -> (
          match Lower_typed.program typed with
          | exception Lower_typed.Unsupported msg ->
              Error ("the native compiler does not support this program yet: " ^ msg)
          | prog -> Ok prog))

(** Compiler and linker flags for the Boehm garbage collector used by the
    runtime: [FORGE_GC_FLAGS] if set, else [pkg-config bdw-gc], else the
    Homebrew locations, else plain [-lgc]. *)
let gc_flags : string Lazy.t =
  lazy
    (match Sys.getenv_opt "FORGE_GC_FLAGS" with
    | Some f -> f
    | None -> (
        let from_pkg_config =
          try
            let ic = Unix.open_process_in "pkg-config --cflags --libs bdw-gc 2>/dev/null" in
            let line = try String.trim (input_line ic) with End_of_file -> "" in
            match Unix.close_process_in ic with Unix.WEXITED 0 when line <> "" -> Some line | _ -> None
          with _ -> None
        in
        match from_pkg_config with
        | Some f -> f
        | None -> (
            let prefixes = [ "/opt/homebrew/opt/bdw-gc"; "/usr/local/opt/bdw-gc" ] in
            match List.find_opt (fun d -> Sys.file_exists (Filename.concat d "include/gc.h")) prefixes with
            | Some d -> Printf.sprintf "-I%s/include -L%s/lib -lgc" d d
            | None -> "-lgc")))

(** Run [f] with a new temporary directory, removed afterwards. *)
let with_temp_dir (f : string -> 'a) : 'a =
  let dir = Filename.temp_file "forge" "" in
  Sys.remove dir;
  Sys.mkdir dir 0o700;
  Fun.protect
    ~finally:(fun () ->
      try
        Array.iter (fun f -> Sys.remove (Filename.concat dir f)) (Sys.readdir dir);
        Sys.rmdir dir
      with Sys_error _ -> ())
    (fun () -> f dir)

let on_macos : bool Lazy.t = lazy (Sys.file_exists "/System/Library/CoreServices")

let runs (command : string) : bool = Sys.command (command ^ " >/dev/null 2>&1") = 0

let clang_missing () : string =
  "compiling a program needs Clang, and `clang` does not run on this computer\n  to install it: "
  ^
  if Lazy.force on_macos then "xcode-select --install"
  else "sudo apt install clang (Debian, Ubuntu), or sudo dnf install clang (Fedora)"

let gc_missing () : string =
  "compiling a program needs the Boehm garbage collector, and Clang does not find it\n  to install it: "
  ^
  if Lazy.force on_macos then "brew install bdw-gc"
  else "sudo apt install libgc-dev (Debian, Ubuntu), or sudo dnf install gc-devel (Fedora)"

(** Whether clang can build a program with the garbage collector, tried in the
    directory [tmp]. *)
let gc_works (tmp : string) : bool =
  let c = Filename.concat tmp "gc_probe.c" in
  Out_channel.with_open_bin c (fun oc ->
      output_string oc "#include <gc.h>\nint main(void) { GC_INIT(); return 0; }\n");
  runs
    (Printf.sprintf "clang -pthread -o %s %s %s"
       (Filename.quote (Filename.concat tmp "gc_probe"))
       (Filename.quote c) (Lazy.force gc_flags))

(** Compile [src_path] to the executable [out_path] with clang. [keep]: also
    write the [.mir], [.ll] and [.s] files, next to the source. *)
let compile ?(quiet = false) ?(prelude = true) ?(keep = true) (src_path : string) (out_path : string) :
    (unit, string) result =
  match min_ir_of_file ~prelude src_path with
  | Error _ as e -> e
  | Ok _ when not (runs "clang --version") -> Error (clang_missing ())
  | Ok min_ir_prog -> (
      let write path text = Out_channel.with_open_bin path (fun oc -> output_string oc text) in
      try
        with_temp_dir @@ fun tmp : (unit, string) result ->
        let base =
          if keep then Filename.remove_extension src_path else Filename.concat tmp "program"
        in
        let ll_path = base ^ ".ll" and mir_path = base ^ ".mir" and asm_path = base ^ ".s" in
        let rt = Filename.concat tmp "ls_runtime.c" in
        write rt Embedded.runtime_c;
        write ll_path (emit_prog min_ir_prog);
        if keep then write mir_path (string_of_prog min_ir_prog);
        let asm =
          if not keep then 0
          else
            Sys.command
              (Printf.sprintf "clang -S -O1 -g -Wno-override-module -o %s %s" (Filename.quote asm_path)
                 (Filename.quote ll_path))
        in
        if asm <> 0 then
          Error
            (Printf.sprintf
               "internal compiler error: clang rejected the generated LLVM IR %s (exit %d)" ll_path asm)
        else
          let log = Filename.concat tmp "clang.log" in
          let code =
            Sys.command
              (Printf.sprintf "clang -O1 %s -Wno-override-module -pthread -o %s %s %s %s -lm 2>%s"
                 (if keep then "-g" else "")
                 (Filename.quote out_path) (Filename.quote ll_path) (Filename.quote rt)
                 (Lazy.force gc_flags) (Filename.quote log))
          in
          if code <> 0 && not (gc_works tmp) then Error (gc_missing ())
          else (
          prerr_string (In_channel.with_open_bin log In_channel.input_all);
          if code <> 0 then Error (Printf.sprintf "clang could not make %s (exit %d)" out_path code)
          else (
            if not quiet then (
              if keep then
                Printf.printf "Wrote Min IR:     %s\nWrote LLVM IR:    %s\nWrote assembly:   %s\n" mir_path
                  ll_path asm_path;
              Printf.printf "Wrote executable: %s\n" out_path);
            Ok ()))
      with
      | Sys_error msg -> Error msg
      | Failure msg when String.starts_with ~prefix:"llvm_emit" msg ->
          Error ("internal compiler error: " ^ msg)
      | Failure msg -> Error (Diag.clean msg))

(** Report the errors and warnings of [src_path]. *)
let check (src_path : string) : (unit, string) result =
  match
    let fr = front_end src_path in
    typecheck_and_elaborate_defns ~front:fr (build_full_static_env ()) [] [] [] fr.condensed
  with
  | Ok _ -> Ok ()
  | Error msg -> Error msg
  | exception e -> (
      match Diag.message_of_exn ~file:src_path e with
      | Some msg -> Error msg
      | None -> Error ("internal compiler error: " ^ Printexc.to_string e))
