(** Runs random programs (see [program_gen.ml]) in every way there is, and
    compares what they print with what they must print:

    {v dune exec test/fuzz.exe -- [-from SEED] [-count N] [-jobs N] [-size N]
                               [-selfhost COMPILER] [-out FOLDER] [-show SEED]
                               [-damaged] v}

    A program that fails is made as small as possible and written to the
    folder, with what went wrong. Failures of the same kind are counted
    together. *)

open Forge_test_util

let from = ref 1
let count = ref 1000
let jobs = ref 4
let size = ref 14
let selfhost = ref ""
let out = ref "fuzz-failures"
let show = ref (-1)
let only = ref ""
let examples = ref 2
let seconds = ref 1e9
let damaged = ref false

let forge = lazy (bin_exe "forge")
let root = lazy (repo ())

type way = Interpreter | Native | Selfhost

let way_name = function Interpreter -> "interpreter" | Native -> "native" | Selfhost -> "selfhost"

(* A message without names and numbers, to see which failures are alike *)
let kind_of_message (s : string) : string =
  let b = Buffer.create 80 in
  let n = String.length s in
  let digit c = c >= '0' && c <= '9' in
  let rec go i =
    if i < n && Buffer.length b < 160 then
      if digit s.[i] then (
        if Buffer.length b = 0 || Buffer.nth b (Buffer.length b - 1) <> '#' then Buffer.add_char b '#';
        go (i + 1))
      else (Buffer.add_char b (if s.[i] = '\n' then ' ' else s.[i]); go (i + 1))
  in
  go 0;
  Buffer.contents b

let errors_only s =
  String.concat "\n" (List.filter (fun l -> not (String.starts_with ~prefix:"warning" l || String.starts_with ~prefix:" " l || l = "")) (String.split_on_char '\n' s))

let without_file s = Str.global_replace (Str.regexp "[^ ]*\\.forge:?[0-9]*:?") "FILE" s

(** Writes the files of the program: [file], and those it imports. *)
let write_program file text =
  let dir = Filename.dirname file in
  Array.iter (fun f -> if Filename.check_suffix f ".forge" then Sys.remove (Filename.concat dir f)) (Sys.readdir dir);
  List.iter (fun (name, text) -> write_file (if name = "" then file else Filename.concat dir name) text) (Program_gen.files_of text)

type verdict = Fine of string | Wrong of { kind : string; detail : string }

(** Run the program in one way. [Fine] has what it wrote on the standard error. *)
let check dir way (expected : Program_gen.outcome) : verdict =
  let file = Filename.concat dir "prog.forge" and exe = Filename.concat dir ("prog." ^ way_name way) in
  let build () =
    (try Sys.remove exe with Sys_error _ -> ());
    match way with
    | Native -> run_process ~timeout:60.0 ~cwd:dir (Lazy.force forge) [ "build"; file; "-o"; exe ]
    | _ -> run_process ~timeout:60.0 ~cwd:dir !selfhost [ Lazy.force root; file; exe ]
  in
  let judge r =
    let detail = describe r in
    match (r.status, expected.stops) with
    | Exited 0, None when String.equal r.out expected.output -> Fine r.err
    | Exited 1, Some _ when String.equal r.out expected.output && r.err <> "" -> Fine r.err
    | Exited 0, None -> Wrong { kind = "wrong output"; detail }
    | Exited 0, Some e -> Wrong { kind = "does not stop: " ^ e; detail }
    | Exited 1, Some _ when not (contains r.err "runtime error") -> Wrong { kind = "rejected: " ^ kind_of_message (errors_only (without_file r.err)); detail }
    | Exited 1, Some _ -> Wrong { kind = "wrong output before an error"; detail }
    | _ -> Wrong { kind = "fails: " ^ string_of_status r.status ^ " " ^ kind_of_message (errors_only (without_file r.err)); detail }
  in
  match way with
  | Interpreter -> judge (run_process ~timeout:20.0 ~cwd:dir (Lazy.force forge) [ "run"; file ])
  | Native | Selfhost -> (
      let c = build () in
      match c.status with
      | Exited 0 when Sys.file_exists exe -> judge (run_process ~timeout:20.0 ~cwd:dir exe [])
      | _ -> Wrong { kind = "does not compile: " ^ string_of_status c.status ^ " " ^ kind_of_message (errors_only (without_file c.err)); detail = describe c })

let ways () =
  let all = [ Interpreter; Native ] @ if !selfhost = "" then [] else [ Selfhost ] in
  if !only = "" then all else List.filter (fun w -> way_name w = !only) all

(** What is wrong with a program, if anything *)
let problem ?(only = ways ()) dir style program : (way * string * string) list option =
  match Program_gen.run program with
  | exception _ -> None
  | None -> None
  | Some expected ->
      write_program (Filename.concat dir "prog.forge") (Program_gen.text ~style program);
      let results = List.map (fun way -> (way, check dir way expected)) only in
      let wrong = List.filter_map (function way, Wrong { kind; detail } -> Some (way, kind, detail) | _ -> None) results in
      let messages = List.filter_map (function way, Fine err when expected.stops <> None -> Some (way, without_file err) | _ -> None) results in
      let odd =
        match messages with
        | (_, first) :: rest ->
            List.filter_map (fun (way, m) ->
              if String.equal (errors_only m) (errors_only first) then None
              else Some (way, "another error message", Printf.sprintf "%S instead of %S" m first)) rest
        | [] -> []
      in
      Some (wrong @ odd)

let signature l = String.concat " + " (List.map (fun (way, kind, _) -> way_name way ^ " " ^ kind) l)

let shrink dir style program ways wanted =
  let budget = ref 700 and deadline = Unix.gettimeofday () +. 15.0 in
  let fails p =
    decr budget;
    match problem ~only:ways dir style p with Some (_ :: _ as l) -> signature l = wanted | _ -> false
  in
  let rec go p =
    match List.find_opt (fun p -> !budget > 0 && Unix.gettimeofday () < deadline && fails p) (Program_gen.smaller p) with
    | Some p -> go p
    | None -> p
  in
  go program

let add_line file line =
  let fd = Unix.openfile file [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_APPEND ] 0o644 in
  let s = line ^ "\n" in
  ignore (Unix.write_substring fd s 0 (String.length s));
  Unix.close fd

(** What is wrong with how the program in [text], perhaps with a mistake in it,
    is treated: all ways must accept it and do the same, or reject it for the
    same reason. *)
let problem_of_text dir text : (way * string * string) list option =
  let file = Filename.concat dir "prog.forge" in
  write_program file text;
  let first_error r = match List.filter (String.starts_with ~prefix:"error") (String.split_on_char '\n' r.err) with l :: _ -> l | [] -> "" in
  let rejection r = if contains (first_error r) "runtime error" then None else Some (first_error r) in
  let run way =
    match way with
    | Interpreter -> (
        let r = run_process ~timeout:5.0 ~cwd:dir (Lazy.force forge) [ "run"; file ] in
        match r.status with Exited 1 when rejection r <> None -> `Rejected r | _ -> `Ran r)
    | _ -> (
        let exe = Filename.concat dir ("prog." ^ way_name way) in
        (try Sys.remove exe with Sys_error _ -> ());
        let c = match way with
          | Native -> run_process ~timeout:60.0 ~cwd:dir (Lazy.force forge) [ "build"; file; "-o"; exe ]
          | _ -> run_process ~timeout:60.0 ~cwd:dir !selfhost [ Lazy.force root; file; exe ] in
        match c.status with
        | Exited 0 when Sys.file_exists exe -> `Ran (run_process ~timeout:5.0 ~cwd:dir exe [])
        | _ -> `Rejected c)
  in
  let results = List.map (fun way -> (way, run way)) (ways ()) in
  let result = function `Ran r | `Rejected r -> r in
  let slow = List.exists (fun (_, r) -> match r with `Ran { status = Exited _; _ } | `Rejected _ -> false | `Ran r -> r.out <> "" || r.err = "") results in
  let crashes = List.filter_map (fun (way, x) ->
    let r = result x in
    let odd = match r.status with Exited (0 | 1) -> false | _ -> not slow in
    let internal = List.exists (contains r.err) [ "internal"; "Fatal error"; "exception"; "does not support"; "stack overflow (rec" ] in
    if odd || internal then Some (way, "crashes: " ^ string_of_status r.status ^ " " ^ kind_of_message (errors_only (without_file r.err)), describe r) else None) results in
  if crashes <> [] then Some crashes
  else if slow then None
  else
    match results with
    | (_, first) :: rest ->
        Some (List.filter_map (fun (way, x) ->
          let bad kind = Some (way, kind, "first: " ^ describe (result first) ^ "\n" ^ describe (result x)) in
          match (first, x) with
          | `Ran a, `Ran b -> if a.status = b.status && String.equal a.out b.out then None else bad "does something else"
          | `Rejected a, `Rejected b ->
              let a = without_file (first_error a) and b = without_file (first_error b) in
              (* Which type error is found first can differ. *)
              if String.equal a b || (contains a "type error" && contains b "type error") then None
              else bad (Printf.sprintf "another reason: %s / %s" (kind_of_message a) (kind_of_message b))
          | `Ran _, `Rejected b -> bad ("rejects: " ^ kind_of_message (without_file (first_error b)))
          | `Rejected a, `Ran _ -> bad ("accepts: " ^ kind_of_message (without_file (first_error a)))) rest)
    | [] -> None

let shrink_text dir text wanted =
  let deadline = Unix.gettimeofday () +. 15.0 in
  let fails lines =
    Unix.gettimeofday () < deadline
    && match problem_of_text dir (String.concat "\n" lines) with Some (_ :: _ as l) -> signature l = wanted | _ -> false in
  let rec go n i lines =
    if n = 0 then lines
    else if i >= List.length lines then go (n / 2) 0 lines
    else
      let less = List.filteri (fun k _ -> k < i || k >= i + n) lines in
      if fails less then go n i less else go n (i + n) lines
  in
  let lines = String.split_on_char '\n' text in
  String.concat "\n" (go (max 1 (List.length lines / 2)) 0 lines)

let damaged_program s =
  Program_damage.rewired (Random.State.make [| s |]) (Program_gen.text ~style:s (Program_gen.generate ~size:!size s))

let worker k =
  let tested = ref 0 and long = ref 0 and failed = ref 0 in
  with_tmpdir (fun dir ->
      let seed = ref (!from + k) in
      let started = Unix.gettimeofday () in
      while !seed < !from + !count && Unix.gettimeofday () -. started < !seconds do
        let s = !seed in
        seed := s + !jobs;
        if !damaged then (
          let text = damaged_program s in
          match problem_of_text dir text with
          | None -> incr long
          | Some [] -> incr tested
          | Some l ->
              incr tested; incr failed;
              let sign = signature l in
              add_line (Filename.concat !out "log") (Printf.sprintf "%d\t%s" s sign);
              let folder = Filename.concat !out (String.sub (Digest.to_hex (Digest.string sign)) 0 8) in
              (try Unix.mkdir folder 0o755 with Unix.Unix_error _ -> ());
              if Array.length (Sys.readdir folder) < !examples then (
                let file = Filename.concat folder (string_of_int s) in
                write_file (file ^ ".txt") sign;
                write_file (file ^ ".forge") (shrink_text dir text sign);
                write_file (file ^ ".txt") (String.concat "\n\n" (sign :: List.map (fun (_, _, d) -> d) l))))
        else
        match Program_gen.generate ~size:!size s with
        | exception e -> add_line (Filename.concat !out "log") (Printf.sprintf "%d\tGENERATOR %s" s (Printexc.to_string e))
        | program -> (
            match problem dir s program with
            | exception e ->
                add_line (Filename.concat !out "log") (Printf.sprintf "%d\tTESTER %s %s" s (Printexc.to_string e) (String.concat " / " (String.split_on_char '\n' (Printexc.get_backtrace ()))))
            | None -> incr long
            | Some [] -> incr tested
            | Some l ->
                incr tested; incr failed;
                let sign = signature l in
                add_line (Filename.concat !out "log") (Printf.sprintf "%d\t%s" s sign);
                let name = String.sub (Digest.to_hex (Digest.string sign)) 0 8 in
                let folder = Filename.concat !out name in
                let first = try Unix.mkdir folder 0o755; true with Unix.Unix_error _ -> false in
                if first || (Array.length (Sys.readdir folder) < !examples) then (
                  let file = Filename.concat folder (string_of_int s) in
                  write_file (file ^ ".txt") sign;
                  let ways = List.sort_uniq compare (List.map (fun (w, _, _) -> w) l) in
                  let ways = if List.length ways > 1 && List.for_all (fun (_, k, _) -> String.starts_with ~prefix:"fails: exit 1" k || String.starts_with ~prefix:"rejected" k || String.starts_with ~prefix:"does not compile" k) l && List.mem Interpreter ways then [ Interpreter ] else ways in
                  let sign' = signature (List.filter (fun (w, _, _) -> List.mem w ways) l) in
                  let ways = if contains sign "another error message" then Interpreter :: List.filter (( <> ) Interpreter) ways else ways in
                  let small = shrink dir s program ways sign' in
                  let expected = match Program_gen.run small with
                    | Some e -> Printf.sprintf "expected %S%s" e.output (match e.stops with Some m -> " then " ^ m | None -> "")
                    | None -> "" in
                  let details = match problem dir s small with Some l -> List.map (fun (w, k, d) -> Printf.sprintf "%s %s\n%s" (way_name w) k d) l | None -> [] in
                  write_file (file ^ ".forge") (Program_gen.text ~style:s small);
                  write_file (file ^ ".txt") (String.concat "\n\n" ((Printf.sprintf "seed %d: %s" s sign) :: expected :: details))))
      done);
  add_line (Filename.concat !out "counts") (Printf.sprintf "%d %d %d" !tested !long !failed)

let () =
  Printexc.record_backtrace true;
  Arg.parse
    [ ("-from", Arg.Set_int from, "SEED the first one"); ("-count", Arg.Set_int count, "N how many programs");
      ("-jobs", Arg.Set_int jobs, "N at the same time"); ("-size", Arg.Set_int size, "N how long they are");
      ("-selfhost", Arg.Set_string selfhost, "FILE the compiled selfhost/compile.forge");
      ("-out", Arg.Set_string out, "FOLDER for what fails"); ("-damaged", Arg.Set damaged, " programs with mistakes, which all ways must treat alike"); ("-only", Arg.Set_string only, "WAY interpreter, native or selfhost"); ("-examples", Arg.Set_int examples, "N how many files to keep of each kind of failure"); ("-seconds", Arg.Set_float seconds, "S stop after this time"); ("-show", Arg.Set_int show, "SEED write out one program and what it prints") ]
    (fun a -> raise (Arg.Bad a)) "fuzz [options]";
  if !show >= 0 && !damaged then print_string (damaged_program !show)
  else if !show >= 0 then (
    let p = Program_gen.generate ~size:!size !show in
    print_string (Program_gen.text ~style:!show p);
    match Program_gen.run p with
    | Some e -> Printf.printf "// ----- prints\n%s%s" e.output (match e.stops with Some m -> "// stops: " ^ m ^ "\n" | None -> "")
    | None -> print_endline "// too long")
  else (
    if not (Filename.is_relative !out) then () else out := Filename.concat (Sys.getcwd ()) !out;
    if not (Sys.file_exists !out) then Sys.mkdir !out 0o755;
    ignore (Lazy.force forge); ignore (Lazy.force root);
    let start = Unix.gettimeofday () in
    let pids = List.init !jobs (fun k -> match Unix.fork () with 0 -> (try worker k; Unix._exit 0 with e -> prerr_endline (Printexc.to_string e); Unix._exit 1) | pid -> pid) in
    let bad = List.filter (fun pid -> snd (Unix.waitpid [] pid) <> Unix.WEXITED 0) pids in
    let lines = String.split_on_char '\n' (read_file (Filename.concat !out "counts")) in
    let total = List.fold_left (fun (a, b, c) l -> match String.split_on_char ' ' l with [ x; y; z ] -> (a + int_of_string x, b + int_of_string y, c + int_of_string z) | _ -> (a, b, c)) (0, 0, 0) lines in
    let t, l, f = total in
    Printf.printf "%d programs, %d too long, %d failed, in %.0f s%s\n" t l f (Unix.gettimeofday () -. start)
      (if bad = [] then "" else Printf.sprintf " (%d workers stopped early)" (List.length bad));
    if f > 0 || bad <> [] then exit 1)
