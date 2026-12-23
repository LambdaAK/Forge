(** Where each top-level definition was written.

    The parser works on bare tokens and definitions carry no position, so the
    front end keeps them on the side, keyed by the definition itself (physical
    identity). Passes that rebuild a definition call {!copy}. Recording is on
    only while [Compile_pipeline.front_end] runs. *)

type t = {
  file : string option;  (** an imported file, or [None] for the main one *)
  line : int;  (** in the main file, counted from the top of the prelude *)
}

module DefnTbl = Hashtbl.Make (struct
  type t = Expr.defn

  let equal = ( == )
  let hash = Hashtbl.hash
end)

module CDefnTbl = Hashtbl.Make (struct
  type t = Cexpr.c_defn

  let equal = ( == )
  let hash = Hashtbl.hash
end)

let enabled = ref false
let defns : t DefnTbl.t = DefnTbl.create 256
let c_defns : t CDefnTbl.t = CDefnTbl.create 256

(** The imported file being parsed, if any. *)
let file : string option ref = ref None

(** The definition being processed: where to report a [Failure]. *)
let current : t option ref = ref None

(** The name it defines, or [""]. *)
let name : string ref = ref ""

(** Turns a position into the file and line to show (set by the front end). *)
let resolve : (t -> string * int) ref = ref (fun l -> (Stdlib.Option.value l.file ~default:"", l.line))

(** Patterns of [let]s and functions that can fail, by physical identity
    ([\[\]] is a constant and cannot be recorded). *)
module PatTbl = Hashtbl.Make (struct
  type t = Cexpr.c_pat

  let equal = ( == )
  let hash = Hashtbl.hash
end)

let pats : string PatTbl.t = PatTbl.create 64

let reset () =
  DefnTbl.reset defns;
  CDefnTbl.reset c_defns;
  PatTbl.reset pats;
  file := None;
  current := None;
  name := ""

let record (d : Expr.defn) (line : int) : unit =
  if !enabled then DefnTbl.replace defns d { file = !file; line }

let find (d : Expr.defn) : t option = if !enabled then DefnTbl.find_opt defns d else None

(** [d'] was made from [d]. *)
let copy (d : Expr.defn) (d' : Expr.defn) : unit =
  match find d with Some l when d != d' -> DefnTbl.replace defns d' l | _ -> ()

(** [d] is about to be processed. *)
let enter (d : Expr.defn) : unit = if !enabled then current := find d

let record_c (d : Cexpr.c_defn) (l : t option) : unit =
  match l with Some l when !enabled -> CDefnTbl.replace c_defns d l | _ -> ()

(** {1 Run-time errors}

    A [case], a division and a pattern that can fail know where they are, as
    text: ["file:line"], or ["in `f`"] inside the prelude (whose text the user
    has not seen), or [""] when unknown (the REPL). *)

let prelude_file = "prelude.forge"

(** The built-in function (see [Env.code_mapping]) being condensed. *)
let builtin : string option ref = ref None

(** Condense the definition [f] of the built-in function [id]. *)
let in_builtin (id : string) (f : unit -> 'a) : 'a =
  builtin := Some id;
  Fun.protect ~finally:(fun () -> builtin := None) f

(** Where [pos] is; the current definition stands in for an unknown one. *)
let where (pos : Expr.pos) : string =
  match !builtin with
  | Some id -> "in `" ^ id ^ "`"
  | None when not !enabled -> ""
  | None -> (
    match match pos with Some (file, line) -> Some { file; line } | None -> !current with
    | None -> ""
    | Some l -> (
        match !resolve l with
        | f, _ when String.equal f prelude_file ->
            if String.equal !name "" then "in the prelude" else "in `" ^ !name ^ "`"
        | f, line -> Printf.sprintf "%s:%d" f line))

(** The text of the run-time error [msg] raised at [w]. *)
let runtime_message (w : string) (msg : string) : string =
  if String.equal w "" then "runtime error: " ^ msg
  else if String.starts_with ~prefix:"in " w then "runtime error: " ^ msg ^ " " ^ w
  else w ^ ": runtime error: " ^ msg

let record_pat (p : Cexpr.c_pat) (pos : Expr.pos) : unit =
  match p with
  | Cexpr.CNilPat | CIdPat _ | CWildcardPat | CUnitPat -> () (* a constant, or cannot fail *)
  | _ -> ( match where pos with "" -> () | w -> PatTbl.add pats p w)

let where_pat (p : Cexpr.c_pat) : string =
  match PatTbl.find_opt pats p with Some w -> w | None -> ""

(** [q], which stands for [p] from now on. *)
let same_place (p : Cexpr.c_pat) (q : Cexpr.c_pat) : Cexpr.c_pat =
  (match PatTbl.find_opt pats p with Some w when p != q -> PatTbl.replace pats q w | _ -> ());
  q
