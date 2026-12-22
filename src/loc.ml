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

let reset () =
  DefnTbl.reset defns;
  CDefnTbl.reset c_defns;
  file := None;
  current := None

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
