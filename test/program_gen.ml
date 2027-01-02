(** Random Forge programs whose output is known.

    [generate seed] makes a well-typed program: types of its own, traits and
    instances, modules, generic and recursive functions, patterns, references,
    arrays, maps, and calls of the library. [run] says what the program must
    print, by the rules of the manual. It shares no code with the interpreter
    or the compilers, so it also finds the mistakes that they have in common.

    [text] writes the program out, with only some of the parentheses that it
    could do without, so that precedence is tested too. [smaller] gives simpler
    variants of a program, to find what matters in one that fails. *)

(* -------------------------------------------------------------------------- *)
(* Programs                                                                    *)
(* -------------------------------------------------------------------------- *)

type ty =
  | Int | Float | Bool | Char | Str | Unit | Ordering
  | List of ty
  | Opt of ty
  | Res of ty * ty
  | Tup of ty list
  | Fun of ty * ty
  | Named of string * ty list
  | Ref of ty
  | Arr of ty
  | Map of ty * ty
  | Set of ty
  | Var of string

type pat =
  | PVar of string
  | PWild
  | PInt of int64
  | PChar of char
  | PStr of string
  | PBool of bool
  | PUnit
  | PTup of pat list
  | PCon of string * pat option
  | PCons of pat * pat
  | PList of pat list
  | PRec of (string * pat) list
  | POr of pat list
  | PAnn of pat * ty

type exp = { t : ty; d : desc }

and desc =
  | IntL of int64
  | FloatL of float
  | BoolL of bool
  | CharL of char
  | StrL of string
  | UnitL
  | V of string
  | App of exp * exp list
  | Fn of (pat * ty option) list * exp
  | Let of pat * ty option * exp * exp
  | LetFun of def list * exp
  | If of exp * exp * exp
  | Case of exp * (pat * exp option * exp) list
  | Bin of string * exp * exp
  | Neg of exp
  | Deref of exp
  | TupE of exp list
  | ListE of exp list
  | Range of exp * exp
  | Comp of exp * qual list
  | RecE of string * (string * exp) list  (** the name of the type, which is not written *)
  | With of exp * (string * exp) list
  | Field of exp * string
  | Con of string * exp option
  | Block of stmt list * exp

and qual = Gen of pat * exp | Cond of exp
and stmt = Do of exp | Def of pat * ty option * exp

and def = {
  name : string;
  params : (pat * ty option) list;
  result : ty option;
  body : exp;
  recursive : bool;
}

type shape = Sum of (string * ty option) list | Record of (string * ty) list

type decl = {
  tname : string;
  tparams : string list;
  shape : shape;
  deriving : string list;
  home : string list;  (** the modules it is in *)
}

type item =
  | Types of decl list
  | Trait of trait
  | Impl of impl
  | Defs of def list
  | Value of pat * ty option * exp
  | Module of string * item list
  | File of string * item list  (** a module that is a file; these come first *)
  | Use of string

and trait = { trname : string; methods : (string * ty * def option) list }

and impl = {
  itrait : string;
  itype : ty;  (** a type constructor applied to variables *)
  requires : (string * string) list;
  equations : def list;
}

type program = item list

let mk t d = { t; d }

(* -------------------------------------------------------------------------- *)
(* Text                                                                        *)
(* -------------------------------------------------------------------------- *)

type printer = {
  rnd : Random.State.t;
  homes : (string, string list) Hashtbl.t;  (** of types, constructors and traits *)
  mutable inside : string list;
  mutable used : string list list;
}

let rec take n = function x :: l when n > 0 -> x :: take (n - 1) l | _ -> []
let rec drop n = function _ :: l when n > 0 -> drop (n - 1) l | l -> l

let chance p n = Random.State.int p.rnd 100 < n

let qualified p name =
  match Hashtbl.find_opt p.homes name with
  | None | Some [] -> name
  | Some home ->
      let is_open k =
        let path = take k home in
        k = 0 || List.mem path p.used || take k p.inside = path
      in
      let rec first k = if is_open k then k else first (k - 1) in
      String.concat "." (drop (first (List.length home)) home @ [ name ])

let is_operator name =
  match name.[String.length name - 1] with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> false | _ -> true

let char_text quote c =
  match c with
  | '\n' -> "\\n" | '\t' -> "\\t" | '\r' -> "\\r" | '\000' -> "\\0" | '\\' -> "\\\\"
  | c when c = quote -> Printf.sprintf "\\%c" c
  | c -> String.make 1 c

let string_text s = "\"" ^ String.concat "" (List.map (char_text '"') (List.of_seq (String.to_seq s))) ^ "\""

let shortest x =
  let rec go n = let s = Printf.sprintf "%.*g" n x in if n >= 17 || float_of_string s = x then s else go (n + 1) in
  go 1

let float_text x =
  let s = String.concat "" (String.split_on_char '+' (shortest x)) in
  if String.exists (fun c -> c = '.' || c = 'e') s then s else s ^ ".0"

let rec ty_text p ?(atom = false) t =
  let app name args =
    qualified p name ^ match args with [] -> "" | _ -> "<" ^ String.concat ", " (List.map (fun t -> ty_text p t) args) ^ ">"
  in
  match t with
  | Int -> "Int" | Float -> "Float" | Bool -> "Bool" | Char -> "Char" | Str -> "String" | Unit -> "Unit"
  | Ordering -> "Ordering"
  | List t -> if chance p 30 then "[" ^ ty_text p t ^ "]" else app "List" [ t ]
  | Opt t -> app "Option" [ t ]
  | Res (e, t) -> app "Result" [ e; t ]
  | Tup l -> "(" ^ String.concat ", " (List.map (fun t -> ty_text p t) l) ^ ")"
  | Fun (a, b) ->
      let s = (match a with Fun _ -> "(" ^ ty_text p a ^ ")" | _ -> ty_text p a) ^ " -> " ^ ty_text p b in
      if atom then "(" ^ s ^ ")" else s
  | Named (n, args) -> app n args
  | Ref t -> app "Ref" [ t ]
  | Arr t -> app "Array" [ t ]
  | Map (k, v) -> app "Map" [ k; v ]
  | Set t -> app "Set" [ t ]
  | Var a -> a

(* [atom]: nothing may be loose *)
let rec pat_text p ?(atom = true) pat =
  let paren s = if atom then "(" ^ s ^ ")" else s in
  match pat with
  | PVar x -> if is_operator x then "(" ^ x ^ ")" else x
  | PWild -> "_"
  | PInt n -> if n < 0L then paren (Int64.to_string n) else Int64.to_string n
  | PChar c -> "'" ^ char_text '\'' c ^ "'"
  | PStr s -> string_text s
  | PBool b -> string_of_bool b
  | PUnit -> "()"
  | PTup l -> "(" ^ String.concat ", " (List.map (fun q -> pat_text p ~atom:(match q with POr _ -> true | _ -> false) q) l) ^ ")"
  | PCon (c, None) -> qualified p c
  | PCon (c, Some a) -> paren (qualified p c ^ " " ^ pat_text p a)
  | PCons (a, b) ->
      let tail = match b with PCons _ -> pat_text p ~atom:(chance p 20) b | _ -> pat_text p b in
      paren (pat_text p a ^ " :: " ^ tail)
  | PList l -> "[" ^ String.concat ", " (List.map (fun q -> pat_text p q) l) ^ "]"
  | PRec fields ->
      let field (f, q) = if q = PVar f && chance p 60 then f else f ^ ": " ^ pat_text p q in
      "{" ^ String.concat ", " (List.map field fields) ^ "}"
  | POr l -> paren (String.concat " | " (List.map (fun q -> pat_text p q) l))
  | PAnn (q, t) -> "(" ^ pat_text p q ^ " : " ^ ty_text p t ^ ")"

let precedence op =
  match op with
  | ":=" -> 0 | "|>" -> 1 | "::" -> 2 | "||" -> 3 | "&&" -> 4
  | _ -> ( match op.[0] with '<' | '>' | '=' | '!' -> 5 | '+' | '-' | '^' -> 6 | _ -> 7)

let is_right op = List.mem op [ ":="; "::"; "||"; "&&" ]

(* [level]: how tightly the text must hold together: 0 for anything, 8 for the
   function of a call, 9 for an argument. [tail]: nothing that follows can be
   taken for a part of an open form (fn, if, case, let). [arms]: the same for
   the arms of a case. *)
let rec exp_text p ~level ~tail ~arms e =
  let loose = exp_text p ~level:0 ~tail:true ~arms:true in
  let sep () = if chance p 4 then "\n    " else " " in
  let paren () = "(" ^ loose e ^ ")" in
  let need l s = if level > l || (l < 8 && level > 0 && chance p 6) then "(" ^ s () ^ ")" else s () in
  let atom = exp_text p ~level:9 ~tail:false ~arms:false in
  match e.d with
  | IntL n -> if n < 0L && level > 7 then paren () else Int64.to_string n
  | FloatL x -> if (x < 0.0 || 1.0 /. x < 0.0) && level > 7 then paren () else float_text x
  | BoolL b -> string_of_bool b
  | CharL c -> "'" ^ char_text '\'' c ^ "'"
  | StrL s -> string_text s
  | UnitL -> "()"
  | V x -> if is_operator x then "(" ^ x ^ ")" else x
  | App ({ d = V "::"; _ }, [ a; b ]) -> exp_text p ~level ~tail ~arms { e with d = Bin ("::", a, b) }
  | App ({ d = V f; _ }, [ a; b ]) when is_operator f && f <> "!" && chance p 85 ->
      exp_text p ~level ~tail ~arms { e with d = Bin (f, a, b) }
  | App (f, args) ->
      need 8 (fun () ->
          String.concat " " (exp_text p ~level:8 ~tail:false ~arms:false f :: List.map atom args))
  | Fn (params, body) ->
      if not tail then paren ()
      else
        let param (q, t) =
          "fn " ^ (match t with Some t -> pat_text p (PAnn (q, t)) | None -> pat_text p q) ^ " ->"
        in
        String.concat " " (List.map param params) ^ sep () ^ exp_text p ~level:0 ~tail:true ~arms body
  | Let (q, t, a, b) ->
      if not (tail && level = 0) then paren ()
      else "let " ^ bind_text p (q, t) ^ " = " ^ loose a ^ " in" ^ sep () ^ exp_text p ~level:0 ~tail:true ~arms b
  | LetFun (defs, b) ->
      if not (tail && level = 0) then paren ()
      else defs_text p defs ^ " in" ^ sep () ^ exp_text p ~level:0 ~tail:true ~arms b
  | If (c, a, b) ->
      if not tail then paren ()
      else
        "if " ^ loose c ^ " then" ^ sep () ^ loose a ^ sep () ^ "else " ^ exp_text p ~level:0 ~tail:true ~arms b
  | Case (a, l) ->
      if not (tail && arms) then paren ()
      else
        let n = List.length l in
        let arm i (q, guard, body) =
          "| " ^ pat_text p ~atom:false q
          ^ (match guard with
            | None -> ""
            | Some g -> " when " ^ exp_text p ~level:3 ~tail:false ~arms:false g)
          ^ " -> "
          ^ exp_text p ~level:0 ~tail:true ~arms:(i = n - 1) body
        in
        "case " ^ loose a ^ " do" ^ sep () ^ String.concat (sep ()) (List.mapi arm l)
  | Bin (op, a, b) ->
      let l = precedence op in
      need l (fun () ->
          let tail = tail && level <= l in
          let left = exp_text p ~level:(if is_right op then l + 1 else l) ~tail:false ~arms:false a in
          let right_level = if is_right op then l else l + 1 in
          let right =
            (* A custom operator may be a comparison: those do not mix. *)
            exp_text p ~level:(max 1 right_level) ~tail ~arms:(tail && arms) b
          in
          left ^ " " ^ op ^ " " ^ right)
  | Neg a -> if level > 7 then paren () else "-" ^ (match a.d with Deref _ -> "(" ^ loose a ^ ")" | _ -> atom a)
  | Deref a -> "!" ^ (match a.d with V _ -> atom a | _ -> "(" ^ loose a ^ ")")
  | TupE l -> "(" ^ String.concat ", " (List.map loose l) ^ ")"
  | ListE l -> "[" ^ String.concat ", " (List.map loose l) ^ "]"
  | Range (a, b) ->
      let side = exp_text p ~level:6 ~tail:false ~arms:false in
      "[" ^ side a ^ (if chance p 50 then " ... " else "...") ^ side b ^ "]"
  | Comp (a, quals) ->
      let qual = function Gen (q, s) -> pat_text p q ^ " <- " ^ loose_in_list p s | Cond c -> loose_in_list p c in
      "[" ^ loose_in_list p a ^ " | " ^ String.concat ", " (List.map qual quals) ^ "]"
  | RecE (_, fields) -> "{" ^ String.concat ", " (List.map (fun (f, x) -> f ^ ": " ^ loose x) fields) ^ "}"
  | With (r, fields) ->
      "{" ^ atom r ^ " with " ^ String.concat ", " (List.map (fun (f, x) -> f ^ " = " ^ loose x) fields) ^ "}"
  | Field (r, f) -> (match r.d with V _ | Field _ -> atom r | _ -> "(" ^ loose r ^ ")") ^ "." ^ f
  | Con (c, None) -> qualified p c
  | Con (c, Some a) -> need 8 (fun () -> qualified p c ^ " " ^ atom a)
  | Block (stmts, last) ->
      let closed e = match e.d with Let _ | LetFun _ -> "(" ^ loose e ^ ")" | _ -> loose e in
      let stmt = function Do e -> closed e | Def (q, t, a) -> "let " ^ bind_text p (q, t) ^ " = " ^ loose a in
      let s = "{ " ^ String.concat (";" ^ sep ()) (List.map stmt stmts @ [ closed last ]) ^ " }" in
      if level = 0 || tail then s else "(" ^ s ^ ")"

and loose_in_list p e = exp_text p ~level:0 ~tail:true ~arms:false e

and bind_text p (q, t) =
  match t with None -> pat_text p ~atom:false q | Some t when chance p 50 -> pat_text p (PAnn (q, t))
  | Some t -> pat_text p q ^ " : " ^ ty_text p t

and params_text p params =
  String.concat ""
    (List.map (fun (q, t) -> " " ^ match t with Some t -> pat_text p (PAnn (q, t)) | None -> (match q with PCon (_, None) -> "(" ^ pat_text p q ^ ")" | _ -> pat_text p q)) params)

and equation_text p (d : def) =
  pat_text p (PVar d.name) ^ params_text p d.params
  ^ (match d.result with Some t when d.params <> [] -> " : " ^ ty_text p t | _ -> "")
  ^ " =" ^ (if chance p 30 then "\n  " else " ") ^ exp_text p ~level:0 ~tail:true ~arms:true d.body

and defs_text p defs =
  (if List.exists (fun d -> d.recursive) defs then "let rec " else "let ")
  ^ String.concat (if chance p 50 then "\nand " else " and ") (List.map (equation_text p) defs)

let decls_text p decls =
  let recursive =
    let rec mentions = function
      | Named (n, l) -> List.exists (fun d -> d.tname = n) decls || List.exists mentions l
      | List t | Opt t | Ref t | Arr t | Set t -> mentions t
      | Res (a, b) | Fun (a, b) | Map (a, b) -> mentions a || mentions b
      | Tup l -> List.exists mentions l
      | _ -> false
    in
    List.exists (fun d -> match d.shape with
      | Sum l -> List.exists (fun (_, t) -> match t with Some t -> mentions t | None -> false) l
      | Record l -> List.exists (fun (_, t) -> mentions t) l) decls
  in
  let one d =
    d.tname ^ (match d.tparams with [] -> "" | l -> "<" ^ String.concat ", " l ^ ">") ^ " ="
    ^ (match d.shape with
      | Record l -> " {" ^ String.concat ", " (List.map (fun (f, t) -> f ^ " : " ^ ty_text p t) l) ^ "}"
      | Sum l ->
          let sep = if chance p 50 then "\n  | " else " | " in
          String.concat "" (List.map (fun (c, t) ->
            sep ^ c ^ match t with None -> "" | Some t -> " of " ^ ty_text p ~atom:true t) l))
  in
  (if recursive then "type rec " else "type ")
  ^ String.concat "\nand " (List.map one decls)
  ^ match (List.hd decls).deriving with [] -> "" | l -> " deriving " ^ String.concat ", " l

let rec item_text p item =
  match item with
  | Types decls ->
      List.iter (fun d ->
        Hashtbl.replace p.homes d.tname p.inside;
        match d.shape with
        | Sum l -> List.iter (fun (c, _) -> Hashtbl.replace p.homes c p.inside) l
        | Record _ -> ()) decls;
      decls_text p decls
  | Trait t ->
      let line (m, ty, default) =
        ("  val " ^ m ^ " : " ^ ty_text p ty)
        :: (match default with None -> [] | Some d -> [ "  let " ^ equation_text p d ])
      in
      Hashtbl.replace p.homes t.trname p.inside;
      String.concat "\n" (("trait " ^ t.trname ^ "<a> where") :: List.concat_map line t.methods @ [ "end" ])
  | Impl i ->
      "impl " ^ qualified p i.itrait ^ " for " ^ ty_text p i.itype
      ^ (match i.requires with
        | [] -> ""
        | l -> " requires " ^ String.concat ", " (List.map (fun (t, a) -> qualified p t ^ "<" ^ a ^ ">") l))
      ^ " where\n"
      ^ String.concat "\n" (List.map (fun d -> "  " ^ equation_text p d) i.equations)
      ^ "\nend"
  | Defs defs -> defs_text p defs
  | Value (q, t, e) -> "let " ^ bind_text p (q, t) ^ " = " ^ exp_text p ~level:0 ~tail:true ~arms:true e
  | Module (name, items) | File (name, items) ->
      p.inside <- p.inside @ [ name ];
      let body = List.map (item_text p) items in
      p.inside <- take (List.length p.inside - 1) p.inside;
      "mod " ^ name ^ " where\n" ^ String.concat "\n" body ^ "\nend"
  | Use name ->
      p.used <- String.split_on_char '.' name :: p.used;
      "use " ^ name

(* Where the text of each file of a program but the first starts *)
let file_mark = "//// file "

(* An item, or several in a module, with the names they define *)
type chunk = { text : string; names : string list; within : (string * chunk list) option }

let item_names item =
  let rec pat = function
    | PVar x -> [ x ]
    | PTup l | PList l -> List.concat_map pat l
    | PCon (_, Some p) | PAnn (p, _) -> pat p
    | PCons (a, b) -> pat a @ pat b
    | PRec l -> List.concat_map (fun (_, p) -> pat p) l
    | _ -> []
  in
  match item with
  | Types l -> List.concat_map (fun d -> d.tname :: (match d.shape with Sum l -> List.map fst l | Record _ -> [])) l
  | Trait t -> t.trname :: List.map (fun (m, _, _) -> m) t.methods
  | Defs l -> List.map (fun (d : def) -> d.name) l
  | Value (p, _, _) -> pat p
  | Module (n, _) | File (n, _) -> [ n ]
  | Impl _ | Use _ -> []

(* The words of a text, each as often as it is there; an operator is one too. *)
let count_words counts s =
  let add w = if w <> "" then Hashtbl.replace counts w (1 + Stdlib.Option.value (Hashtbl.find_opt counts w) ~default:0) in
  let letter c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '_' in
  let operator c = String.contains "+-*/<>=&|^!%:@$~?" c in
  let rec go from i =
    let word () = add (String.sub s from (i - from)) in
    if i >= String.length s then word ()
    else if i > from && letter s.[i] = letter s.[from] && operator s.[i] = operator s.[from] then go from (i + 1)
    else (word (); go i (i + 1))
  in
  go 0 0

(** The program as Forge source. The items of a [File] are in a file of their
    own, and so are some of the others, after a line with {!file_mark}. What is
    used only where it is defined can be private. *)
let text ?(style = 0) (program : program) : string =
  let p = { rnd = Random.State.make [| style |]; homes = Hashtbl.create 16; inside = []; used = [] } in
  let rec chunk item =
    match item with
    | Module (name, items) | File (name, items) ->
        p.inside <- p.inside @ [ name ];
        let l = List.map chunk items in
        p.inside <- take (List.length p.inside - 1) p.inside;
        { text = ""; names = [ name ]; within = Some (name, l) }
    | _ ->
        (* Each item has a style of its own, so that leaving one out does not
           change the others. *)
        let p' = { p with rnd = Random.State.make [| style; Hashtbl.hash_param 100 100 item |] } in
        let text = item_text p' item in
        p.used <- p'.used;
        { text; names = item_names item; within = None }
  in
  let items = List.map (fun item -> (item, chunk item)) program in
  let rec count counts c =
    match c.within with Some (n, l) -> count_words counts n; List.iter (count counts) l | None -> count_words counts c.text
  in
  let all = Hashtbl.create 256 in
  List.iter (fun (_, c) -> count all c) items;
  let choice k c = Hashtbl.hash (style, k, c.names) mod 100 in
  (* The text of what is in one module or file *)
  let rec written l =
    let own = Hashtbl.create 64 in
    List.iter (count own) l;
    let one c =
      let hidden = c.names <> [] && choice 1 c < 40 && List.for_all (fun n -> Hashtbl.find_opt own n = Hashtbl.find_opt all n) c.names in
      (if hidden then "private " else "")
      ^ match c.within with Some (n, l) -> "mod " ^ n ^ " where\n" ^ written l ^ "\nend" | None -> c.text
    in
    String.concat "\n" (List.map one l)
  in
  let files = List.filter_map (function File (n, _), c -> Some (n, c) | _ -> None) items in
  let imports names = String.concat "" (List.map (fun n -> Printf.sprintf "import \"%s.forge\" as %s\n" n n) names) in
  let module_files =
    List.mapi (fun i (n, c) ->
      (n, imports (List.map fst (take i files)) ^ match c.within with Some (_, l) -> written l | None -> "")) files
  in
  (* Some runs of the others are in files that are imported without a name. *)
  let others = List.filter_map (function File _, _ -> None | item -> Some item) items in
  let apart = style mod 3 = 0 && List.length others > 2 in
  let names = List.map fst files in
  let rec split k (main, pasted) = function
    | [] -> (List.rev main, List.rev pasted)
    | ((_, c) :: _ as l) when apart && choice 2 c < 25 ->
        let n = 1 + (choice 3 c mod 4) in
        let run = List.map snd (take n l) in
        (* Two files cannot define one name. *)
        let others = List.filter (fun c -> not (List.memq c run)) (List.map snd others) in
        let taken x = List.exists (fun c -> List.mem x c.names) others in
        if List.exists (fun c -> List.exists taken c.names) run then split k (c :: main, pasted) (List.tl l) else
        let name = Printf.sprintf "part%d" k in
        let import = { text = Printf.sprintf "import \"%s\"" name; names = []; within = None } in
        split (k + 1) (import :: main, (name, imports names ^ written run) :: pasted) (drop n l)
    | (_, c) :: l -> split k (c :: main, pasted) l
  in
  let main, pasted = split 1 ([], []) others in
  imports names ^ written main ^ "\n"
  ^ String.concat "" (List.map (fun (n, t) -> Printf.sprintf "%s%s.forge\n%s\n" file_mark n t) (module_files @ pasted))

(** The files of a program, from its text: the first has no name. *)
let files_of (text : string) : (string * string) list =
  let finish name l = (name, String.concat "\n" (List.rev l)) in
  let rec go name l = function
    | [] -> [ finish name l ]
    | line :: rest when String.starts_with ~prefix:file_mark line ->
        let n = String.length file_mark in
        finish name ("" :: l) :: go (String.sub line n (String.length line - n)) [] rest
    | line :: rest -> go name (line :: l) rest
  in
  go "" [] (String.split_on_char '\n' text)

(* -------------------------------------------------------------------------- *)
(* What a program does                                                         *)
(* -------------------------------------------------------------------------- *)

type value =
  | VInt of int64
  | VFloat of float
  | VBool of bool
  | VChar of char
  | VStr of string
  | VUnit
  | VList of value list
  | VTup of value list
  | VRec of string * (string * value) list  (** sorted by name *)
  | VCon of string * value option
  | VFun of (value -> value)
  | VRef of value ref
  | VArr of value array
  | VMap of (value * value) list
  | VSet of value list

exception Error of string  (** the program stops with this run-time error *)

exception Discard  (** too long, or what it does is not specified *)

module Env = Stdlib.Map.Make (String)

type world = {
  out : Buffer.t;
  mutable steps : int;
  types : (string, decl) Hashtbl.t;
  ctors : (string, decl * int * ty option) Hashtbl.t;
  impls : (string * string, value Env.t) Hashtbl.t;  (** trait and type *)
  defaults : (string, (string * int * value option) list) Hashtbl.t;
}

let tick w = w.steps <- w.steps - 1; if w.steps < 0 then raise Discard

let head = function
  | VInt _ -> "Int" | VFloat _ -> "Float" | VBool _ -> "Bool" | VChar _ -> "Char" | VStr _ -> "String"
  | VUnit -> "Unit" | VList _ -> "List" | VTup l -> "Tuple" ^ string_of_int (List.length l)
  | VRec (n, _) -> n | VFun _ -> "->" | VRef _ -> "Ref" | VArr _ -> "Array" | VMap _ -> "Map" | VSet _ -> "Set"
  | VCon (("None" | "Some"), _) -> "Option" | VCon (("Ok" | "Err"), _) -> "Result"
  | VCon (("LT" | "EQ" | "GT"), _) -> "Ordering"
  | VCon (c, _) -> "?" ^ c

let head w v =
  match head v with
  | s when s.[0] = '?' -> (let d, _, _ = Hashtbl.find w.ctors (String.sub s 1 (String.length s - 1)) in d.tname)
  | s -> s

let ty_head = function
  | Int -> "Int" | Float -> "Float" | Bool -> "Bool" | Char -> "Char" | Str -> "String" | Unit -> "Unit"
  | Ordering -> "Ordering" | List _ -> "List" | Opt _ -> "Option" | Res _ -> "Result"
  | Tup l -> "Tuple" ^ string_of_int (List.length l) | Fun _ -> "->" | Named (n, _) -> n | Ref _ -> "Ref"
  | Arr _ -> "Array" | Map _ -> "Map" | Set _ -> "Set" | Var a -> a

let ctor_index w c =
  match c with
  | "None" | "Ok" | "LT" -> 0
  | "Some" | "Err" | "EQ" -> 1
  | "GT" -> 2
  | _ -> let _, i, _ = Hashtbl.find w.ctors c in i

let apply f x = match f with VFun f -> f x | _ -> failwith "apply"
let ordering n = VCon ((if n < 0 then "LT" else if n = 0 then "EQ" else "GT"), None)
let of_ordering = function VCon ("LT", _) -> -1 | VCon ("EQ", _) -> 0 | VCon ("GT", _) -> 1 | _ -> failwith "ordering"
let truth = function VBool b -> b | _ -> failwith "truth"

let entries_as_lists m = VList (List.map (fun (k, v) -> VTup [ k; v ]) m)

let own w trait v name = Stdlib.Option.bind (Hashtbl.find_opt w.impls (trait, head w v)) (Env.find_opt name)

let rec equal w a b =
  tick w;
  match own w "Eq" a "==" with
  | Some f -> truth (apply (apply f a) b)
  | None -> (
      match (a, b) with
      | VInt a, VInt b -> Int64.equal a b
      | VFloat a, VFloat b -> a = b
      | VBool a, VBool b -> a = b
      | VChar a, VChar b -> a = b
      | VStr a, VStr b -> String.equal a b
      | VUnit, VUnit -> true
      | VList a, VList b | VTup a, VTup b | VSet a, VSet b -> equals w a b
      | VRec (_, a), VRec (_, b) -> equals w (List.map snd a) (List.map snd b)
      | VCon (c, x), VCon (d, y) -> (
          String.equal c d && match (x, y) with Some x, Some y -> equal w x y | _ -> true)
      | VRef a, VRef b -> equal w !a !b
      | VArr a, VArr b -> equals w (Array.to_list a) (Array.to_list b)
      | VMap a, VMap b -> equal w (entries_as_lists a) (entries_as_lists b)
      | _ -> failwith "equal")

and equals w a b =
  match (a, b) with [], [] -> true | x :: a, y :: b -> equal w x y && equals w a b | _ -> false

let rec compare_values w a b =
  tick w;
  match own w "Ord" a "compare" with
  | Some f -> of_ordering (apply (apply f a) b)
  | None -> (
      match (a, b) with
      | VInt a, VInt b -> Int64.compare a b
      | VFloat a, VFloat b -> Float.compare (a +. 0.0) (b +. 0.0)
      | VBool a, VBool b -> Bool.compare a b
      | VChar a, VChar b -> Char.compare a b
      | VStr a, VStr b -> String.compare a b
      | VUnit, VUnit -> 0
      | VList a, VList b | VTup a, VTup b | VSet a, VSet b -> compare_lists w a b
      | VRec (_, a), VRec (_, b) -> compare_lists w (List.map snd a) (List.map snd b)
      | VCon (c, x), VCon (d, y) -> (
          match Int.compare (ctor_index w c) (ctor_index w d) with
          | 0 -> ( match (x, y) with Some x, Some y -> compare_values w x y | _ -> 0)
          | n -> n)
      | VRef a, VRef b -> compare_values w !a !b
      | VArr a, VArr b -> compare_lists w (Array.to_list a) (Array.to_list b)
      | VMap a, VMap b -> compare_values w (entries_as_lists a) (entries_as_lists b)
      | _ -> failwith "compare")

and compare_lists w a b =
  match (a, b) with
  | [], [] -> 0
  | [], _ -> -1
  | _, [] -> 1
  | x :: a, y :: b -> ( match compare_values w x y with 0 -> compare_lists w a b | n -> n)

let float_show x =
  if Float.is_nan x then "nan"
  else if x = Float.infinity then "inf"
  else if x = Float.neg_infinity then "-inf"
  else if Float.is_integer x && Float.abs x < 1e16 then Printf.sprintf "%.1f" x
  else
    let rec go n = let s = Printf.sprintf "%.*g" n x in if n = 17 || float_of_string s = x then s else go (n + 1) in
    let s = go 1 in
    if String.exists (fun c -> c = '.' || c = 'e') s then s else s ^ ".0"

let has_space s = String.contains s ' '

let rec show w v =
  tick w;
  let s =
    match own w "Show" v "show" with
    | Some f -> ( match apply f v with VStr s -> s | _ -> failwith "show")
    | None -> (
        match v with
        | VInt n -> Int64.to_string n
        | VFloat x -> float_show x
        | VBool b -> string_of_bool b
        | VChar c -> String.make 1 c
        | VStr s -> s
        | VUnit -> "()"
        | VList l -> "[" ^ shows w l ^ "]"
        | VTup l -> "(" ^ shows w l ^ ")"
        | VRec (n, fields) ->
            let d = Hashtbl.find w.types n in
            let order = match d.shape with Record l -> List.map fst l | Sum _ -> failwith "record" in
            "{ " ^ String.concat ", " (List.map (fun f -> f ^ ": " ^ show w (List.assoc f fields)) order) ^ " }"
        | VCon (c, None) -> c
        | VCon ((("Some" | "Ok" | "Err") as c), Some x) -> c ^ " " ^ argument w `Any x
        | VCon (c, Some x) -> (
            let _, _, t = Hashtbl.find w.ctors c in
            c ^ " " ^ argument w (match t with Some (Var _) -> `Any | _ -> `Known) x)
        | VRef r -> "ref " ^ argument w `Any !r
        | VArr a -> "Array [" ^ shows w (Array.to_list a) ^ "]"
        | VSet l -> "Set [" ^ shows w l ^ "]"
        | VMap m -> "{" ^ String.concat ", " (List.map (fun (k, v) -> let k = show w k in k ^ ": " ^ show w v) m) ^ "}"
        | VFun _ -> failwith "show")
  in
  if String.length s > 20000 then raise Discard;
  s

and shows w l = String.concat ", " (List.map (show w) l)

(* What a constructor holds is in parentheses if it is more than one word: a
   text never is. *)
and argument w known v =
  let s = show w v in
  let first = if s = "" then ' ' else s.[0] in
  match v with
  | VStr _ | VChar _ -> s
  | _ ->
      let more =
        match known with
        | `Any -> (first >= 'A' && first <= 'Z') || (String.length s >= 4 && String.sub s 0 4 = "ref ")
        | `Known -> not (List.mem first [ '('; '['; '{' ])
      in
      if more && has_space s then "(" ^ s ^ ")" else s

(* The functions of the library. *)

let fun1 f = VFun f
let fun2 f = VFun (fun a -> VFun (fun b -> f a b))
let fun3 f = VFun (fun a -> VFun (fun b -> VFun (fun c -> f a b c)))
let int_of v = match v with VInt n -> n | _ -> failwith "int"
let small v = let n = int_of v in if Int64.abs n > 1_000_000L || n = Int64.min_int then (if n > 0L then 1_000_000 else -1_000_000) else Int64.to_int n
let str_of = function VStr s -> s | _ -> failwith "string"
let list_of = function VList l -> l | _ -> failwith "list"
let map_of = function VMap m -> m | _ -> failwith "map"
let set_of = function VSet m -> m | _ -> failwith "set"
let some v = VCon ("Some", Some v)
let none = VCon ("None", None)
let ok v = VCon ("Ok", Some v)
let err v = VCon ("Err", Some v)
let option = function None -> none | Some v -> some v
let num n = VInt (Int64.of_int n)

let text_of w s = tick w; if String.length s > 20000 then raise Discard; VStr s
let many w l = if List.compare_length_with l 2000 > 0 then raise Discard; w.steps <- w.steps - List.length l; l

let rec insert w k v = function
  | [] -> [ (k, v) ]
  | (k', v') :: rest -> (
      match compare_values w k k' with
      | 0 -> (k, v) :: rest
      | n when n < 0 -> (k, v) :: (k', v') :: rest
      | _ -> (k', v') :: insert w k v rest)

let lookup w k m = Stdlib.Option.map snd (List.find_opt (fun (k', _) -> compare_values w k k' = 0) m)
let remove w k m = List.filter (fun (k', _) -> compare_values w k k' <> 0) m
let as_map l = List.map (fun x -> (x, VUnit)) l
let as_set m = VSet (List.map fst m)
let set_insert w x s = List.map fst (insert w x VUnit (as_map s))
let set_has w x s = lookup w x (as_map s) <> None

let find_part part s =
  let n = String.length part and m = String.length s in
  let rec go i = if i + n > m then None else if String.sub s i n = part then Some i else go (i + 1) in
  go 0

let rec split sep s =
  if sep = "" then List.map (String.make 1) (List.of_seq (String.to_seq s))
  else
    match find_part sep s with
    | None -> [ s ]
    | Some i ->
        let after = i + String.length sep in
        String.sub s 0 i :: split sep (String.sub s after (String.length s - after))

let slice s start len =
  let n = Int64.of_int (String.length s) in
  let clamp x = if x < 0L then 0L else if x > n then n else x in
  let a = clamp start in
  let len = if len < 0L then 0L else len in
  let len = if len > Int64.sub n a then Int64.sub n a else len in
  String.sub s (Int64.to_int a) (Int64.to_int len)

let is_space c = List.mem c [ ' '; '\n'; '\t'; '\r' ]

let words s =
  let b = String.map (fun c -> if is_space c then ' ' else c) s in
  List.filter (fun x -> x <> "") (String.split_on_char ' ' b)

let trim s =
  let n = String.length s in
  let i = ref 0 and j = ref n in
  while !i < n && is_space s.[!i] do incr i done;
  while !j > !i && is_space s.[!j - 1] do decr j done;
  String.sub s !i (!j - !i)

let to_int s =
  let digits = if String.length s > 0 && s.[0] = '-' then String.sub s 1 (String.length s - 1) else s in
  if digits = "" || String.exists (fun c -> c < '0' || c > '9') digits then None
  else
    (* Int64.of_string_opt takes "0u..." and such, but not after this test. *)
    Stdlib.Option.bind (Some s) (fun s ->
        let n = String.length digits in
        let rec strip i = if i < n - 1 && digits.[i] = '0' then strip (i + 1) else i in
        let d = String.sub digits (strip 0) (n - strip 0) in
        Int64.of_string_opt (if s.[0] = '-' then "-" ^ d else d))

type cap = Show | Ord | Eqm | Cmp | Can of string | Has of (string * ty) list

(* Name, what the type variables must be able to do, type, and meaning. Type
   variables start with a quote. *)
let library : (string * (string * cap list) list * ty * (world -> value)) list =
  let a = Var "'a" and b = Var "'b" and c = Var "'c" and e = Var "'e" in
  let rec fn args r = match args with [] -> r | t :: args -> Fun (t, fn args r) in
  let bool b = VBool b in
  let mem f = fun w -> fun2 (fun x l -> f w x l) in
  let ap2 f x y = apply (apply f x) y in
  let sort w cmp l = ignore w; List.stable_sort cmp l in
  let sorting f x y = of_ordering (ap2 f x y) in
  let append w =
    fun2 (fun x y -> match (x, y) with
      | VStr a, VStr b -> text_of w (a ^ b)
      | x, y -> VList (many w (list_of x @ list_of y))) in
  let print w s = Buffer.add_string w.out s; if Buffer.length w.out > 200000 then raise Discard in
  let kind f = fun _ -> fun1 (function VChar c -> bool (f c) | _ -> failwith "char") in
  let on_text f = fun w -> fun1 (fun s -> text_of w (f (str_of s))) in
  let index a i = let i = int_of i in if i < 0L || i >= Int64.of_int (Array.length a) then raise (Error "index") else Int64.to_int i in
  let arr = function VArr a -> a | _ -> failwith "array" in
  [
    ("print", [], fn [ Str ] Unit, fun w -> fun1 (fun s -> print w (str_of s); VUnit));
    ("println", [ ("'a", [ Show ]) ], fn [ a ] Unit, fun w -> fun1 (fun x -> print w (show w x ^ "\n"); VUnit));
    ("show", [ ("'a", [ Show ]) ], fn [ a ] Str, fun w -> fun1 (fun x -> VStr (show w x)));
    ("int_to_str", [], fn [ Int ] Str, fun _ -> fun1 (fun n -> VStr (Int64.to_string (int_of n))));
    ("int_to_float", [], fn [ Int ] Float, fun _ -> fun1 (fun n -> VFloat (Int64.to_float (int_of n))));
    ( "float_to_int", [], fn [ Float ] Int, fun _ ->
      fun1 (function
        | VFloat x ->
            VInt (if Float.is_nan x then 0L else if x >= 9223372036854775808.0 then Int64.max_int
                  else if x <= -9223372036854775808.0 then Int64.min_int else Int64.of_float x)
        | _ -> failwith "float") );
    ("float_to_str", [], fn [ Float ] Str, fun w -> fun1 (fun x -> VStr (show w x)));
    ("sqrt", [], fn [ Float ] Float, fun _ -> fun1 (function VFloat x -> VFloat (sqrt x) | _ -> failwith "float"));
    ("char_to_int", [], fn [ Char ] Int, fun _ -> fun1 (function VChar c -> num (Char.code c) | _ -> failwith "char"));
    ( "int_to_char", [], fn [ Int ] Char, fun _ ->
      fun1 (fun n -> let n = int_of n in if n < 0L || n > 255L then raise (Error "character code") else VChar (Char.chr (Int64.to_int n))) );
    ("char_to_str", [], fn [ Char ] Str, fun w -> fun1 (fun c -> VStr (show w c)));
    ("str_to_int", [], fn [ Str ] (Opt Int), fun _ -> fun1 (fun s -> option (Stdlib.Option.map (fun n -> VInt n) (to_int (str_of s)))));
    ("abs", [], fn [ Int ] Int, fun _ -> fun1 (fun n -> VInt (Int64.abs (int_of n))));
    ("not", [], fn [ Bool ] Bool, fun _ -> fun1 (fun b -> bool (not (truth b))));
    ("min", [ ("'a", [ Ord ]) ], fn [ a; a ] a, fun w -> fun2 (fun x y -> if compare_values w y x < 0 then y else x));
    ("max", [ ("'a", [ Ord ]) ], fn [ a; a ] a, fun w -> fun2 (fun x y -> if compare_values w y x > 0 then y else x));
    ("compare", [ ("'a", [ Ord ]) ], fn [ a; a ] Ordering, fun w -> fun2 (fun x y -> ordering (compare_values w x y)));
    (* strings *)
    ("str_length", [], fn [ Str ] Int, fun _ -> fun1 (fun s -> num (String.length (str_of s))));
    ("str_slice", [], fn [ Str; Int; Int ] Str, fun _ -> fun3 (fun s i n -> VStr (slice (str_of s) (int_of i) (int_of n))));
    ("string_to_list", [], fn [ Str ] (List Char), fun w ->
      fun1 (fun s -> VList (many w (List.map (fun c -> VChar c) (List.of_seq (String.to_seq (str_of s)))))));
    ("string_of_list", [], fn [ List Char ] Str, fun w ->
      fun1 (fun l -> text_of w (String.concat "" (List.map (function VChar c -> String.make 1 c | _ -> failwith "char") (list_of l)))));
    ("split", [], fn [ Str; Str ] (List Str), fun w -> fun2 (fun sep s -> VList (many w (List.map (fun s -> VStr s) (split (str_of sep) (str_of s))))));
    ("join", [], fn [ Str; List Str ] Str, fun w -> fun2 (fun sep l -> text_of w (String.concat (str_of sep) (List.map str_of (list_of l)))));
    ("words", [], fn [ Str ] (List Str), fun _ -> fun1 (fun s -> VList (List.map (fun s -> VStr s) (words (str_of s)))));
    ( "lines", [], fn [ Str ] (List Str), fun w ->
      fun1 (fun s ->
        let l = match List.rev (split "\n" (str_of s)) with "" :: l -> List.rev l | l -> List.rev l in
        VList (many w (List.map (fun s -> VStr s) l))) );
    ("trim", [], fn [ Str ] Str, on_text trim);
    ("replace", [], fn [ Str; Str; Str ] Str, fun w -> fun3 (fun o n s -> text_of w (String.concat (str_of n) (split (str_of o) (str_of s)))));
    ("starts_with", [], fn [ Str; Str ] Bool, fun _ -> fun2 (fun p s -> bool (String.starts_with ~prefix:(str_of p) (str_of s))));
    ("ends_with", [], fn [ Str; Str ] Bool, fun _ -> fun2 (fun p s -> bool (String.ends_with ~suffix:(str_of p) (str_of s))));
    ("str_contains", [], fn [ Str; Str ] Bool, fun _ -> fun2 (fun p s -> bool (find_part (str_of p) (str_of s) <> None)));
    ("str_find", [], fn [ Str; Str ] (Opt Int), fun _ -> fun2 (fun p s -> option (Stdlib.Option.map num (find_part (str_of p) (str_of s)))));
    ("to_upper", [], fn [ Str ] Str, on_text String.uppercase_ascii);
    ("to_lower", [], fn [ Str ] Str, on_text String.lowercase_ascii);
    ("is_digit", [], fn [ Char ] Bool, kind (fun c -> c >= '0' && c <= '9'));
    ("is_letter", [], fn [ Char ] Bool, kind (fun c -> (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')));
    ("is_space", [], fn [ Char ] Bool, kind is_space);
    (* lists *)
    ("list_length", [ ("'a", []) ], fn [ List a ] Int, fun _ -> fun1 (fun l -> num (List.length (list_of l))));
    ("list_head", [ ("'a", []) ], fn [ List a ] a, fun _ -> fun1 (fun l -> match list_of l with [] -> raise (Error "head") | x :: _ -> x));
    ("list_tail", [ ("'a", []) ], fn [ List a ] (List a), fun _ -> fun1 (fun l -> match list_of l with [] -> raise (Error "tail") | _ :: l -> VList l));
    ( "list_nth", [ ("'a", []) ], fn [ List a; Int ] a, fun _ ->
      fun2 (fun l i -> let a = Array.of_list (list_of l) in a.(index a i)) );
    ("map", [ ("'a", []); ("'b", []) ], fn [ fn [ a ] b; List a ] (List b), fun _ -> fun2 (fun f l -> VList (List.map (apply f) (list_of l))));
    ("filter", [ ("'a", []) ], fn [ fn [ a ] Bool; List a ] (List a), fun _ -> fun2 (fun f l -> VList (List.filter (fun x -> truth (apply f x)) (list_of l))));
    ("reduce_left", [ ("'a", []); ("'b", []) ], fn [ fn [ b; a ] b; b; List a ] b, fun _ -> fun3 (fun f z l -> List.fold_left (ap2 f) z (list_of l)));
    ("reduce_right", [ ("'a", []); ("'b", []) ], fn [ fn [ a; b ] b; List a; b ] b, fun _ -> fun3 (fun f l z -> List.fold_right (ap2 f) (list_of l) z));
    ("reverse", [ ("'a", []) ], fn [ List a ] (List a), fun _ -> fun1 (fun l -> VList (List.rev (list_of l))));
    ("sum", [], fn [ List Int ] Int, fun _ -> fun1 (fun l -> VInt (List.fold_left (fun n x -> Int64.add n (int_of x)) 0L (list_of l))));
    ("product", [], fn [ List Int ] Int, fun _ -> fun1 (fun l -> VInt (List.fold_left (fun n x -> Int64.mul n (int_of x)) 1L (list_of l))));
    ("sort", [ ("'a", [ Ord ]) ], fn [ List a ] (List a), fun w -> fun1 (fun l -> VList (sort w (compare_values w) (list_of l))));
    ("concat", [ ("'a", []) ], fn [ List (List a) ] (List a), fun w -> fun1 (fun l -> VList (many w (List.concat_map list_of (list_of l)))));
    ("flat_map", [ ("'a", []); ("'b", []) ], fn [ fn [ a ] (List b); List a ] (List b), fun w -> fun2 (fun f l -> VList (many w (List.concat (List.map (fun x -> list_of (apply f x)) (list_of l))))));
    ("for_each", [ ("'a", []) ], fn [ fn [ a ] Unit; List a ] Unit, fun _ -> fun2 (fun f l -> List.iter (fun x -> ignore (apply f x)) (list_of l); VUnit));
    ("take", [ ("'a", []) ], fn [ Int; List a ] (List a), fun _ -> fun2 (fun n l -> VList (take (small n) (list_of l))));
    ("drop", [ ("'a", []) ], fn [ Int; List a ] (List a), fun _ -> fun2 (fun n l -> VList (drop (small n) (list_of l))));
    ( "take_while", [ ("'a", []) ], fn [ fn [ a ] Bool; List a ] (List a), fun _ ->
      fun2 (fun f l -> let rec go = function x :: l when truth (apply f x) -> x :: go l | _ -> [] in VList (go (list_of l))) );
    ( "drop_while", [ ("'a", []) ], fn [ fn [ a ] Bool; List a ] (List a), fun _ ->
      fun2 (fun f l -> let rec go = function x :: l when truth (apply f x) -> go l | l -> l in VList (go (list_of l))) );
    ( "zip", [ ("'a", []); ("'b", []) ], fn [ List a; List b ] (List (Tup [ a; b ])), fun _ ->
      fun2 (fun l m -> let rec go = function x :: l, y :: m -> VTup [ x; y ] :: go (l, m) | _ -> [] in VList (go (list_of l, list_of m))) );
    ( "zip_with", [ ("'a", []); ("'b", []); ("'c", []) ], fn [ fn [ a; b ] c; List a; List b ] (List c), fun _ ->
      fun3 (fun f l m -> let rec go = function x :: l, y :: m -> let z = ap2 f x y in z :: go (l, m) | _ -> [] in VList (go (list_of l, list_of m))) );
    ("enumerate", [ ("'a", []) ], fn [ List a ] (List (Tup [ Int; a ])), fun _ -> fun1 (fun l -> VList (List.mapi (fun i x -> VTup [ num i; x ]) (list_of l))));
    ( "replicate", [ ("'a", []) ], fn [ Int; a ] (List a), fun w ->
      fun2 (fun n x -> let n = small n in if n > 2000 then raise Discard; VList (many w (List.init (max 0 n) (fun _ -> x)))) );
    ("any", [ ("'a", []) ], fn [ fn [ a ] Bool; List a ] Bool, fun _ -> fun2 (fun f l -> bool (List.exists (fun x -> truth (apply f x)) (list_of l))));
    ("all", [ ("'a", []) ], fn [ fn [ a ] Bool; List a ] Bool, fun _ -> fun2 (fun f l -> bool (List.for_all (fun x -> truth (apply f x)) (list_of l))));
    ("find", [ ("'a", []) ], fn [ fn [ a ] Bool; List a ] (Opt a), fun _ -> fun2 (fun f l -> option (List.find_opt (fun x -> truth (apply f x)) (list_of l))));
    ("contains", [ ("'a", [ Cmp ]) ], fn [ a; List a ] Bool, mem (fun w x l -> bool (List.exists (fun y -> equal w x y) (list_of l))));
    ( "partition", [ ("'a", []) ], fn [ fn [ a ] Bool; List a ] (Tup [ List a; List a ]), fun _ ->
      fun2 (fun f l ->
        let l = list_of l in
        let yes = List.filter (fun x -> truth (apply f x)) l in
        let no = List.filter (fun x -> not (truth (apply f x))) l in
        VTup [ VList yes; VList no ]) );
    ("maximum", [ ("'a", [ Ord ]) ], fn [ List a ] (Opt a), fun w ->
      fun1 (fun l -> match list_of l with [] -> none | x :: l -> some (List.fold_left (fun a b -> if compare_values w b a > 0 then b else a) x l)));
    ("minimum", [ ("'a", [ Ord ]) ], fn [ List a ] (Opt a), fun w ->
      fun1 (fun l -> match list_of l with [] -> none | x :: l -> some (List.fold_left (fun a b -> if compare_values w b a < 0 then b else a) x l)));
    ("with_default", [ ("'a", []) ], fn [ a; Opt a ] a, fun _ -> fun2 (fun d o -> match o with VCon (_, Some x) -> x | _ -> d));
    ("tuple_fst", [ ("'a", []); ("'b", []) ], fn [ Tup [ a; b ] ] a, fun _ -> fun1 (function VTup (x :: _) -> x | _ -> failwith "pair"));
    ("tuple_snd", [ ("'a", []); ("'b", []) ], fn [ Tup [ a; b ] ] b, fun _ -> fun1 (function VTup [ _; x ] -> x | _ -> failwith "pair"));
    (* options and results *)
    ("fmap", [ ("'a", []); ("'b", []) ], fn [ fn [ a ] b; Opt a ] (Opt b), fun _ ->
      fun2 (fun f x -> match x with VCon ((("Some" | "Ok") as c), Some v) -> VCon (c, Some (apply f v)) | x -> x));
    ("bind", [ ("'a", []); ("'b", []) ], fn [ Opt a; fn [ a ] (Opt b) ] (Opt b), fun _ ->
      fun2 (fun x f -> match x with VCon (("Some" | "Ok"), Some v) -> apply f v | x -> x));
    (">>=", [ ("'a", []); ("'b", []) ], fn [ Opt a; fn [ a ] (Opt b) ] (Opt b), fun _ ->
      fun2 (fun x f -> match x with VCon (("Some" | "Ok"), Some v) -> apply f v | x -> x));
    ("<|>", [ ("'a", []) ], fn [ Opt a; Opt a ] (Opt a), fun _ -> fun2 (fun x y -> match x with VCon ("Some", _) -> x | _ -> y));
    ("fmap", [ ("'a", []); ("'b", []); ("'e", []) ], fn [ fn [ a ] b; Res (e, a) ] (Res (e, b)), fun _ ->
      fun2 (fun f x -> match x with VCon ((("Some" | "Ok") as c), Some v) -> VCon (c, Some (apply f v)) | x -> x));
    (">>=", [ ("'a", []); ("'b", []); ("'e", []) ], fn [ Res (e, a); fn [ a ] (Res (e, b)) ] (Res (e, b)), fun _ ->
      fun2 (fun x f -> match x with VCon (("Some" | "Ok"), Some v) -> apply f v | x -> x));
    ("Result.map", [ ("'a", []); ("'b", []); ("'e", []) ], fn [ fn [ a ] b; Res (e, a) ] (Res (e, b)), fun _ ->
      fun2 (fun f x -> match x with VCon ("Ok", Some v) -> ok (apply f v) | x -> x));
    ("Result.map_error", [ ("'a", []); ("'b", []); ("'e", []) ], fn [ fn [ e ] b; Res (e, a) ] (Res (b, a)), fun _ ->
      fun2 (fun f x -> match x with VCon ("Err", Some v) -> err (apply f v) | x -> x));
    ("Result.with_default", [ ("'a", []); ("'e", []) ], fn [ a; Res (e, a) ] a, fun _ -> fun2 (fun d x -> match x with VCon ("Ok", Some v) -> v | _ -> d));
    ("Result.from_option", [ ("'a", []); ("'e", []) ], fn [ e; Opt a ] (Res (e, a)), fun _ -> fun2 (fun e x -> match x with VCon ("Some", Some v) -> ok v | _ -> err e));
    ("Result.to_option", [ ("'a", []); ("'e", []) ], fn [ Res (e, a) ] (Opt a), fun _ -> fun1 (function VCon ("Ok", Some v) -> some v | _ -> none));
    ( "Result.all", [ ("'a", []); ("'e", []) ], fn [ List (Res (e, a)) ] (Res (e, List a)), fun _ ->
      fun1 (fun l ->
        let rec go acc = function VCon ("Ok", Some v) :: l -> go (v :: acc) l | (VCon _ as e) :: _ -> e | _ -> ok (VList (List.rev acc)) in
        go [] (list_of l)) );
    ("++", [], fn [ Str; Str ] Str, append);
    ("++", [ ("'a", []) ], fn [ List a; List a ] (List a), append);
    ("mappend", [ ("'a", []) ], fn [ Opt a; Opt a ] (Opt a), fun _ -> fun2 (fun x y -> match x with VCon ("Some", _) -> x | _ -> y));
    ("::", [ ("'a", []) ], fn [ a; List a ] (List a), fun w -> fun2 (fun x l -> VList (many w (x :: list_of l))));
    (* maps and sets *)
    ("Map.empty", [ ("'a", []); ("'b", []) ], Map (a, b), fun _ -> VMap []);
    ("Map.from_list", [ ("'a", [ Ord ]); ("'b", []) ], fn [ List (Tup [ a; b ]) ] (Map (a, b)), fun w ->
      fun1 (fun l -> VMap (List.fold_left (fun m e -> match e with VTup [ k; v ] -> insert w k v m | _ -> failwith "entry") [] (list_of l))));
    ("Map.get", [ ("'a", [ Ord ]); ("'b", []) ], fn [ a; Map (a, b) ] (Opt b), fun w -> fun2 (fun k m -> option (lookup w k (map_of m))));
    ("Map.has", [ ("'a", [ Ord ]); ("'b", []) ], fn [ a; Map (a, b) ] Bool, fun w -> fun2 (fun k m -> bool (lookup w k (map_of m) <> None)));
    ("Map.insert", [ ("'a", [ Ord ]); ("'b", []) ], fn [ a; b; Map (a, b) ] (Map (a, b)), fun w -> fun3 (fun k v m -> VMap (insert w k v (map_of m))));
    ("Map.remove", [ ("'a", [ Ord ]); ("'b", []) ], fn [ a; Map (a, b) ] (Map (a, b)), fun w -> fun2 (fun k m -> VMap (remove w k (map_of m))));
    ("Map.update", [ ("'a", [ Ord ]); ("'b", []) ], fn [ a; fn [ Opt b ] b; Map (a, b) ] (Map (a, b)), fun w ->
      fun3 (fun k f m -> let m = map_of m in VMap (insert w k (apply f (option (lookup w k m))) m)));
    ("Map.size", [ ("'a", []); ("'b", []) ], fn [ Map (a, b) ] Int, fun _ -> fun1 (fun m -> num (List.length (map_of m))));
    ("Map.keys", [ ("'a", []); ("'b", []) ], fn [ Map (a, b) ] (List a), fun _ -> fun1 (fun m -> VList (List.map fst (map_of m))));
    ("Map.values", [ ("'a", []); ("'b", []) ], fn [ Map (a, b) ] (List b), fun _ -> fun1 (fun m -> VList (List.map snd (map_of m))));
    ("Map.to_list", [ ("'a", []); ("'b", []) ], fn [ Map (a, b) ] (List (Tup [ a; b ])), fun _ -> fun1 (fun m -> entries_as_lists (map_of m)));
    ("Map.fold", [ ("'a", []); ("'b", []); ("'c", []) ], fn [ fn [ c; a; b ] c; c; Map (a, b) ] c, fun _ ->
      fun3 (fun f z m -> List.fold_left (fun z (k, v) -> apply (ap2 f z k) v) z (map_of m)));
    ("Set.empty", [ ("'a", []) ], Set a, fun _ -> VSet []);
    ("Set.from_list", [ ("'a", [ Ord ]) ], fn [ List a ] (Set a), fun w -> fun1 (fun l -> VSet (List.fold_left (fun s x -> set_insert w x s) [] (list_of l))));
    ("Set.to_list", [ ("'a", []) ], fn [ Set a ] (List a), fun _ -> fun1 (fun s -> VList (set_of s)));
    ("Set.has", [ ("'a", [ Ord ]) ], fn [ a; Set a ] Bool, fun w -> fun2 (fun x s -> bool (set_has w x (set_of s))));
    ("Set.insert", [ ("'a", [ Ord ]) ], fn [ a; Set a ] (Set a), fun w -> fun2 (fun x s -> VSet (set_insert w x (set_of s))));
    ("Set.remove", [ ("'a", [ Ord ]) ], fn [ a; Set a ] (Set a), fun w -> fun2 (fun x s -> as_set (remove w x (as_map (set_of s)))));
    ("Set.size", [ ("'a", []) ], fn [ Set a ] Int, fun _ -> fun1 (fun s -> num (List.length (set_of s))));
    (* Of two equal elements that are not the same, the manual does not say
       which one stays: see [only_plain]. *)
    ("Set.union", [ ("'a", [ Ord ]) ], fn [ Set a; Set a ] (Set a), fun w -> fun2 (fun s t -> VSet (List.fold_left (fun s x -> set_insert w x s) (set_of s) (set_of t))));
    ("Set.intersection", [ ("'a", [ Ord ]) ], fn [ Set a; Set a ] (Set a), fun w -> fun2 (fun s t -> VSet (List.filter (fun x -> set_has w x (set_of t)) (set_of s))));
    ("Set.difference", [ ("'a", [ Ord ]) ], fn [ Set a; Set a ] (Set a), fun w -> fun2 (fun s t -> VSet (List.filter (fun x -> not (set_has w x (set_of t))) (set_of s))));
    ("Set.is_subset", [ ("'a", [ Ord ]) ], fn [ Set a; Set a ] Bool, fun w -> fun2 (fun s t -> bool (List.for_all (fun x -> set_has w x (set_of t)) (set_of s))));
    ("Set.fold", [ ("'a", []); ("'b", []) ], fn [ fn [ b; a ] b; b; Set a ] b, fun _ -> fun3 (fun f z s -> List.fold_left (ap2 f) z (set_of s)));
    (* references and arrays *)
    ("ref", [ ("'a", []) ], fn [ a ] (Ref a), fun _ -> fun1 (fun x -> VRef (ref x)));
    ( "Array.make", [ ("'a", []) ], fn [ Int; a ] (Arr a), fun w ->
      fun2 (fun n x -> let n = small n in if n < 0 then raise (Error "length") else if n > 2000 then raise Discard else (w.steps <- w.steps - n; VArr (Array.make n x))) );
    ( "Array.init", [ ("'a", []) ], fn [ Int; fn [ Int ] a ] (Arr a), fun w ->
      fun2 (fun n f -> let n = small n in if n < 0 then raise (Error "length") else if n > 2000 then raise Discard else (w.steps <- w.steps - n; VArr (Array.init n (fun i -> apply f (num i))))) );
    ("Array.from_list", [ ("'a", []) ], fn [ List a ] (Arr a), fun _ -> fun1 (fun l -> VArr (Array.of_list (list_of l))));
    ("Array.to_list", [ ("'a", []) ], fn [ Arr a ] (List a), fun _ -> fun1 (fun a -> VList (Array.to_list (arr a))));
    ("Array.length", [ ("'a", []) ], fn [ Arr a ] Int, fun _ -> fun1 (fun a -> num (Array.length (arr a))));
    ("Array.get", [ ("'a", []) ], fn [ Arr a; Int ] a, fun _ -> fun2 (fun a i -> let a = arr a in a.(index a i)));
    ("Array.set", [ ("'a", []) ], fn [ Arr a; Int; a ] Unit, fun _ -> fun3 (fun a i x -> let a = arr a in a.(index a i) <- x; VUnit));
    ("Array.copy", [ ("'a", []) ], fn [ Arr a ] (Arr a), fun _ -> fun1 (fun a -> VArr (Array.copy (arr a))));
    ("Array.map", [ ("'a", []); ("'b", []) ], fn [ fn [ a ] b; Arr a ] (Arr b), fun _ -> fun2 (fun f a -> let a = arr a in VArr (Array.init (Array.length a) (fun i -> apply f a.(i)))));
    ("Array.fold", [ ("'a", []); ("'b", []) ], fn [ fn [ b; a ] b; b; Arr a ] b, fun _ ->
      fun3 (fun f z a -> let a = arr a in let z = ref z in Array.iteri (fun i _ -> z := ap2 f !z a.(i)) a; !z));
    ("Array.for_each", [ ("'a", []) ], fn [ fn [ a ] Unit; Arr a ] Unit, fun _ ->
      fun2 (fun f a -> let a = arr a in Array.iteri (fun i _ -> ignore (apply f a.(i))) a; VUnit));
    ("Array.sort", [ ("'a", [ Ord ]) ], fn [ Arr a ] Unit, fun w -> fun1 (fun a -> let a = arr a in
      let l = sort w (compare_values w) (Array.to_list a) in List.iteri (fun i x -> a.(i) <- x) l; VUnit));
    ("sort_by", [ ("'a", []) ], fn [ fn [ a; a ] Ordering; List a ] (List a), fun w -> fun2 (fun f l -> VList (sort w (sorting f) (list_of l))));
  ]

let rec bind_pat pat v env =
  let all l vs env = List.fold_left2 (fun env p v -> Stdlib.Option.bind env (bind_pat p v)) (Some env) l vs in
  match (pat, v) with
  | PVar x, v -> Some (Env.add x (ref v) env)
  | PWild, _ | PUnit, _ -> Some env
  | PInt n, VInt m -> if Int64.equal n m then Some env else None
  | PChar c, VChar d -> if c = d then Some env else None
  | PStr s, VStr t -> if String.equal s t then Some env else None
  | PBool a, VBool b -> if a = b then Some env else None
  | PTup l, VTup vs -> all l vs env
  | PTup [ p ], v -> bind_pat p v env
  | PCon (c, p), VCon (d, x) -> (
      if c <> d then None else match (p, x) with Some p, Some x -> bind_pat p x env | _ -> Some env)
  | PCons (p, q), VList (x :: l) -> Stdlib.Option.bind (bind_pat p x env) (bind_pat q (VList l))
  | PCons _, VList [] -> None
  | PList l, VList vs -> if List.compare_lengths l vs = 0 then all l vs env else None
  | PRec fields, VRec (_, l) ->
      List.fold_left (fun env (f, p) -> Stdlib.Option.bind env (bind_pat p (List.assoc f l))) (Some env) fields
  | POr l, v -> List.fold_left (fun r p -> match r with Some _ -> r | None -> bind_pat p v env) None l
  | PAnn (p, _), v -> bind_pat p v env
  | _ -> failwith "pattern"

let bind_or_stop p v env = match bind_pat p v env with Some env -> env | None -> raise (Error "no pattern matched")

let arithmetic op a b =
  match op with
  | "+" -> Int64.add a b
  | "-" -> Int64.sub a b
  | "*" -> Int64.mul a b
  | _ when b = 0L -> raise (Error "division by zero")
  | "/" -> if b = -1L then Int64.neg a else Int64.div a b
  | _ -> if b = -1L then 0L else Int64.rem a b

let rec eval w env e =
  tick w;
  match e.d with
  | IntL n -> VInt n
  | FloatL x -> VFloat x
  | BoolL b -> VBool b
  | CharL c -> VChar c
  | StrL s -> VStr s
  | UnitL -> VUnit
  | V x -> (
      match Env.find_opt x env with
      | Some r -> !r
      | None when is_operator x -> fun2 (binary w x)
      | None -> failwith ("unbound " ^ x))
  | App (f, args) -> List.fold_left (fun f a -> let x = eval w env a in tick w; apply f x) (eval w env f) args
  | Fn (params, body) -> closure w env params body
  | Let (p, _, a, b) -> let v = eval w env a in eval w (bind_or_stop p v env) b
  | LetFun (defs, b) -> eval w (define w env defs) b
  | If (c, a, b) -> if truth (eval w env c) then eval w env a else eval w env b
  | Case (a, arms) ->
      let v = eval w env a in
      let rec go = function
        | [] -> raise (Error "no pattern matched")
        | (p, guard, body) :: rest -> (
            match bind_pat p v env with
            | None -> go rest
            | Some env' -> (
                match guard with
                | Some g when not (truth (eval w env' g)) -> go rest
                | _ -> eval w env' body))
      in
      go arms
  | Bin ("&&", a, b) -> if truth (eval w env a) then eval w env b else VBool false
  | Bin ("||", a, b) -> if truth (eval w env a) then VBool true else eval w env b
  | Bin ("|>", a, f) -> let f = eval w env f in apply f (eval w env a)
  | Bin (op, a, b) -> let x = eval w env a in let y = eval w env b in binary w op x y
  | Neg a -> ( match eval w env a with VInt n -> VInt (Int64.neg n) | VFloat x -> VFloat (-.x) | _ -> failwith "neg")
  | Deref a -> ( match eval w env a with VRef r -> !r | _ -> failwith "ref")
  | TupE l -> VTup (evals w env l)
  | ListE l -> VList (evals w env l)
  | Range (a, b) ->
      let a = int_of (eval w env a) in
      let b = int_of (eval w env b) in
      if a > b then VList []
      else
        let n = Int64.sub b a in
        if n < 0L || n > 1000L || b = Int64.max_int then raise Discard;
        VList (many w (List.init (Int64.to_int n + 1) (fun i -> VInt (Int64.add a (Int64.of_int i)))))
  | Comp (a, quals) ->
      let rec go env = function
        | [] -> [ eval w env a ]
        | Cond c :: rest -> if truth (eval w env c) then go env rest else []
        | Gen (p, s) :: rest ->
            let each v = match bind_pat p v env with None -> [] | Some env -> go env rest in
            List.concat (List.map each (list_of (eval w env s)))
      in
      VList (many w (go env quals))
  | RecE (n, fields) ->
      let fields = List.map (fun (f, x) -> (f, eval w env x)) fields in
      VRec (n, List.sort (fun (a, _) (b, _) -> compare a b) fields)
  | With (r, fields) -> (
      match eval w env r with
      | VRec (n, l) ->
          let fields = List.map (fun (f, x) -> (f, eval w env x)) fields in
          VRec (n, List.map (fun (f, v) -> (f, match List.assoc_opt f fields with Some v -> v | None -> v)) l)
      | _ -> failwith "record")
  | Field (r, f) -> ( match eval w env r with VRec (_, l) -> List.assoc f l | _ -> failwith "record")
  | Con (c, a) -> VCon (c, Stdlib.Option.map (eval w env) a)
  | Block (stmts, last) ->
      let step env = function
        | Do e -> ignore (eval w env e); env
        | Def (p, _, a) -> let v = eval w env a in bind_or_stop p v env
      in
      eval w (List.fold_left step env stmts) last

and evals w env l = List.map (eval w env) l

and closure w env params body =
  match params with
  | [] -> eval w env body
  | (p, _) :: rest -> VFun (fun v -> closure w (bind_or_stop p v env) rest body)

and define w env defs =
  if List.exists (fun d -> d.recursive) defs then (
    let cells = List.map (fun d -> (d, ref VUnit)) defs in
    let env = List.fold_left (fun env (d, r) -> Env.add d.name r env) env cells in
    List.iter (fun (d, r) -> r := closure w env d.params d.body) cells;
    env)
  else List.fold_left (fun env' d -> Env.add d.name (ref (closure w env d.params d.body)) env') env defs

and binary w op x y =
  match (op, x, y) with
  | ("+" | "-" | "*" | "/" | "%"), VInt a, VInt b -> VInt (arithmetic op a b)
  | "+.", VFloat a, VFloat b -> VFloat (a +. b)
  | "-.", VFloat a, VFloat b -> VFloat (a -. b)
  | "*.", VFloat a, VFloat b -> VFloat (a *. b)
  | "/.", VFloat a, VFloat b -> VFloat (a /. b)
  | "^", VStr a, VStr b -> text_of w (a ^ b)
  | "==", _, _ -> VBool (equal w x y)
  | "!=", _, _ -> VBool (not (equal w x y))
  | "<", VFloat a, VFloat b -> VBool (a < b)
  | ">", VFloat a, VFloat b -> VBool (a > b)
  | "<=", VFloat a, VFloat b -> VBool (a <= b)
  | ">=", VFloat a, VFloat b -> VBool (a >= b)
  | "<", _, _ -> VBool (compare_values w x y < 0)
  | ">", _, _ -> VBool (compare_values w x y > 0)
  | "<=", _, _ -> VBool (compare_values w x y <= 0)
  | ">=", _, _ -> VBool (compare_values w x y >= 0)
  | "|>", x, f -> apply f x
  | "::", x, VList l -> VList (many w (x :: l))
  | ":=", VRef r, x -> r := x; VUnit
  | _ -> failwith ("binary " ^ op)

(* The value of a method: which argument decides, then the instance. *)
let method_value w trait name place =
  let rec collect args = VFun (fun v ->
    let args = args @ [ v ] in
    if List.length args <= place then collect args
    else
      let table = match Hashtbl.find_opt w.impls (trait, head w v) with Some t -> t | None -> failwith ("no impl for " ^ head w v) in
      let f =
        match Env.find_opt name table with
        | Some f -> f
        | None -> (
            match List.find_opt (fun (n, _, _) -> n = name) (Hashtbl.find w.defaults trait) with
            | Some (_, _, Some f) -> f
            | _ -> failwith "no method")
      in
      List.fold_left apply f args)
  in
  collect []

let rec place_of ?(i = 0) = function
  | Fun (Var "a", _) -> i
  | Fun (_, b) -> place_of ~i:(i + 1) b
  | _ -> failwith "place"

let new_world steps =
  { out = Buffer.create 1024; steps; types = Hashtbl.create 16; ctors = Hashtbl.create 16;
    impls = Hashtbl.create 16; defaults = Hashtbl.create 16 }

let first_env w =
  List.fold_left (fun env (name, _, _, f) -> Env.add name (ref (f w)) env) Env.empty library

let declare w decls =
  List.iter (fun d ->
    Hashtbl.replace w.types d.tname d;
    match d.shape with
    | Sum l -> List.iteri (fun i (c, t) -> Hashtbl.replace w.ctors c (d, i, t)) l
    | Record _ -> ()) decls

(* [added]: the names an item defined, for the module around it *)
let rec run_item w env item : value ref Env.t * (string * value ref) list =
  let rec names = function
    | PVar x -> [ x ]
    | PTup l | PList l -> List.concat_map names l
    | PCon (_, Some p) | PAnn (p, _) -> names p
    | PCons (a, b) -> names a @ names b
    | PRec l -> List.concat_map (fun (_, p) -> names p) l
    | _ -> []
  in
  (* A name that the file defines goes before the same name of a used module. *)
  let own l env = List.fold_left (fun env x -> Env.add ("own " ^ x) (ref VUnit) env) env l in
  match item with
  | Types decls -> declare w decls; (env, [])
  | Trait t ->
      let env = List.fold_left (fun env (m, ty, _) -> Env.add m (ref (method_value w t.trname m (place_of ty))) env) env t.methods in
      let methods = List.map (fun (m, _, _) -> (m, Env.find m env)) t.methods in
      Hashtbl.replace w.defaults t.trname
        (List.map (fun (m, ty, d) -> (m, place_of ty, Stdlib.Option.map (fun d -> closure w env d.params d.body) d)) t.methods);
      (own (List.map fst methods) env, methods)
  | Impl i ->
      let table = List.fold_left (fun m (d : def) -> Env.add d.name (closure w env d.params d.body) m) Env.empty i.equations in
      Hashtbl.replace w.impls (i.itrait, ty_head i.itype) table;
      (env, [])
  | Defs defs ->
      let env = define w env defs in
      (own (List.map (fun (d : def) -> d.name) defs) env, List.map (fun (d : def) -> (d.name, Env.find d.name env)) defs)
  | Value (p, _, e) ->
      let v = eval w env e in
      let env = bind_or_stop p v env in
      (own (names p) env, List.map (fun x -> (x, Env.find x env)) (names p))
  | Module (name, items) | File (name, items) ->
      let _, added = List.fold_left (fun (env, added) item -> let env, more = run_item w env item in (env, added @ more)) (env, []) items in
      let added = List.map (fun (x, v) -> (name ^ "." ^ x, v)) added in
      (List.fold_left (fun env (x, v) -> Env.add x v env) env added, added)
  | Use name ->
      let prefix = name ^ "." in
      let n = String.length prefix in
      (Env.fold (fun x v env' ->
         if not (String.starts_with ~prefix x) then env'
         else
           let y = String.sub x n (String.length x - n) in
           let env' = Env.add ("used " ^ y) v env' in
           if Env.mem ("own " ^ y) env then env' else Env.add y v env') env env, [])

type outcome = { output : string; stops : string option  (** the run-time error *) }

(** What the program prints; [None] if it takes too long to say. *)
let run ?(steps = 400_000) (program : program) : outcome option =
  let w = new_world steps in
  match List.fold_left (fun env item -> fst (run_item w env item)) (first_env w) program with
  | _ -> Some { output = Buffer.contents w.out; stops = None }
  | exception Error m -> Some { output = Buffer.contents w.out; stops = Some m }
  | exception (Discard | Stack_overflow) -> None

(* -------------------------------------------------------------------------- *)
(* Making programs                                                             *)
(* -------------------------------------------------------------------------- *)

exception No_way  (** nothing of the type wanted can be made here *)

type entry = {
  id : int;
  ename : string;
  vars : (string * cap list) list;
  ty : ty;
  pins : bool;  (** its type is known where it is defined, not only from its uses *)
  effects : bool;
  local : bool;
  ready : exp option;  (** a call that is sure to come to an end *)
  needs : (string * int) list;  (** the names in it *)
}

type gen = {
  st : Random.State.t;
  mutable count : int;
  mutable decls : decl list;
  mutable traits : trait list;
  mutable instances : (string * ty * (string * string) list) list;
  mutable rigid : (string * cap list) list;  (** the type variables of the functions around *)
  mutable banned : string list;
  mutable pure : bool;
  mutable taken : (string list * string) list;  (** modules, with those of [shared_names] they define *)
}

let int g n = Random.State.int g.st n
let pick g l = match l with [] -> raise No_way | _ -> List.nth l (int g (List.length l))
let percent g n = int g 100 < n
let next g = g.count <- g.count + 1; g.count

let weighted g l =
  let total = List.fold_left (fun n (k, _) -> n + k) 0 l in
  if total = 0 then raise No_way;
  let rec go n = function (k, x) :: rest -> if n < k then x else go (n - k) rest | [] -> assert false in
  go (int g total) l

let fresh g prefix = Printf.sprintf "%s%d" prefix (next g)

(* Mostly new names; the others hide a name, one of the library's perhaps. *)
let new_name g prefix =
  if percent g 78 then fresh g prefix
  else pick g [ "x"; "y"; "f"; "go"; "acc"; "x"; "y"; "sum"; "map"; "max"; "abs"; "reverse"; "take"; "join"; "words"; "n"; "rest"; "filter"; "sort"; "find" ]

(* Names for methods and values that several modules may have, each once. *)
let shared_names = [ "size"; "area"; "look"; "mix" ]

let shared_name g home prefix =
  match List.filter (fun n -> not (List.mem (home, n) g.taken)) shared_names with
  | _ :: _ as l when percent g 60 -> let n = pick g l in g.taken <- (home, n) :: g.taken; n
  | _ -> fresh g prefix

let rec subst s t =
  match t with
  | Var a -> ( match List.assoc_opt a s with Some t -> t | None -> t)
  | List t -> List (subst s t) | Opt t -> Opt (subst s t) | Ref t -> Ref (subst s t)
  | Arr t -> Arr (subst s t) | Set t -> Set (subst s t)
  | Res (a, b) -> Res (subst s a, subst s b) | Fun (a, b) -> Fun (subst s a, subst s b)
  | Map (a, b) -> Map (subst s a, subst s b)
  | Tup l -> Tup (List.map (subst s) l) | Named (n, l) -> Named (n, List.map (subst s) l)
  | t -> t

(* The types for the variables that make [t] the type [u]. *)
let rec matches vars t u s =
  let two a b c d s = Stdlib.Option.bind (matches vars a c s) (matches vars b d) in
  let all l m s =
    if List.compare_lengths l m <> 0 then None
    else List.fold_left2 (fun s t u -> Stdlib.Option.bind s (matches vars t u)) (Some s) l m
  in
  match (t, u) with
  | Var a, u when List.mem_assoc a vars -> (
      match List.assoc_opt a s with None -> Some ((a, u) :: s) | Some v -> if v = u then Some s else None)
  | List a, List b | Opt a, Opt b | Ref a, Ref b | Arr a, Arr b | Set a, Set b -> matches vars a b s
  | Res (a, b), Res (c, d) | Fun (a, b), Fun (c, d) | Map (a, b), Map (c, d) -> two a b c d s
  | Tup l, Tup m -> all l m s
  | Named (n, l), Named (m, k) -> if n = m then all l k s else None
  | t, u -> if t = u then Some s else None

let rec parts t =
  t :: (match t with
    | List t | Opt t | Ref t | Arr t | Set t -> parts t
    | Res (a, b) | Fun (a, b) | Map (a, b) -> parts a @ parts b
    | Tup l | Named (_, l) -> List.concat_map parts l
    | _ -> [])

let vars_in t = List.filter_map (function Var a -> Some a | _ -> None) (parts t)
let has_fun g t =
  let rec go seen t =
    List.exists (function
      | Fun _ -> true
      | Named (n, _) when not (List.mem n seen) -> (
          match List.find_opt (fun d -> d.tname = n) g.decls with
          | Some { shape = Sum l; _ } -> List.exists (function _, Some t -> go (n :: seen) t | _ -> false) l
          | Some { shape = Record l; _ } -> List.exists (fun (_, t) -> go (n :: seen) t) l
          | None -> false)
      | _ -> false) (parts t)
  in
  go [] t

let decl g n = List.find (fun d -> d.tname = n) g.decls

let rec can g cap t =
  let all = List.for_all (can g cap) in
  match (cap, t) with
  | _, Var a -> (
      match List.assoc_opt a g.rigid with
      | None -> false
      | Some caps -> (
          match cap with
          | Has fields -> List.exists (function Has have -> List.for_all (fun f -> List.mem f have) fields | _ -> false) caps
          | _ -> List.mem cap caps))
  | Has fields, Named (n, args) -> (
      match decl g n with
      | { shape = Record l; tparams; _ } ->
          let s = List.combine tparams args in
          List.for_all (fun (f, t) -> match List.assoc_opt f l with Some u -> subst s u = t | None -> false) fields
      | _ -> false)
  | Has _, _ -> false
  | Can trait, t ->
      List.exists (fun (tr, u, requires) ->
        tr = trait
        && match matches (List.map (fun a -> (a, [])) (vars_in u)) u t [] with
           | None -> false
           | Some s -> List.for_all (fun (tr, a) -> can g (Can tr) (List.assoc a s)) requires) g.instances
  | _, Named (n, _) when List.mem n g.banned && cap <> Show -> false
  | Cmp, t -> (not (has_fun g t)) && List.for_all (function Named (n, _) -> not (List.mem n g.banned) | Var a -> can g Cmp (Var a) | _ -> true) (parts t)
  | _, Fun _ -> false
  | Show, Named (n, args) -> List.mem "Show" (decl g n).deriving && all args
  | Eqm, Named (n, args) -> List.mem "Eq" (decl g n).deriving && all args
  | Ord, Named (n, args) -> List.mem "Ord" (decl g n).deriving && all args
  | Show, Tup l -> List.length l <= 5 && all l
  | (Eqm | Ord), Tup l -> List.length l <= 3 && all l
  | (Eqm | Ord), Ref _ | Ord, Ordering -> false
  | _, (List t | Opt t | Arr t | Set t | Ref t) -> can g cap t
  | _, (Res (a, b) | Map (a, b)) -> all [ a; b ]
  | _ -> true

(* What is in a set, or a key of a map, has an order. *)
let proper g t =
  List.for_all (function Set a | Map (a, _) -> can g Ord a | _ -> true) (parts t)

let rec random_type g ?(caps = []) depth =
  let sub () = random_type g (depth - 1) in
  let base () = weighted g [ (8, Int); (3, Str); (3, Bool); (2, Float); (2, Char); (1, Unit); (1, Ordering) ] in
  let one () =
    if depth <= 0 then
      weighted g ((8, base ()) :: List.map (fun (a, _) -> (2, Var a)) (List.filter (fun (_, c) -> not (List.exists (function Has _ -> true | _ -> false) c)) g.rigid))
    else
      weighted g
        ([ (6, fun () -> base ()); (4, fun () -> List (sub ())); (2, fun () -> Opt (sub ())); (1, fun () -> Res (random_type g 0, sub ()));
           (3, fun () -> Tup (List.init (2 + int g 2) (fun _ -> sub ()))); (1, fun () -> Fun (random_type g 0, sub ()));
           (1, fun () -> Map (random_type g ~caps:[ Ord ] 0, sub ())); (1, fun () -> Set (random_type g ~caps:[ Ord ] 1));
           (1, fun () -> Arr (sub ())); (1, fun () -> Ref (sub ())) ]
        @ List.map (fun d -> (3, fun () -> Named (d.tname, List.map (fun _ -> random_type g 0) d.tparams)))
            (List.filter (fun d -> not (List.mem d.tname g.banned)) g.decls)
        @ List.map (fun (a, _) -> (2, fun () -> Var a)) g.rigid) ()
  in
  let rec go n =
    if n = 0 then if List.for_all (fun c -> can g c Int) caps then Int else raise No_way
    else
      let t = one () in
      if List.for_all (fun c -> can g c t) caps then t else go (n - 1)
  in
  go 30

let entry g ?(vars = []) ?(pins = true) ?(effects = false) ?(local = true) ename ty =
  { id = next g; ename; vars; ty; pins; effects; local; ready = None; needs = [] }

let library_scope g =
  let ids = Hashtbl.create 16 in
  List.map (fun (name, vars, ty, _) ->
    let id = match Hashtbl.find_opt ids name with Some id -> id | None -> let id = next g in Hashtbl.add ids name id; id in
    { (entry g ~vars ~local:false ~effects:(List.mem name [ "print"; "println"; "Array.set"; "Array.sort"; "for_each"; "Array.for_each" ]) name ty) with id }) library

(* What can be named here: a later definition hides those before it. *)
let visible g scope =
  let seen = Hashtbl.create 64 in
  let is_first name id =
    match Hashtbl.find_opt seen name with Some i -> i = id | None -> Hashtbl.add seen name id; true
  in
  let named = List.filter (fun e -> e.ready <> None || is_first e.ename e.id) scope in
  List.filter (fun e ->
    ((not g.pure) || not e.effects)
    (* An operator of a module can only be written after [use]. *)
    && (match String.rindex_opt e.ename '.' with
       | Some i when i > 0 && i < String.length e.ename - 1 -> not (is_operator (String.sub e.ename (i + 1) (String.length e.ename - i - 1)))
       | _ -> true)
    && List.for_all (fun (n, id) -> Hashtbl.find_opt seen n = Some id) e.needs) named

let rec split_fun = function Fun (a, b) -> let l, r = split_fun b in (a :: l, r) | t -> ([], t)
let subset l m = List.for_all (fun x -> List.mem x m) l

(* One letter, which the functions around do not use *)
let type_variable g =
  let used = List.map fst g.rigid in
  pick g (List.filter (fun a -> not (List.mem a used)) (List.init 23 (fun i -> String.make 1 (Char.chr (100 + i)))))

let small_int g =
  weighted g [ (12, Int64.of_int (int g 10)); (6, Int64.of_int (int g 100)); (4, Int64.of_int (- (int g 20)));
    (1, Int64.of_int (1 lsl (20 + int g 41))); (1, Int64.sub (Int64.shift_left 1L 62) (Int64.of_int (1 + int g 3)));
    (1, Int64.neg (Int64.of_int (1 lsl (20 + int g 41)))) ]

let small_char g = weighted g [ (10, Char.chr (97 + int g 6)); (3, Char.chr (65 + int g 5)); (3, Char.chr (48 + int g 10)); (2, ' ');
  (3, pick g [ '\n'; '\t'; '\\'; '"'; '\''; ','; '('; '['; '{'; '/'; '*'; '|'; '-'; '$'; '%'; '~'; '\r' ]) ]

let small_string g =
  weighted g [ (2, ""); (8, String.init (1 + int g 5) (fun _ -> small_char g));
    (3, pick g [ "Hello world"; "a b"; "x, y"; "12"; "-7"; "Some 1"; "a\nb\n"; " pad "; "// no"; "/* no */"; "ref 1"; "%d%s"; "Abc" ]) ]

let small_float g =
  weighted g [ (6, float_of_int (int g 20) /. 4.0); (3, float_of_int (int g 1000) /. 10.0); (2, -. float_of_int (int g 50) /. 8.0);
    (1, 1e21); (1, 1.5e-7); (1, 0.1); (1, 123456789.125); (1, 1e15); (1, 2.5e300); (1, 0.0); (1, 1e16) ]

(* A simple value. [pin]: the type is known from what is around the value. If
   it is not, the value itself must say it: [] needs an annotation. *)
let rec simple g scope pin ty =
  let e d = mk ty d in
  let annotated d =
    if pin then e d
    else if vars_in ty <> [] then raise No_way
    else let x = fresh g "v" in e (Let (PVar x, Some ty, e d, e (V x)))
  in
  match ty with
  | Int -> e (IntL (small_int g))
  | Float -> e (FloatL (small_float g))
  | Bool -> e (BoolL (percent g 50))
  | Char -> e (CharL (small_char g))
  | Str -> e (StrL (small_string g))
  | Unit -> e UnitL
  | Ordering -> e (Con (pick g [ "LT"; "EQ"; "GT" ], None))
  | List t -> if percent g 50 then (try annotated (ListE []) with No_way -> e (ListE [ simple g scope pin t ])) else e (ListE [ simple g scope pin t ])
  | Opt t -> if percent g 40 then (try annotated (Con ("None", None)) with No_way -> e (Con ("Some", Some (simple g scope pin t)))) else e (Con ("Some", Some (simple g scope pin t)))
  | Res (a, b) -> if percent g 50 then annotated (Con ("Ok", Some (simple g scope true b))) else annotated (Con ("Err", Some (simple g scope true a)))
  | Tup l -> e (TupE (List.map (simple g scope pin) l))
  | Fun (a, b) ->
      let x = fresh g "x" in
      e (Fn ([ (PVar x, if pin && percent g 50 then None else Some a) ], simple g (entry g x a :: scope) pin b))
  | Ref t -> e (App (mk (Fun (t, ty)) (V "ref"), [ simple g scope pin t ]))
  | Arr t -> e (App (mk (Fun (List t, ty)) (V "Array.from_list"), [ simple g scope pin (List t) ]))
  | Map (a, b) -> e (App (mk (Fun (List (Tup [ a; b ]), ty)) (V "Map.from_list"), [ simple g scope pin (List (Tup [ a; b ])) ]))
  | Set a -> e (App (mk (Fun (List a, ty)) (V "Set.from_list"), [ simple g scope pin (List a) ]))
  | Var _ -> (
      let good = List.filter (fun x -> x.vars = [] && x.ty = ty) (visible g scope) in
      let x = pick g good in
      match x.ready with Some r -> r | None -> e (V x.ename))
  | Named (n, args) -> (
      let d = decl g n in
      let s = List.combine d.tparams args in
      match d.shape with
      | Record l -> e (RecE (n, List.map (fun (f, t) -> (f, simple g scope pin (subst s t))) l))
      | Sum l ->
          let flat = List.filter (fun (_, t) -> match t with None -> true | Some t -> not (List.exists (function Named _ -> true | _ -> false) (parts t))) l in
          let c, t = pick g (match flat with [] -> [ List.hd l ] | l -> l) in
          let known = pin || subset d.tparams (match t with None -> [] | Some t -> vars_in t) in
          let d = Con (c, Stdlib.Option.map (fun t -> simple g scope pin (subst s t)) t) in
          if known then e d else annotated d)

(* A pattern for a type, with the variables it binds. *)
let rec pattern g ?(sure = false) ?(arm = false) ?(notes = true) depth ty : pat * (string * ty) list =
  let var () =
    if percent g 25 then (PWild, []) else let x = new_name g "p" in (PVar x, [ (x, ty) ])
  in
  let several l =
    let l = List.map (fun t -> pattern g ~sure ~arm ~notes (depth - 1) t) l in
    let names = List.concat_map (fun (_, b) -> List.map fst b) l in
    if List.length (List.sort_uniq compare names) < List.length names then raise No_way;
    (List.map fst l, List.concat_map snd l)
  in
  let literal p = if sure then var () else (p, []) in
  if depth <= 0 || percent g 30 then var ()
  else
    let result =
      match ty with
      | Int -> literal (if arm && percent g 20 then POr [ PInt (small_int g); PInt (Int64.of_int (int g 5)) ] else PInt (if percent g 80 then Int64.of_int (int g 6 - 1) else small_int g))
      | Bool -> literal (PBool (percent g 50))
      | Char -> literal (PChar (small_char g))
      | Str -> literal (PStr (small_string g))
      | Unit -> if percent g 50 then (PUnit, []) else var ()
      | Ordering -> literal (PCon (pick g [ "LT"; "EQ"; "GT" ], None))
      | Tup l -> let ps, b = several l in (PTup ps, b)
      | List t when not sure -> (
          match int g 4 with
          | 0 -> (PList [], [])
          | 1 -> let ps, b = several (List.init (1 + int g 2) (fun _ -> t)) in (PList ps, b)
          | _ -> let ps, b = several [ t; ty ] in (match ps with [ a; r ] -> (PCons (a, r), b) | _ -> assert false))
      | Opt t when not sure -> if percent g 35 then (PCon ("None", None), []) else let ps, b = several [ t ] in (PCon ("Some", Some (List.hd ps)), b)
      | Res (a, t) when not sure ->
          let c, t = if percent g 50 then ("Ok", t) else ("Err", a) in
          let ps, b = several [ t ] in (PCon (c, Some (List.hd ps)), b)
      | Named (n, args) -> (
          let d = decl g n in
          let s = List.combine d.tparams args in
          match d.shape with
          | Record l ->
              let l = List.filter (fun _ -> percent g 70) l in
              if l = [] then var ()
              else
                let ps, b = several (List.map (fun (_, t) -> subst s t) l) in
                (PRec (List.map2 (fun (f, _) p -> (f, p)) l ps), b)
          | Sum l when (not sure) || List.length l = 1 -> (
              let c, t = pick g l in
              match t with
              | None ->
                  let others = List.filter (fun (d, t) -> d <> c && t = None) l in
                  if arm && others <> [] && percent g 20 then (POr [ PCon (c, None); PCon (fst (pick g others), None) ], []) else (PCon (c, None), [])
              | Some t -> (
                  let ps, b = several [ subst s t ] in
                  let p = List.hd ps in
                  match List.filter (fun (d, u) -> d <> c && u = Some t) l with
                  | (d, _) :: _ when arm && percent g 25 -> (POr [ PCon (c, Some p); PCon (d, Some p) ], b)
                  | _ -> (PCon (c, Some p), b)))
          | _ -> var ())
      | _ -> var ()
    in
    match result with
    | ((PVar _ | PWild) as p), b when notes && percent g 12 && vars_in ty = [] -> (PAnn (p, ty), b)
    | r -> r

let bind g ?(pins = true) names scope =
  List.fold_left (fun scope (x, t) -> entry g ~pins:(pins || not (has_fun g t)) x t :: scope) scope names

let rec subexps e =
  let guard = function None -> [] | Some g -> [ g ] in
  let here = match e.d with
    | App (f, l) -> f :: l
    | Fn (_, b) -> [ b ]
    | Let (_, _, a, b) -> [ a; b ]
    | LetFun (_, b) -> [ b ]
    | If (a, b, c) -> [ a; b; c ]
    | Case (a, l) -> a :: List.concat_map (fun (_, g, b) -> b :: guard g) l
    | Bin (_, a, b) | Range (a, b) -> [ a; b ]
    | Neg a | Deref a | Field (a, _) | Con (_, Some a) -> [ a ]
    | TupE l | ListE l -> l
    | Comp (a, q) -> a :: List.map (function Gen (_, s) -> s | Cond c -> c) q
    | RecE (_, l) -> List.map snd l
    | With (a, l) -> a :: List.map snd l
    | Block (s, a) -> a :: List.map (function Do e -> e | Def (_, _, e) -> e) s
    | _ -> [] in
  here @ List.concat_map subexps here

(* An expression of type [ty]. *)
let rec exp g scope pin depth ty : exp =
  if depth <= 0 then leaf g scope pin ty
  else
    let rec attempt n = if n = 0 then leaf g scope pin ty else try compound g scope pin depth ty with No_way -> attempt (n - 1) in
    attempt 6

and leaf g scope pin ty =
  let usable x = x.local && x.vars = [] && x.ty = ty && (pin || x.pins || not (has_fun g ty)) in
  match List.filter usable (visible g scope) with
  | l when l <> [] && percent g 75 -> (
      let x = pick g l in
      match x.ready with Some r -> r | None -> mk ty (V x.ename))
  | _ -> simple g scope pin ty

and compound g scope pin depth ty =
  let e d = mk ty d in
  let sub ?(pin = pin) ?(scope = scope) t = exp g scope pin (depth - 1) t in
  let data () = random_type g 1 in
  let common =
    [
      (3, fun () -> let c = sub Bool in let a = sub ty in e (If (c, a, sub ty)));
      ( 3, fun () ->
        let t = data () in
        let annotate = percent g 40 && vars_in t = [] in
        let a = sub ~pin:annotate t in
        let p, names = if percent g 70 then (let x = new_name g "v" in (PVar x, [ (x, t) ])) else pattern g ~sure:true ~notes:false 2 t in
        let body = sub ~scope:(bind g ~pins:annotate names scope) ty in
        e (Let (p, (if annotate then Some t else None), a, body)) );
      (4, fun () -> case g scope pin depth ty);
      (9, fun () -> call g scope pin depth ty);
      ( 2, fun () ->
        (* a function applied where it is written *)
        let t = data () in
        let p, names = pattern g ~sure:true 1 t in
        let a = sub ~pin:true t in
        let body = sub ~scope:(bind g names scope) ty in
        e (App (mk (Fun (t, ty)) (Fn ([ (p, Some t) ], body)), [ (if vars_in t = [] then a else exp g scope false (depth - 1) t) ])) );
      ( 2, fun () ->
        let defs, more = functions g scope (depth - 1) in
        e (LetFun (defs, sub ~scope:more ty)) );
      (2, fun () -> block g scope pin depth ty);
      (1, fun () -> field g scope depth ty);
      ( 1, fun () ->
        let r = sub ~pin:false (Ref ty) in
        e (Deref r) );
      ( 1, fun () ->
        let t = data () in
        let a = sub ~pin:false t in
        let f = lambda g scope ~dom:true ~cod:pin depth t ty in
        e (Bin ("|>", a, f)) );
    ]
  in
  let bin op t u = fun () -> let a = sub t in e (Bin (op, a, sub u)) in
  let own =
    match ty with
    | Int ->
        [ (3, bin "+" Int Int); (3, bin "-" Int Int); (3, bin "*" Int Int);
          (2, fun () -> e (Bin (pick g [ "/"; "%" ], sub Int, mk Int (IntL (Int64.of_int (pick g [ 1; 2; 3; 7; -2; -5; -1; 10 ]))))));
          (1, fun () -> let a = sub Int in e (Bin (pick g [ "/"; "%" ], a, sub Int)));
          (1, fun () -> let a = sub Int in match a.d with IntL _ -> raise No_way | _ -> e (Neg a)) ]
    | Float -> [ (3, bin "+." Float Float); (3, bin "-." Float Float); (3, bin "*." Float Float); (2, bin "/." Float Float) ]
    | Str -> [ (6, bin "^" Str Str) ]
    | Bool ->
        [ (3, bin "&&" Bool Bool); (3, bin "||" Bool Bool);
          ( 9, fun () ->
            let t = random_type g ~caps:[ Cmp ] 2 in
            let a = sub ~pin:false t in
            let b = if percent g 25 then a else sub ~pin:true t in
            e (Bin (pick g [ "=="; "!="; "<"; ">"; "<="; ">="; "==" ], a, b)) ) ]
    | List t ->
        [ ( 5, fun () ->
            let l = List.init (1 + int g 4) (fun i -> sub ~pin:(pin || i > 0) t) in
            e (ListE l) );
          (3, fun () -> let a = sub t in e (Bin ("::", a, sub ~pin:true ty)));
          (3, fun () -> comprehension g scope pin depth t) ]
        @ if t = Int then [ (3, fun () -> e (Range (sub Int, mk Int (IntL (Int64.of_int (int g 12 - 2)))))) ] else []
    | Opt t -> [ (4, fun () -> e (Con ("Some", Some (sub t)))) ]
    | Res (a, t) when pin -> [ (4, fun () -> if percent g 60 then e (Con ("Ok", Some (sub t))) else e (Con ("Err", Some (sub a)))) ]
    | Tup l -> [ (10, fun () -> e (TupE (List.map (fun t -> sub t) l))) ]
    | Fun (a, b) -> [ (14, fun () -> lambda g scope ~dom:pin ~cod:pin depth a b) ]
    | Unit ->
        [ ( 5, fun () ->
            if g.pure then raise No_way;
            let refs = List.filter (fun x -> x.local && x.vars = [] && x.ready = None && match x.ty with Ref _ -> true | _ -> false) (visible g scope) in
            let r = pick g refs in
            match r.ty with Ref t -> e (Bin (":=", mk r.ty (V r.ename), sub ~pin:true t)) | _ -> raise No_way );
          (5, fun () -> if g.pure then raise No_way else printing g scope depth) ]
    | Named (n, args) -> (
        let d = decl g n in
        let s = List.combine d.tparams args in
        match d.shape with
        | Record l ->
            [ ( 8, fun () ->
                let l = List.map (fun (f, t) -> (int g 1000, f, t)) l in
                let l = if percent g 60 then l else List.sort compare l in
                e (RecE (n, List.map (fun (_, f, t) -> (f, sub (subst s t))) l)) );
              ( 4, fun () ->
                let r = sub ty in
                let f, t = pick g l in
                (* The value given for the field does not say its type. *)
                e (With (r, [ (f, sub ~pin:(vars_in t = []) (subst s t)) ])) ) ]
        | Sum l ->
            [ ( 12, fun () ->
                let c, t = pick g l in
                if not (pin || subset d.tparams (match t with None -> [] | Some t -> vars_in t)) then raise No_way;
                e (Con (c, Stdlib.Option.map (fun t -> exp g scope pin (depth - 1 - int g 2) (subst s t)) t)) ) ])
    | Var a -> (
        match List.find_opt (function Has _ -> true | _ -> false) (try List.assoc a g.rigid with Not_found -> []) with
        | Some (Has l) -> [ (4, fun () -> let f, t = pick g l in e (With (sub ty, [ (f, sub ~pin:true t) ]))) ]
        | _ -> [])
    | _ -> []
  in
  (weighted g (common @ own)) ()

and printing g scope depth =
  let t = random_type g ~caps:[ Show ] 2 in
  if t = Str && percent g 50 then mk Unit (App (mk (Fun (Str, Unit)) (V "print"), [ exp g scope true (depth - 1) Str ]))
  else mk Unit (App (mk (Fun (t, Unit)) (V "println"), [ exp g scope false (depth - 1) t ]))

and block g scope pin depth ty =
  let n = 1 + int g 3 in
  let rec go n scope =
    if n = 0 then ([], scope)
    else
      let stmt, scope =
        if percent g 45 && not g.pure then (Do (exp g scope true (depth - 1) Unit), scope)
        else
          let t = random_type g 1 in
          let annotate = percent g 40 && vars_in t = [] in
          let a = exp g scope annotate (depth - 1) t in
          let x = new_name g "b" in
          (Def (PVar x, (if annotate then Some t else None), a), bind g ~pins:annotate [ (x, t) ] scope)
      in
      let l, scope = go (n - 1) scope in
      (stmt :: l, scope)
  in
  let stmts, scope = go n scope in
  mk ty (Block (stmts, exp g scope pin (depth - 1) ty))

and field g scope depth ty =
  let records =
    List.concat_map (fun d ->
      match d.shape with
      | Record l when not (List.mem d.tname g.banned) ->
          List.filter_map (fun (f, t) ->
            match matches (List.map (fun a -> (a, [])) d.tparams) t ty [] with
            | Some s -> Some (d, f, s)
            | None -> None) l
      | _ -> []) g.decls
  in
  let vars =
    List.concat_map (fun (a, caps) ->
      List.concat_map (function Has l -> List.filter_map (fun (f, t) -> if t = ty then Some (Var a, f) else None) l | _ -> []) caps) g.rigid
  in
  if vars <> [] && percent g 60 then
    let r, f = pick g vars in
    mk ty (Field (exp g scope false (depth - 1) r, f))
  else
    let d, f, s = pick g records in
    let args = List.map (fun a -> match List.assoc_opt a s with Some t -> t | None -> random_type g 0) d.tparams in
    mk ty (Field (exp g scope false (depth - 1) (Named (d.tname, args)), f))

and case g scope pin depth ty =
  let t = random_type g 2 in
  let a = exp g scope false (depth - 1) t in
  let whole =
    (* one arm for each constructor *)
    match t with
    | Named (n, args) when percent g 50 -> (
        let d = decl g n in
        match d.shape with
        | Sum l ->
            let s = List.combine d.tparams args in
            Some (List.map (fun (c, t) ->
              match t with
              | None -> (PCon (c, None), [])
              | Some t -> let p, b = pattern g ~sure:true 2 (subst s t) in (PCon (c, Some p), b)) l)
        | _ -> None)
    | _ -> None
  in
  let arms =
    match whole with
    | Some l -> l
    | None ->
        let some = List.init (1 + int g 3) (fun _ -> pattern g ~arm:true 3 t) in
        some @ if percent g 94 then [ (let x = new_name g "o" in if percent g 60 then (PWild, []) else (PVar x, [ (x, t) ])) ] else []
  in
  let n = List.length arms in
  let arm i (p, names) =
    let scope = bind g names scope in
    let guard = if percent g 15 && i < n - 1 && whole = None then Some (exp g scope true (depth - 2) Bool) else None in
    (p, guard, exp g scope pin (depth - 1) ty)
  in
  mk ty (Case (a, List.mapi arm arms))

and comprehension g scope pin depth t =
  let rec go n scope =
    if n = 0 then ([], scope)
    else
      let q, scope =
        if percent g 25 then (Cond (exp g scope true (depth - 2) Bool), scope)
        else
          let u = random_type g 1 in
          let p, names = pattern g 1 u in
          (Gen (p, exp g scope false (depth - 2) (List u)), bind g names scope)
      in
      let l, scope = go (n - 1) scope in
      (q :: l, scope)
  in
  let u = random_type g 1 in
  let p, names = pattern g 1 u in
  let first = Gen (p, exp g scope false (depth - 1) (List u)) in
  let rest, scope = go (int g 3) (bind g names scope) in
  mk (List t) (Comp (exp g scope pin (depth - 1) t, first :: rest))

(* [dom], [cod]: the type of the argument, of the result, is known from around it. *)
and lambda g scope ~dom ~cod depth a b =
  let ty = Fun (a, b) in
  let others = if dom && cod then [ (6, fun () -> call g scope true depth ty) ] else [] in
  let section =
    match (a, b) with
    | Int, Fun (Int, Int) -> [ (3, fun () -> mk ty (V (pick g [ "+"; "-"; "*" ]))) ]
    | Int, Int -> [ (3, fun () -> mk ty (App (mk (Fun (Int, ty)) (V (pick g [ "+"; "-"; "*" ])), [ exp g scope true (depth - 2) Int ]))) ]
    | Str, Str -> [ (3, fun () -> mk ty (App (mk (Fun (Str, ty)) (V "^"), [ exp g scope true (depth - 2) Str ]))) ]
    | _ -> []
  in
  let written () =
    let args, r = split_fun ty in
    let n = 1 + int g (List.length args) in
    let result = List.fold_right (fun a b -> Fun (a, b)) (drop n args) r in
    let params = List.map (fun t ->
      let annotate = (not dom) || percent g 25 in
      let p, names = pattern g ~sure:true (int g 2) t in
      ((p, if annotate then Some t else None), names)) (take n args) in
    let names = List.concat_map snd params in
    if List.length (List.sort_uniq compare (List.map fst names)) < List.length names then raise No_way;
    mk ty (Fn (List.map fst params, exp g (bind g names scope) cod (depth - 1) result))
  in
  (weighted g ((8, written) :: others @ section)) ()

(* A call of something named, or its name alone. *)
and call g scope pin depth ty =
  let candidates =
    List.concat_map (fun x ->
      let args, r = split_fun x.ty in
      let rec go k =
        if k > List.length args || (x.ready <> None && k > 0) then []
        else
          let rest = List.fold_right (fun a b -> Fun (a, b)) (drop k args) r in
          match matches x.vars rest ty [] with
          | None -> go (k + 1)
          | Some s ->
              let known = List.concat_map vars_in (take k args) in
              let ok = pin || (k = List.length args || (x.pins && x.vars = [])) && List.for_all (fun (a, _) -> List.mem a known) (List.filter (fun (a, _) -> List.mem a (vars_in rest)) x.vars) in
              if ok && not (k = 0 && x.vars = [] && not x.local) then (x, take k args, s) :: go (k + 1) else go (k + 1)
      in
      go 0) (visible g scope)
  in
  let locals, others = List.partition (fun (x, _, _) -> x.local) candidates in
  let x, args, s = pick g (if locals <> [] && percent g 60 then locals else others @ locals) in
  match x.ready with
  | Some r when args = [] -> r
  | _ ->
      let s =
        List.fold_left (fun s (a, caps) ->
          if List.mem_assoc a s then s
          else
            let t = random_type g ~caps 1 in
            (* a comparison function must make sense *)
            (a, t) :: s) s x.vars
      in
      if not (List.for_all (fun (a, caps) -> List.for_all (fun c -> can g c (List.assoc a s)) caps) x.vars) then raise No_way;
      if not (List.for_all (fun t -> proper g (subst s t)) (x.ty :: List.map snd s)) then raise No_way;
      let own = List.map fst x.vars in
      let free t = List.filter (fun a -> List.mem a own) (vars_in t) in
      let _, r = split_fun x.ty in
      let determined = ref (if pin then free r else []) in
      (* The arguments that are not functions say what the variables are. *)
      let is_function = function Fun _ -> true | _ -> false in
      let first t =
        if is_function t then None
        else
          let known = x.pins && subset (free t) !determined in
          let known = if x.vars = [] then x.pins else known in
          let e = exp g scope known (depth - 1) (subst s t) in
          determined := free t @ !determined;
          Some e
      in
      let done_ = List.map (fun t -> (t, first t)) args in
      let second (t, e) =
        match (e, t) with
        | Some e, _ -> e
        | None, Fun (a, b) ->
            let dom_vars = List.concat_map free (fst (split_fun t)) and cod_vars = free (snd (split_fun t)) in
            let known l = x.pins && subset l !determined in
            let result =
              if x.ename = "sort_by" then ordering_function g scope depth (subst s a)
              else lambda g scope ~dom:(known dom_vars) ~cod:(known cod_vars) (depth - 1) (subst s a) (subst s b)
            in
            determined := dom_vars @ cod_vars @ !determined;
            result
        | None, _ -> assert false
      in
      let args = List.map second done_ in
      let whole = List.fold_right (fun a b -> Fun (a.t, b)) args ty in
      let f = mk whole (V x.ename) in
      if args = [] then f else mk ty (App (f, args))

(* fn a -> fn b -> compare (key a) (key b) *)
and ordering_function g scope depth t =
  let key = random_type g ~caps:[ Ord ] 1 in
  if vars_in t <> [] || vars_in key <> [] then raise No_way;
  let pure = g.pure in
  g.pure <- true;
  let x = fresh g "k" in
  let body = Fun.protect ~finally:(fun () -> g.pure <- pure) (fun () -> exp g (entry g x t :: scope) false (depth - 2) key) in
  let k = mk (Fun (t, key)) (Fn ([ (PVar x, Some t) ], body)) in
  let a = fresh g "a" and b = fresh g "b" and f = fresh g "key" in
  let first (scope : entry list) = match List.find_opt (fun e -> e.ename = "compare") scope with Some e -> not e.local | None -> false in
  if not (first scope) then raise No_way;
  let app v = mk key (App (mk (Fun (t, key)) (V f), [ mk t (V v) ])) in
  let cmp = mk Ordering (App (mk (Fun (key, Fun (key, Ordering))) (V "compare"), [ app a; app b ])) in
  let ty = Fun (t, Fun (t, Ordering)) in
  mk ty (Let (PVar f, None, k, mk ty (Fn ([ (PVar a, Some t); (PVar b, Some t) ], cmp))))

(* Definitions of functions, and the scope after them. *)
and functions g scope depth : def list * entry list =
  match weighted g [ (6, `Plain); (3, `Generic); (2, `Row); (3, `Count); (3, `Walk); (1, `Pair) ] with
  | `Plain ->
      let args = List.init (1 + int g 3) (fun _ -> random_type g (int g 3)) in
      let result = random_type g 1 in
      let annotate = percent g 50 in
      plain g scope depth ~vars:[] ~annotate args result
  | `Generic ->
      let vars = List.sort_uniq (fun (a, _) (b, _) -> compare a b) (List.init (1 + int g 2) (fun _ -> (type_variable g, List.filter (fun _ -> percent g 45) ([ Show; Ord; Cmp; Eqm ] @ List.map (fun t -> Can t.trname) g.traits)))) in
      let before = g.rigid in
      g.rigid <- vars @ g.rigid;
      Fun.protect ~finally:(fun () -> g.rigid <- before) (fun () ->
          let args = List.map (fun (a, _) -> Var a) vars @ List.init (int g 2) (fun _ -> random_type g 1) in
          let result = random_type g 1 in
          plain g scope depth ~vars ~annotate:(percent g 50) args result)
  | `Row ->
      let d = pick g (List.filter (fun d -> (match d.shape with Record _ -> true | _ -> false) && d.tparams = [] && not (List.mem d.tname g.banned)) g.decls) in
      let l = match d.shape with Record l -> l | _ -> [] in
      let fields = List.filter (fun (_, t) -> not (has_fun g t)) l in
      let fields = match List.filter (fun _ -> percent g 60) fields with [] -> [ pick g fields ] | l -> l in
      let a = type_variable g in
      let vars = [ (a, [ Has fields ]) ] in
      let before = g.rigid in
      g.rigid <- vars @ g.rigid;
      Fun.protect ~finally:(fun () -> g.rigid <- before) (fun () ->
          (* The fields must all be used, or the function takes more than it says. *)
          let x = fresh g "r" and y = fresh g "x" in
          let scope' = entry g x (Var a) :: entry g y Int :: scope in
          let result = if percent g 30 then Var a else random_type g 1 in
          let body = exp g scope' false depth result in
          let name = new_name g "f" in
          let def = { name; params = [ (PVar x, None); (PVar y, Some Int) ]; result = None; body; recursive = false } in
          ([ def ], entry g ~vars ~pins:false ~effects:true name (Fun (Var a, Fun (Int, result))) :: scope))
  | `Count ->
      (* n steps, or a few more *)
      let name = new_name g "loop" and n = fresh g "n" and acc = fresh g "acc" in
      let t = random_type g 1 in
      let ty = Fun (Int, Fun (t, t)) in
      let self = entry g ~effects:true name ty in
      let inner = entry g n Int :: entry g acc t :: self :: scope in
      let e t d = mk t d in
      let less = e Int (Bin ("-", e Int (V n), e Int (IntL (if percent g 80 then 1L else 2L)))) in
      let tail = percent g 50 in
      let again a = e t (App (e ty (V name), [ less; a ])) in
      let hidden = List.filter (fun x -> x.id <> self.id) inner in
      let w = new_name g "f" in
      if List.mem w [ name; n; acc ] then raise No_way;
      let hidden = entry g ~effects:true name (Var "!") :: entry g ~effects:true w (Var "!") :: hidden in
      let step = exp g hidden false (depth - 1) t in
      let ends = exp g hidden false (depth - 2) t in
      let more =
        if tail then again step
        else
          let r = fresh g "r" in
          let call = again (e t (V acc)) in
          e t (Let (PVar r, None, call, exp g (entry g r t :: hidden) false (depth - 1) t))
      in
      let body = e t (If (e Bool (Bin ("<=", e Int (V n), e Int (IntL 0L))), ends, more)) in
      let annotate = vars_in t = [] in
      let def = { name; params = [ (PVar n, Some Int); (PVar acc, if annotate then Some t else None) ]; result = (if annotate then Some t else None); body; recursive = true } in
      (* Only small counts: they are given by a wrapper. *)
      let x = fresh g "x" and y = fresh g "y" in
      let count = e Int (Bin ("%", e Int (V x), e Int (IntL (Int64.of_int (2 + int g 9))))) in
      let wrapper = { name = w; params = [ (PVar x, Some Int); (PVar y, if annotate then Some t else None) ]; result = None;
        body = e t (App (e ty (V name), [ count; e t (V y) ])); recursive = false } in
      let blocked = { (entry g ~effects:true name (Var "!")) with ready = None } in
      ( [ def ], (entry g ~pins:annotate ~effects:true w ty :: blocked :: scope) ) |> fun (d, s) ->
      (* The wrapper is a definition of its own: give both, as mutual recursion. *)
      (d @ [ { wrapper with recursive = true } ], s)
  | `Walk ->
      (* over a list or a type of the program *)
      let named = List.filter (fun d -> (match d.shape with Sum _ -> true | _ -> false) && not (List.mem d.tname g.banned)) g.decls in
      let t = if named = [] || percent g 40 then List (random_type g 1) else let d = pick g named in Named (d.tname, List.map (fun _ -> random_type g 0) d.tparams) in
      let extra = List.init (int g 2) (fun _ -> random_type g 1) in
      let result = random_type g 1 in
      let ty = Fun (t, List.fold_right (fun a b -> Fun (a, b)) extra result) in
      if vars_in ty <> [] then raise No_way;
      let name = new_name g "walk" and s = fresh g "s" in
      let xs = List.map (fun t -> (fresh g "x", t)) extra in
      let self = { (entry g ~effects:true name (Var "!")) with vars = [] } in
      let arms =
        match t with
        | List u -> [ (PList [], []); (let x = fresh g "h" and r = fresh g "l" in (PCons (PVar x, PVar r), [ (x, u); (r, t) ])) ]
        | Named (n, args) ->
            let d = decl g n in
            let sub = List.combine d.tparams args in
            (match d.shape with
            | Sum l -> List.map (fun (c, p) ->
                match p with
                | None -> (PCon (c, None), [])
                | Some p -> (
                    match subst sub p with
                    | Tup l -> let names = List.map (fun t -> (fresh g "p", t)) l in (PCon (c, Some (PTup (List.map (fun (x, _) -> PVar x) names))), names)
                    | p -> let x = fresh g "p" in (PCon (c, Some (PVar x)), [ (x, p) ]))) l
            | _ -> [])
        | _ -> []
      in
      let arm (p, names) =
        let base = bind g (names @ xs) (self :: scope) in
        let smaller = List.filter (fun (_, u) -> u = t) names in
        let ready (x, _) =
          let id y = List.find_map (fun e -> if e.ename = y then Some (y, e.id) else None) base in
          let args = mk t (V x) :: List.map (fun (_, u) -> exp g base (vars_in u = []) 1 u) xs in
          (* What it says must still mean the same where it is put. *)
          let used e = List.filter_map (fun e -> match e.d with V y -> Some y | _ -> None) (e :: subexps e) in
          let needs = (name, self.id) :: List.filter_map id (List.sort_uniq compare (List.concat_map used args)) in
          { (entry g ~effects:true "" result) with ready = Some (mk result (App (mk ty (V name), args))); needs }
        in
        (p, None, exp g (List.map ready smaller @ base) false (depth - 1) result)
      in
      let body = mk result (Case (mk t (V s), List.map arm arms)) in
      let def = { name; params = (PVar s, Some t) :: List.map (fun (x, t) -> (PVar x, Some t)) xs; result = Some result; body; recursive = true } in
      ([ def ], entry g ~effects:true name ty :: scope)
  | `Pair ->
      (* even and odd, more or less *)
      let f = fresh g "even" and h = fresh g "odd" in
      let t = random_type g 0 in
      if vars_in t <> [] then raise No_way;
      let ty = Fun (Int, t) in
      let one name other =
        let n = fresh g "n" in
        let base = entry g n Int :: scope in
        let less = mk Int (Bin ("-", mk Int (V n), mk Int (IntL 1L))) in
        let body = mk t (If (mk Bool (Bin ("<=", mk Int (V n), mk Int (IntL 0L))), exp g base false (depth - 1) t, mk t (App (mk ty (V other), [ less ])))) in
        { name; params = [ (PVar n, if percent g 50 then Some Int else None) ]; result = None; body; recursive = true }
      in
      let a = one f h in
      let b = one h f in
      ([ a; b ], entry g ~pins:false ~effects:true f ty :: entry g ~pins:false ~effects:true h ty :: scope)

and plain g scope depth ~vars ~annotate args result =
  let name = if percent g 12 && List.length args = 2 then pick g [ "+++"; "**"; "<=>"; "^^"; "-->"; "%%"; "+-"; "*|"; "<+>" ] else new_name g "f" in
  let params = List.map (fun t -> let p, names = pattern g ~sure:true (if percent g 25 then 2 else 0) t in
    match (p, t) with
    | PWild, Var _ -> let x = fresh g "x" in ((PVar x, t), [ (x, t) ])
    | _ -> ((p, t), names)) args in
  let names = List.concat_map snd params in
  if List.length (List.sort_uniq compare (List.map fst names)) < List.length names then raise No_way;
  let pins = annotate && vars = [] in
  let body = exp g (bind g ~pins:annotate names scope) (annotate && vars_in result = []) depth result in
  let annotation t = if annotate && (vars_in t = [] || vars <> []) then Some t else None in
  let whole = List.for_all (fun t -> vars_in t = []) (result :: args) in
  let def = { name; params = List.map (fun (p, t) -> (p, annotation t)) (List.map fst params); result = annotation result; body; recursive = false } in
  ([ def ], entry g ~vars ~pins:(pins && whole) ~effects:true name (List.fold_right (fun a b -> Fun (a, b)) args result) :: scope)

(* Types *)

let new_types g home : item list =
  let make tname tparams others =
    let field_type () =
      if tparams <> [] && percent g 45 then Var (pick g tparams)
      else if others <> [] && percent g 40 then (
        let n, ps = pick g others in
        let t = Named (n, List.map (fun a -> Var a) ps) in
        match int g 4 with 0 -> List t | 1 -> Opt t | _ -> t)
      else random_type g ~caps:(if percent g 93 then [ Cmp; Show ] else []) 1
    in
    let shape =
      if others = [] && percent g 40 then
        let names = List.filteri (fun i _ -> i < 2 + int g 3) (List.sort (fun _ _ -> int g 3 - 1) [ "fa"; "fb"; "fc"; "fd"; "fe"; "name"; "size" ]) in
        Record (List.map (fun f -> (f, field_type ())) (List.sort_uniq compare names))
      else
        let ctor i =
          let c = Printf.sprintf "%s%c" tname (Char.chr (65 + i)) in
          let simple_payload () = if percent g 45 then None else Some (if tparams <> [] then Var (List.hd tparams) else random_type g ~caps:[ Cmp; Show ] 0) in
          let payload = if i = 0 then simple_payload () else match int g 4 with
            | 0 -> None
            | 1 -> Some (field_type ())
            | _ -> Some (Tup (List.init (2 + int g 2) (fun _ -> field_type ()))) in
          (c, payload)
        in
        Sum (List.init (1 + int g 4) ctor)
    in
    { tname; tparams; shape; deriving = []; home }
  in
  let params () = if percent g 65 then [] else if percent g 75 then [ "a" ] else [ "a"; "b" ] in
  let one () =
    let n = Printf.sprintf "T%d" (next g) in
    let ps = params () in
    if percent g 15 then
      let m = Printf.sprintf "T%d" (next g) in
      let both = [ (n, ps); (m, ps) ] in
      [ make n ps both; make m ps both ]
    else [ make n ps (if percent g 45 then [ (n, ps) ] else []) ]
  in
  let rec attempt k =
    if k = 0 then raise No_way
    else
      let decls = one () in
      let ok =
        List.for_all (fun d -> match d.shape with
          | Record l ->
              (* Records with the same fields are the same type. *)
              not (List.exists (fun o -> match o.shape with Record m -> List.map fst m = List.map fst l | _ -> false) g.decls)
              && List.for_all (fun a -> List.exists (fun (_, t) -> List.mem a (vars_in t)) l) d.tparams
          | Sum l -> List.for_all (fun a -> List.exists (fun (_, t) -> match t with Some t -> List.mem a (vars_in t) | None -> false) l) d.tparams) decls
      in
      if ok then decls else attempt (k - 1)
  in
  let decls = attempt 20 in
  let before = g.decls in
  g.decls <- decls @ before;
  let payloads = List.concat_map (fun d -> match d.shape with Sum l -> List.filter_map snd l | Record l -> List.map snd l) decls in
  let vars = List.concat_map (fun d -> d.tparams) decls in
  let rigid = g.rigid in
  (* Suppose the instances exist, and see if their parts have what they need. *)
  let possible name cap =
    g.rigid <- List.map (fun a -> (a, [ Show; Eqm; Ord; Cmp ])) vars @ rigid;
    g.decls <- List.map (fun d -> { d with deriving = [ name ] }) decls @ before;
    let r = List.for_all (can g cap) payloads in
    g.rigid <- rigid;
    r
  in
  let show = possible "Show" Show in
  let eq = possible "Eq" Eqm in
  let ord = eq && possible "Ord" Ord in
  let deriving = (if show && percent g 95 then [ "Show" ] else []) @ (if eq && percent g 60 then "Eq" :: (if ord && percent g 85 then [ "Ord" ] else []) else []) in
  let decls = List.map (fun d -> { d with deriving }) decls in
  g.decls <- decls @ before;
  [ Types decls ]

(* Instances of Eq, Ord or Show written by hand, for the last type. *)
let own_instances g scope : item list =
  match g.decls with
  | ({ tparams = []; deriving; shape = Sum _; _ } as d) :: before when percent g 45 ->
      let t = Named (d.tname, []) in
      let banned = g.banned and pure = g.pure in
      g.banned <- d.tname :: banned;
      g.pure <- true;
      Fun.protect ~finally:(fun () -> g.banned <- banned; g.pure <- pure) (fun () ->
          let library_only = List.filter (fun e -> not e.local) (visible g scope) in
          let key result =
            let x = fresh g "k" in
            let arms = match d.shape with
              | Sum l -> List.map (fun (c, p) ->
                  let p, names = match p with None -> (None, []) | Some p -> let q, b = pattern g ~sure:true 2 p in (Some q, b) in
                  (* No values of the type itself, but their names hide others. *)
                  let names = List.map (fun (x, t) -> (x, if List.exists (function Named (n, _) -> n = d.tname | _ -> false) (parts t) then Var "!" else t)) names in
                  (PCon (c, p), None, exp g (bind g names library_only) true 2 result)) l
              | _ -> [] in
            mk (Fun (t, result)) (Fn ([ (PVar x, Some t) ], mk result (Case (mk t (V x), arms))))
          in
          let two f = [ (PVar "p", None); (PVar "q", None) ], f (mk t (V "p")) (mk t (V "q")) in
          let k = key (random_type g ~caps:[ Ord ] 1) in
          let kt = match k.t with Fun (_, r) -> r | _ -> assert false in
          let app x = mk kt (App (k, [ x ])) in
          let impl itrait name (params, body) =
            Impl { itrait; itype = t; requires = []; equations = [ { name; params; result = None; body; recursive = false } ] } in
          let have = List.mem in
          let eq = if have "Eq" deriving then [] else [ impl "Eq" "==" (two (fun a b -> mk Bool (Bin ("==", app a, app b)))) ] in
          let ord = if have "Ord" deriving then [] else [ impl "Ord" "compare" (two (fun a b -> mk Ordering (App (mk (Fun (kt, Fun (kt, Ordering))) (V "compare"), [ app a; app b ])))) ] in
          let show = if have "Show" deriving then [] else [ impl "Show" "show" ([ (PVar "p", None) ], mk Str (App (key Str, [ mk t (V "p") ]))) ] in
          g.decls <- { d with deriving = [ "Show"; "Eq"; "Ord" ] } :: before;
          show @ eq @ ord)
  | _ -> []

let new_trait g scope home : item list * entry list * entry list =
  let trname = Printf.sprintf "C%d" (next g) in
  let a = Var "a" in
  let before = g.rigid in
  let signature () = pick g [ Fun (a, Int); Fun (a, Str); Fun (a, Fun (a, Bool)); Fun (Int, Fun (a, a)); Fun (a, Fun (a, a)); Fun (a, List a); Fun (a, Fun (Int, Int)) ] in
  let library = List.filter (fun e -> not e.local) (visible g scope) in
  let methods = List.init (1 + int g 3) (fun _ -> (shared_name g home "m", signature ())) in
  (* In the trait and its impls, these names stand for the methods. *)
  let library_only = List.filter (fun e -> not (List.mem_assoc e.ename methods)) library in
  let method_entries l = List.map (fun (m, t) -> entry g ~vars:[ ("a", [ Can trname ]) ] ~pins:false ~effects:true m t) l in
  let define ?(rigid = []) scope name ty depth =
    g.rigid <- rigid @ before;
    Fun.protect ~finally:(fun () -> g.rigid <- before) (fun () ->
        let args, r = split_fun ty in
        let params = List.map (fun t -> (fresh g "x", t)) args in
        let body = exp g (bind g params scope) false depth r in
        { name; params = List.map (fun (x, _) -> (PVar x, None)) params; result = None; body; recursive = false })
  in
  let with_defaults = List.mapi (fun i (m, t) ->
    (* a default uses the methods before it, which have none *)
    if i > 0 && percent g 40 then
      (m, t, Some (define ~rigid:[ ("a", [ Can trname ]) ] (method_entries (take 1 methods) @ library_only) m t 2))
    else (m, t, None)) methods in
  let trait = { trname; methods = with_defaults } in
  let targets =
    let named = List.filter (fun d -> not (List.mem d.tname g.banned) && (match d.shape with Sum _ -> true | _ -> false)) g.decls in
    [ (Int, []); (Str, []); (Bool, []); (Unit, []); (Float, []); (Char, []); (Ordering, []) ]
    @ (if percent g 60 then [ (List (Var "b"), [ "b" ]) ] else [])
    @ (if percent g 40 then [ (Opt (Var "b"), [ "b" ]) ] else [])
    @ (if percent g 30 then [ (Tup [ Var "b"; Var "c" ], [ "b"; "c" ]) ] else [])
    @ List.map (fun d -> (Named (d.tname, List.map (fun a -> Var (if a = "a" then "b" else "c")) d.tparams), List.map (fun a -> if a = "a" then "b" else "c") d.tparams)) (List.filter (fun _ -> percent g 50) named)
  in
  let targets = (Int, []) :: List.filter (fun (t, _) -> t <> Int && percent g 55) targets in
  let impl (t, vars) =
    let requires = List.filter_map (fun a -> if percent g 80 then Some (trname, a) else None) vars in
    let rigid = List.map (fun a -> (a, if List.mem (trname, a) requires then [ Can trname ] else [])) vars in
    let equations = List.filter_map (fun (m, ty, default) ->
      if default <> None && percent g 60 then None
      else
        let scope = if requires = [] then library_only else method_entries (take 1 methods) @ library_only in
        Some (define ~rigid scope m (subst [ ("a", t) ] ty) 3)) with_defaults in
    let i = { itrait = trname; itype = t; requires; equations } in
    g.instances <- (trname, t, requires) :: g.instances;
    Impl i
  in
  let impls = List.filter_map (fun t -> try Some (impl t) with No_way -> None) targets in
  g.traits <- trait :: g.traits;
  let entries = List.map (fun (m, t) -> entry g ~vars:[ ("a", [ Can trname ]) ] ~pins:false ~effects:true m t) methods in
  (Trait trait :: impls, entries @ scope, entries)

let prefixed name e = { e with ename = name ^ "." ^ e.ename }

(* Some items, with the scope after them and what they define. *)
let rec new_items g scope depth home : item list * entry list * entry list =
  let kind = weighted g [ (6, `Functions); (4, `Value); (14, `Print); (2, `Types); ((if home = [] then 1 else 5), `Trait); ((if depth > 0 then 3 else 0), `Module) ] in
  match kind with
  | `Functions ->
      let defs, after = functions g scope 3 in
      let n = List.length after - List.length scope in
      ([ Defs defs ], after, take n after)
  | `Value ->
      let t = random_type g 2 in
      let annotate = has_fun g t || percent g 50 in
      let e = exp g scope annotate 3 t in
      let p, names = if percent g 75 then (let x = if percent g 15 then shared_name g home "g" else new_name g "g" in (PVar x, [ (x, t) ])) else pattern g ~sure:true ~notes:false 2 t in
      if names = [] then raise No_way;
      let after = bind g ~pins:annotate names scope in
      ([ Value (p, (if annotate then Some t else None), e) ], after, take (List.length names) after)
  | `Print ->
      let e = if percent g 75 then printing g scope 4 else exp g scope true 3 Unit in
      ([ Value (PUnit, None, e) ], scope, [])
  | `Types ->
      let types = new_types g home in
      (types @ own_instances g scope, scope, [])
  | `Trait -> new_trait g scope home
  | `Module ->
      let name, items, added = new_module g scope depth home in
      ([ Module (name, items) ], added @ scope, added)

and new_module g scope depth home =
      let name = Printf.sprintf "M%d" (next g) in
      let rec go n scope items added =
        if n = 0 then (items, added)
        else
          let more, scope, new_ = new_items g scope (depth - 1) (home @ [ name ]) in
          go (n - 1) scope (items @ more) (new_ @ added)
      in
      let items, added = go (1 + int g 4) scope [] [] in
      (* only the last definition of a name can be seen from outside *)
      (name, items, List.map (prefixed name) added)

(** The program of a seed. *)
let generate ?(size = 14) (seed : int) : program =
  let g = { st = Random.State.make [| seed |]; count = 0; decls = []; traits = []; instances = []; rigid = []; banned = []; pure = false; taken = [] } in
  let w = new_world 0 in
  let env = ref (first_env w) in
  let stops = percent g 8 in
  let program = ref [] and scope = ref (library_scope g) and finished = ref false in
  let modules = ref [] in
  let restore (d, t, i) = g.decls <- d; g.traits <- t; g.instances <- i; g.rigid <- []; g.banned <- []; g.pure <- false in
  let tries = ref (size * 6) in
  let n = ref (size / 2 + int g size) in
  let files = ref (if percent g 40 then 1 + int g 3 else 0) in
  while !n > 0 && !tries > 0 && not !finished do
    decr tries;
    let before = (g.decls, g.traits, g.instances) in
    match
      if !files > 0 then (
        decr files;
        let name, items, added = new_module g !scope 2 [] in
        ([ File (name, items) ], added @ !scope, added))
      else if !modules <> [] && percent g 10 then (
        let m = pick g !modules in
        let prefix = m ^ "." in
        let k = String.length prefix in
        let opened = List.filter_map (fun e ->
          if String.starts_with ~prefix e.ename then Some { e with ename = String.sub e.ename k (String.length e.ename - k) } else None) !scope in
        (* A name of two used modules stands for neither. *)
        if List.exists (fun e -> Env.mem ("used " ^ e.ename) !env) opened then raise No_way;
        let opened = List.filter (fun e -> not (Env.mem ("own " ^ e.ename) !env)) opened in
        ([ Use m ], opened @ !scope, []))
      else new_items g !scope 2 []
    with
    | exception No_way -> restore before
    | items, after, _ -> (
        w.steps <- 30_000;
        match List.fold_left (fun env item -> fst (run_item w env item)) !env items with
        | env' ->
            env := env'; scope := after; program := !program @ items; decr n;
            List.iter (function Module (m, _) | File (m, _) -> modules := m :: !modules | Use m -> modules := List.filter (( <> ) m) !modules | _ -> ()) items
        | exception Error _ -> if stops then (program := !program @ items; finished := true) else restore before
        | exception (Discard | Stack_overflow) -> restore before)
  done;
  !program

(* -------------------------------------------------------------------------- *)
(* Simpler variants                                                            *)
(* -------------------------------------------------------------------------- *)

let rec drop_each = function [] -> [] | x :: l -> l :: List.map (fun l -> x :: l) (drop_each l)

let rec each f = function [] -> [] | x :: l -> List.map (fun x -> x :: l) (f x) @ List.map (fun l -> x :: l) (each f l)

(* A plain value of a type without variables or functions. *)
let rec plain_value t =
  let e d = Some (mk t d) in
  match t with
  | Int -> e (IntL 1L) | Float -> e (FloatL 1.0) | Bool -> e (BoolL true) | Char -> e (CharL 'a') | Str -> e (StrL "a")
  | Unit -> e UnitL | Ordering -> e (Con ("LT", None))
  | List u -> Stdlib.Option.bind (plain_value u) (fun u -> e (ListE [ u ]))
  | Opt u -> Stdlib.Option.bind (plain_value u) (fun u -> e (Con ("Some", Some u)))
  | Tup l -> let l = List.filter_map plain_value l in (match t with Tup m when List.compare_lengths l m = 0 -> e (TupE l) | _ -> None)
  | _ -> None

let is_plain e = match e.d with IntL _ | FloatL _ | BoolL _ | CharL _ | StrL _ | UnitL | V _ | Con (_, None) -> true | _ -> false

let rec smaller_exp e : exp list =
  let w d = { e with d } in
  let instead =
    if is_plain e then []
    else
      (match plain_value e.t with Some p when p <> e -> [ p ] | _ -> [])
      @ List.filter (fun s -> s.t = e.t) (subexps e)
  in
  let one f a = List.map f (smaller_exp a) in
  let list f l = List.map f (each smaller_exp l) in
  let fields f l = List.map f (each (fun (n, a) -> one (fun a -> (n, a)) a) l) in
  let inside =
    match e.d with
    | App (f, l) -> list (fun l -> w (App (f, l))) l @ one (fun f -> w (App (f, l))) f
    | Fn (p, b) -> one (fun b -> w (Fn (p, b))) b
    | Let (p, t, a, b) -> one (fun a -> w (Let (p, t, a, b))) a @ one (fun b -> w (Let (p, t, a, b))) b
    | LetFun (d, b) -> List.map (fun d -> w (LetFun (d, b))) (each smaller_def d) @ one (fun b -> w (LetFun (d, b))) b
    | If (a, b, c) -> one (fun a -> w (If (a, b, c))) a @ one (fun b -> w (If (a, b, c))) b @ one (fun c -> w (If (a, b, c))) c
    | Case (a, l) ->
        (if List.length l > 1 then List.map (fun l -> w (Case (a, l))) (drop_each l) else [])
        @ one (fun a -> w (Case (a, l))) a
        @ List.map (fun l -> w (Case (a, l)))
            (each (fun (p, g, b) ->
               (match g with Some g -> (p, None, b) :: one (fun g -> (p, Some g, b)) g | None -> [])
               @ one (fun b -> (p, g, b)) b) l)
    | Bin (o, a, b) -> one (fun a -> w (Bin (o, a, b))) a @ one (fun b -> w (Bin (o, a, b))) b
    | Neg a -> one (fun a -> w (Neg a)) a
    | Deref a -> one (fun a -> w (Deref a)) a
    | TupE l -> list (fun l -> w (TupE l)) l
    | ListE l -> (if List.length l > 1 then List.map (fun l -> w (ListE l)) (drop_each l) else []) @ list (fun l -> w (ListE l)) l
    | Range (a, b) -> one (fun a -> w (Range (a, b))) a @ one (fun b -> w (Range (a, b))) b
    | Comp (a, q) ->
        (if List.length q > 1 then List.map (fun q -> w (Comp (a, q))) (drop_each q) else [])
        @ one (fun a -> w (Comp (a, q))) a
        @ List.map (fun q -> w (Comp (a, q))) (each (function Gen (p, s) -> one (fun s -> Gen (p, s)) s | Cond c -> one (fun c -> Cond c) c) q)
    | RecE (n, l) -> fields (fun l -> w (RecE (n, l))) l
    | With (a, l) -> one (fun a -> w (With (a, l))) a @ fields (fun l -> w (With (a, l))) l
    | Field (a, f) -> one (fun a -> w (Field (a, f))) a
    | Con (c, Some a) -> one (fun a -> w (Con (c, Some a))) a
    | Block (s, a) ->
        (if List.length s > 1 then List.map (fun s -> w (Block (s, a))) (drop_each s) else [ a ])
        @ one (fun a -> w (Block (s, a))) a
        @ List.map (fun s -> w (Block (s, a))) (each (function Do e -> one (fun e -> Do e) e | Def (p, t, e) -> one (fun e -> Def (p, t, e)) e) s)
    | _ -> []
  in
  instead @ inside

and smaller_def (d : def) : def list = List.map (fun body -> { d with body }) (smaller_exp d.body)

let rec smaller_item item : item list =
  match item with
  | Defs l -> (if List.length l > 1 then List.map (fun l -> Defs l) (drop_each l) else []) @ List.map (fun l -> Defs l) (each smaller_def l)
  | Value (p, t, e) -> List.map (fun e -> Value (p, t, e)) (smaller_exp e)
  | Module (n, l) -> List.map (fun l -> Module (n, l)) (drop_each l @ each smaller_item l)
  | File (n, l) -> List.map (fun l -> File (n, l)) (drop_each l @ each smaller_item l)
  | Impl i -> List.map (fun equations -> Impl { i with equations }) (each smaller_def i.equations)
  | Trait t ->
      List.map (fun methods -> Trait { t with methods })
        (drop_each t.methods
        @ each (fun (m, ty, d) -> match d with None -> [] | Some d -> List.map (fun d -> (m, ty, Some d)) (smaller_def d)) t.methods)
  | Types l ->
      List.map (fun l -> Types l)
        (each (fun d -> match d.shape with
           | Sum c when List.length c > 1 -> List.map (fun c -> { d with shape = Sum c }) (drop_each c)
           | _ -> []) l)
  | Use _ -> []

(** Variants of a program with something left out or replaced, the largest cuts
    first. Some do not make sense. *)
let smaller (p : program) : program list =
  let n = List.length p in
  let halves =
    List.concat_map (fun size ->
      if size < 2 then []
      else List.init ((n + size - 1) / size) (fun i -> List.filteri (fun j _ -> j / size <> i) p)) [ n / 2; n / 4; n / 8 ]
  in
  halves @ drop_each p @ each smaller_item p
