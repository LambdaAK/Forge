(** Programs with mistakes, and what compilers may say about them. *)

(** [source] with some names in the place of others, so that most programs
    still parse, and few are right. *)
let rewired (state : Random.State.t) (source : string) : string =
  let is_name c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '_' || c = '.' in
  let keywords =
    [ "let"; "rec"; "in"; "fn"; "if"; "then"; "else"; "case"; "do"; "when"; "end"; "where"; "type"; "of"; "and"; "with";
      "trait"; "impl"; "for"; "val"; "requires"; "mod"; "use"; "import"; "file" ]
  in
  let rec split i acc =
    if i >= String.length source then List.rev acc
    else
      let kind = is_name source.[i] in
      let j = ref i in
      while !j < String.length source && is_name source.[!j] = kind do incr j done;
      split !j (String.sub source i (!j - i) :: acc)
  in
  let parts = Array.of_list (split 0 []) in
  let names =
    List.filter (fun i -> is_name parts.(i).[0] && not (List.mem parts.(i) keywords)) (List.init (Array.length parts) Fun.id)
    |> Array.of_list
  in
  let pick () = names.(Random.State.int state (Array.length names)) in
  if Array.length names > 1 then
    for _ = 0 to Random.State.int state 2 do
      parts.(pick ()) <- parts.(pick ())
    done;
  String.concat "" (Array.to_list parts)

(** Whether two lines say the same. The compilers find the errors of one
    definition in another order, so which types do not match can differ; and
    when [first] is false, which error comes first. *)
let same_types ~(first : bool) (x : string) (y : string) : bool =
  let cut text s =
    let n = String.length text in
    let rec find i =
      if i + n > String.length s then None else if String.sub s i n = text then Some (String.sub s 0 (i + n)) else find (i + 1)
    in
    find 0
  in
  let rest s = if first then cut "cannot match" s else cut ": type error" s in
  String.equal x y || (String.starts_with ~prefix:"error: " x && rest x <> None && rest x = rest y)
