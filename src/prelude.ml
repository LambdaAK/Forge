(** The standard prelude, and its concatenation with programs.

    When compiling or interpreting a user [.forge] file, the prelude text is
    prepended so canonical traits (e.g. [Monad]) are in scope. The REPL loads
    the prelude once at startup via its contents only — it does not prepend
    when evaluating that file again. *)

let prelude_basename = "prelude.forge"

(** The text of the prelude ([prelude/prelude.forge] when Forge was built). *)
let contents () : string = Embedded.prelude

(** Whether [source] is the prelude itself, which must not be prepended to
    itself. *)
let is_prelude (source : string) : bool = String.equal source Embedded.prelude

(** A file holding the prelude, for an editor to open: that of the source tree
    [src_path] is in, else a copy in the temporary directory. *)
let file_to_show ~(src_path : string) : string =
  let same p = try String.equal (In_channel.with_open_bin p In_channel.input_all) Embedded.prelude with Sys_error _ -> false in
  let absolute p = if Filename.is_relative p then Filename.concat (Sys.getcwd ()) p else p in
  let rec search dir =
    let p = Filename.concat dir ("prelude/" ^ prelude_basename) in
    if same p then Some p
    else
      let parent = Filename.dirname dir in
      if String.equal parent dir then None else search parent
  in
  match search (Filename.dirname (absolute src_path)) with
  | Some p -> p
  | None -> (
      match search (Sys.getcwd ()) with
      | Some p -> p
      | None ->
          let p = Filename.concat (Filename.get_temp_dir_name ()) ("forge-" ^ prelude_basename) in
          (if not (same p) then
             try Out_channel.with_open_bin p (fun oc -> output_string oc Embedded.prelude)
             with Sys_error _ -> ());
          p)

(** Prepend prelude to program source for compile / interpret. *)
let prepend_to_source ?(enabled = true) (source : string) : string =
  if not enabled || is_prelude source then source
  else
    let p = contents () in
    if p = "" then source else p ^ "\n" ^ source

(** Number of top-level definitions when [frag] parses as a program (used for
    the exact [full_source] prefix [String.sub full_source 0 delta] so the
    prelude boundary matches lexer byte positions in that buffer — avoids a
    second read of the prelude file disagreeing with [prepend_to_source]. *)
let defn_count_for_source_fragment (frag : string) : int =
  if frag = "" then 0
  else
    let open Lex in
    let open Parser.ProgramParser in
    let tokens = lex (frag |> String.to_seq |> List.of_seq) in
    match
      Parser.ParserUtils.with_memory (fun () ->
          program_parser (List.map (fun t -> t.token_type) tokens))
    with
    | Some (prog, _) -> List.length prog
    | None -> 0

(** Number of top-level definitions when the prelude text is parsed alone (with
    the same [p ^ "\\n"] separator as [prepend_to_source]). Used to turn on
    user-region id spans after the prelude block in [condense_program]. *)
let defn_count_when_parsed () : int =
  let p = contents () in
  if p = "" then 0 else defn_count_for_source_fragment (p ^ "\n")
