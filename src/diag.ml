(** Diagnostics shared by the command-line drivers (interpreter, compiler,
    REPL, IR dumper): turn the exceptions raised by each stage into one-line
    messages for the user. *)

(** An error inside a specific file (used for imported files). *)
exception Located of string * int * string

let strip_prefix ~prefix s =
  if String.starts_with ~prefix s then
    String.sub s (String.length prefix) (String.length s - String.length prefix)
  else s

(** Remove internal prefixes such as ["forge: "] or ["Other error: "] that the
    individual stages put in front of their messages. *)
let clean (msg : string) : string =
  msg
  |> strip_prefix ~prefix:"forge: "
  |> strip_prefix ~prefix:"parser: "
  |> strip_prefix ~prefix:"Other error: "
  |> strip_prefix ~prefix:"Error: "
  |> String.trim

let located file line msg = Printf.sprintf "%s:%d: %s" file line (clean msg)

(** [message_of_exn ~file e] is the user-facing message for an exception
    raised while processing [file], or [None] for exceptions that indicate an
    internal bug (those are re-raised by the drivers). *)
let message_of_exn ~(file : string) (e : exn) : string option =
  match e with
  | Lex.Lex_error (msg, line) -> Some (located file line msg)
  | Parser.Parse_error (msg, line) -> Some (located file line msg)
  | Located (f, line, msg) -> Some (located f line msg)
  | Failure msg -> Some (clean msg)
  | Sys_error msg -> Some msg
  | Stack_overflow -> Some "stack overflow (recursion too deep)"
  | Out_of_memory -> Some "out of memory"
  | Typecheck.TypeFailure -> Some "type error: type inference failed"
  | _ -> None

(** {!clean}, and without the echo of the whole (desugared) definition. *)
let clean_type_error (msg : string) : string =
  let prefix = "Type inference failed while checking definition: " in
  let msg = clean msg in
  if not (String.starts_with ~prefix msg) then msg
  else
    let msg = strip_prefix ~prefix msg in
    let cut = "\n  in: " in
    let n = String.length cut in
    let rec find i =
      if i + n > String.length msg then None
      else if String.sub msg i n = cut then Some i
      else find (i + 1)
    in
    match find 0 with Some i -> String.sub msg 0 i | None -> "type inference failed"

(** The likely cause of a type error in the definition that starts on [line]
    of [source]: a line that starts where the one before it does, and that is
    read as more arguments for it because no [;] is between them. *)
let missing_semicolon ~(source : string) ~(line : int) : string option =
  let column (t : Lex.token) =
    match String.rindex_from_opt source (max 0 (t.byte_start - 1)) '\n' with
    | Some i when t.byte_start > 0 -> t.byte_start - i - 1
    | _ -> t.byte_start
  in
  let starts_definition (t : Lex.token) =
    match t.token_type with
    | Let | Type | Trait | Impl | ModKw | Use | Import | MacroRules | End -> column t = 0
    | _ -> false
  in
  (* [first]: the first token of the line of [prev]. *)
  let rec go (first : Lex.token) (prev : Lex.token) = function
    | (t : Lex.token) :: _ when starts_definition t -> None
    | t :: rest when t.line = prev.line -> go first t rest
    | t :: rest ->
        if
          Lex.ends_expression prev.token_type && Lex.starts_expression t.token_type
          && (column t = column first || column t = 0)
        then
          Some
            (if column t = 0 then
               Printf.sprintf
                 "line %d is read as part of this definition: at the top level, write `let () = ...` to run \
                  something"
                 t.line
             else
               Printf.sprintf
                 "line %d is read as more arguments for line %d: put `;` between them, inside `{ }`"
                 t.line first.line)
        else go t t rest
    | [] -> None
  in
  match Lex.lex (List.of_seq (String.to_seq source)) with
  | exception _ -> None
  | tokens -> (
      match List.filter (fun (t : Lex.token) -> t.line >= line) tokens with
      | t :: rest -> go t t rest
      | [] -> None)

let type_error_message (e : Typecheck.type_error) : string =
  "type error: " ^ clean_type_error (Typecheck.string_of_type_check_error e)

let runtime_error_message (e : Ceval.eval_error) : string =
  match e with
  | Ceval.Located (w, msg) -> Loc.runtime_message w msg
  | _ -> "runtime error: " ^ clean (Ceval.string_of_eval_error e)

(** The interpreted program ran out of stack (same message as the native
    runtime). *)
let runtime_stack_overflow =
  "runtime error: stack overflow (too deep a recursion; FORGE_STACK_MB sets the stack size)"

(** Print a warning on stderr (after the program's output so far). *)
let warn (msg : string) : unit =
  flush stdout;
  prerr_endline ("warning: " ^ clean msg)

(** Print [error: msg] on stderr (after flushing the program's own output)
    and exit with status 1. *)
let die (msg : string) : 'a =
  flush stdout;
  prerr_endline ("error: " ^ msg);
  exit 1

(** Number of lines contributed by a prepended prefix (the prelude) of
    [prefix_bytes] bytes of [source]. *)
let lines_in_prefix (source : string) (prefix_bytes : int) : int =
  let n = ref 0 in
  for i = 0 to min prefix_bytes (String.length source) - 1 do
    if source.[i] = '\n' then incr n
  done;
  !n

(** Run [f] (which lexes/parses a buffer made of [prefix_lines] lines of
    prelude followed by [file]) and re-raise lexer/parser errors as
    [Located] errors pointing into the right file. *)
let with_source_lines ~(file : string) ?(prefix_lines = 0) (f : unit -> 'a) : 'a =
  let where line =
    if line <= prefix_lines then ("prelude.forge", line) else (file, line - prefix_lines)
  in
  try f () with
  | Lex.Lex_error (msg, line) ->
      let f', l' = where line in
      raise (Located (f', l', msg))
  | Parser.Parse_error (msg, line) ->
      let f', l' = where line in
      raise (Located (f', l', msg))

(** Lex and parse [source], the text of [file] (no prelude prefix). *)
let parse_file_source ~(file : string) (source : string) : Expr.program =
  let outer = !Loc.file in
  Loc.file := Some file;
  Fun.protect ~finally:(fun () -> Loc.file := outer) @@ fun () ->
  with_source_lines ~file (fun () ->
      Parser.parse_program_tokens (Lex.lex (source |> String.to_seq |> List.of_seq)))
