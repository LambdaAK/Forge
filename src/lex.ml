type token_type =
  | Integer of int
  | FloatToken of float
  | Boolean of bool
  | CharToken of char
  | StringToken of string
  | Unit
  | Id of string
  | Assign
  | Fn
  | For
  | Arrow
  | If
  | Then
  | Else
  | LParen
  | RParen
  | Colon
  | SwitchArrow
  | Pipe
  | Pipeline
  | Case
  | When
  | Do
  | Plus
  | Minus
  | Times
  | Divide
  | Mod
  | Opposite
  | LT
  | GT
  | LE
  | GE
  | EQ
  | NE
  | AND
  | OR
  | IntegerType
  | BooleanType
  | StringType
  | CharType
  | UnitType
  | FloatType
  | LBracket
  | RBracket
  | In
  | BindArrow
  | LBrace
  | RBrace
  | Let
  | Rec
  | And
  | Comma
  | WildcardPattern
  | ConsToken
  | Semicolon
  | Enum
  | Equals
  | Relop of string (* start with = < or >, and are not = *)
  | Addop of string (* start with + or - *)
  | Mulop of string (* start with * / or % *)
  | Logop of string (* start with | or & *)
  | Type
  | LAngle
  | RAngle
  | Of
  | Dot
  | With
  | Trait
  | Impl
  | Val
  | Where
  | End
  | Requires
  | ModKw
  | Use
  | Import
  | Private  (** the word [private], directly before a definition *)
  | MacroRules
  | Bang  (** directly after a name: a macro call, [name!(...)] *)
  | Deref  (** any other [!]: the contents of a reference *)
  | Dollar

type token = {
  token_type : token_type;
  line : int;
  byte_start : int;
  byte_end : int;
}

let string_of_token_type : token_type -> string = function
  | Boolean b -> let s : string = string_of_bool b in

                 "<boolean: " ^ s ^ ">"
  | Integer n ->
      let s : string = string_of_int n in
      "<integer: " ^ s ^ ">"
  | CharToken c -> "<char: " ^ String.make 1 c ^ ">"
  | StringToken s -> "<string: " ^ s ^ ">"
  | FloatToken f ->
      let s : string = string_of_float f in
      "<float: " ^ s ^ ">"
  | Unit -> "<unit>"
  | FloatType -> "<float type>"
  | Id s -> "<id: " ^ s ^ ">"
  | Fn -> "<fn>"
  | For -> "<for>"
  | Arrow -> "<arrow>"
  | Assign -> "<assign>"
  | If -> "<if>"
  | Then -> "<then>"
  | Else -> "<else>"
  | LParen -> "<lparen>"
  | RParen -> "<rparen>"
  | Colon -> "<colon>"
  | SwitchArrow -> "<switch arrow>"
  | Plus -> "<plus>"
  | Minus -> "<minus>"
  | Times -> "<times>"
  | Divide -> "<divide>"
  | Mod -> "<mod>"
  | Opposite -> "<opposite>"
  | LT -> "<LT>"
  | GT -> "<GT>"
  | LE -> "<LE>"
  | GE -> "<GE>"
  | EQ -> "<EQ>"
  | NE -> "<NE>"
  | OR -> "<or>"
  | AND -> "<and>"
  | IntegerType -> "<integer type>"
  | BooleanType -> "<boolean type>"
  | StringType -> "<string type>"
  | CharType -> "<char type>"
  | UnitType -> "<unit type>"
  | LBracket -> "<left bracket>"
  | RBracket -> "<right bracket>"
  | BindArrow -> "<bind arrow>"
  | In -> "<in>"
  | LBrace -> "<lbrace>"
  | RBrace -> "<rbrace>"
  | Let -> "<let>"
  | Rec -> "<rec>"
  | And -> "<and>"
  | Comma -> "<comma>"
  | WildcardPattern -> "<wildcard pattern>"
  | ConsToken -> "<cons token>"
  | Pipe -> "<pipe>"
  | Pipeline -> "<pipeline |>"
  | Case -> "<case>"
  | When -> "<when>"
  | Do -> "<do>"
  | Semicolon -> "<semicolon>"
  | Enum -> "<enum>"
  | Relop s -> "<relop: " ^ s ^ ">"
  | Addop s -> "<addop: " ^ s ^ ">"
  | Mulop s -> "<mulop: " ^ s ^ ">"
  | Logop s -> "<logop: " ^ s ^ ">"
  | Equals -> "<equals>"
  | Type -> "<type>"
  | LAngle -> "<"
  | RAngle -> ">"
  | Of -> "<of>"
  | Dot -> "<dot>"
  | With -> "<with>"
  | Trait -> "<trait>"
  | Impl -> "<impl>"
  | Val -> "<val>"
  | Where -> "<where>"
  | End -> "<end>"
  | Requires -> "<requires>"
  | ModKw -> "<mod>"
  | Use -> "<use>"
  | Import -> "<import>"
  | Private -> "<private>"
  | MacroRules -> "<macro_rules>"
  | Bang -> "<bang>"
  | Deref -> "<deref>"
  | Dollar -> "<dollar>"
[@@coverage off]

(** [float_to_str]: the shortest [%g] form that reads back as the same float,
    with [.0] added to integral values ([3.0], [0.1], [1e+100], [nan]); the
    native runtime's [ls_float_to_str] prints the same strings. *)
let string_of_forge_float (f : float) : string =
  if Float.is_nan f then "nan"
  else if f = Float.infinity then "inf"
  else if f = Float.neg_infinity then "-inf"
  else
    let rec shortest p =
      let s = Printf.sprintf "%.*g" p f in
      if p >= 17 || float_of_string s = f then s else shortest (p + 1)
    in
    (* At least as many digits as the integer part has, so that -10.0 prints
       as -10.0 and not -1e+01. *)
    let rec int_digits a n = if a >= 10. then int_digits (a /. 10.) (n + 1) else n in
    let a = Float.abs f in
    let s = shortest (if a >= 1. && a < 1e16 then int_digits a 1 else 1) in
    if String.exists (fun c -> c = '.' || c = 'e') s then s else s ^ ".0"

(** Source-like rendering of a token, for diagnostics ("near `let`"). *)
let source_of_token_type : token_type -> string = function
  | Integer n -> string_of_int n
  | FloatToken f -> string_of_forge_float f
  | Boolean b -> string_of_bool b
  | CharToken c -> "'" ^ Char.escaped c ^ "'"
  | StringToken s -> "\"" ^ String.escaped s ^ "\""
  | Unit -> "()"
  | Id s -> s
  | Assign -> ":="
  | Fn -> "fn"
  | For -> "for"
  | Arrow -> "->"
  | If -> "if"
  | Then -> "then"
  | Else -> "else"
  | LParen -> "("
  | RParen -> ")"
  | Colon -> ":"
  | SwitchArrow -> "=>"
  | Pipe -> "|"
  | Pipeline -> "|>"
  | Case -> "case"
  | When -> "when"
  | Do -> "do"
  | Plus -> "+"
  | Minus -> "-"
  | Times -> "*"
  | Divide -> "/"
  | Mod -> "%"
  | Opposite -> "~-"
  | LT -> "<"
  | GT -> ">"
  | LE -> "<="
  | GE -> ">="
  | EQ -> "=="
  | NE -> "!="
  | AND -> "&&"
  | OR -> "||"
  | IntegerType -> "Int"
  | BooleanType -> "Bool"
  | StringType -> "String"
  | CharType -> "Char"
  | UnitType -> "Unit"
  | FloatType -> "Float"
  | LBracket -> "["
  | RBracket -> "]"
  | In -> "in"
  | BindArrow -> "<-"
  | LBrace -> "{"
  | RBrace -> "}"
  | Let -> "let"
  | Rec -> "rec"
  | And -> "and"
  | Comma -> ","
  | WildcardPattern -> "_"
  | ConsToken -> "::"
  | Semicolon -> ";"
  | Enum -> "..."
  | Equals -> "="
  | Relop s | Addop s | Mulop s | Logop s -> s
  | Type -> "type"
  | LAngle -> "<"
  | RAngle -> ">"
  | Of -> "of"
  | Dot -> "."
  | With -> "with"
  | Trait -> "trait"
  | Impl -> "impl"
  | Val -> "val"
  | Where -> "where"
  | End -> "end"
  | Requires -> "requires"
  | ModKw -> "mod"
  | Use -> "use"
  | Import -> "import"
  | Private -> "private"
  | MacroRules -> "macro_rules"
  | Bang | Deref -> "!"
  | Dollar -> "$"
[@@coverage off]

let string_of_token : token -> string =
 fun { token_type; _ } -> string_of_token_type token_type

let take (n : int) (lst : char list) : char list =
  let rec aux acc n l =
    if n <= 0 then List.rev acc
    else match l with [] -> List.rev acc | h :: t -> aux (h :: acc) (n - 1) t
  in
  aux [] n lst

let list_of_string (s : string) = s |> String.to_seq |> List.of_seq

exception LexFailure

(** Raised for malformed input: message and 1-based line number. *)
exception Lex_error of string * int

let line_of_lex_error = ref 1

let lex_error (msg : string) = raise (Lex_error (msg, !line_of_lex_error))

let is_num : char -> bool = function
  | '0' | '1' | '2' | '3' | '4' | '5' | '6' | '7' | '8' | '9' -> true
  | _ -> false

let int_from_char : char -> int = function
  | '0' -> 0
  | '1' -> 1
  | '2' -> 2
  | '3' -> 3
  | '4' -> 4
  | '5' -> 5
  | '6' -> 6
  | '7' -> 7
  | '8' -> 8
  | '9' -> 9
  | _ -> failwith "not an int passed to int_from_char"

(* [65, 90]: uppercase [97, 122]: lowercase 95: underscore *)
let is_letter : char -> bool =
 fun (c : char) ->
  let code : int = Char.code c in
  if (code >= 65 && code <= 90) || (code >= 97 && code <= 122) || code = 95 then
    true
  else false

let is_alpha_num (c : char) = is_letter c || is_num c

let is_bop_prefix : char -> bool = function
  | '+' | '-' | '*' | '/' | '%' | '<' | '>' | '=' | '^' | '|' | '!' -> true
  | _ -> false

let is_special =
  function
  | '+' | '-' | '*' | '/' | '%' | '<' | '>' | '=' | '&' | '|' | ':' | ';' | ',' | '^' | '!'
    -> true
  | _ -> false

let is_addop_prefix = function
  | '+' | '-' | '^' -> true
  | _ -> false

let is_mulop_prefix = function
  | '*' | '/' | '%' -> true
  | _ -> false

let is_relop_prefix = function
  | '<' | '>' | '=' | '!' -> true
  | _ -> false

let is_logop_prefix = function
  | '|' | '&' -> true
  | _ -> false

(* Try to parse a parenthesized operator like (++) or (+++)
   Returns Some (operator_string, remaining_chars) if successful, None otherwise *)
let try_parse_parenthesized_operator (lst : char list) : (string * char list) option =
  let rec collect_operator_chars (lst : char list) (acc : char list) : (char list * char list) option =
    match lst with
    | ')' :: t when acc <> [] -> Some (List.rev acc, t)  (* Found closing paren with operator chars *)
    | h :: t when is_bop_prefix h -> collect_operator_chars t (h :: acc)  (* Keep collecting operator chars *)
    | _ -> None  (* Not an operator or invalid *)
  in
  match lst with
  | h :: _ when is_bop_prefix h ->
      (match collect_operator_chars lst [] with
       | Some (op_chars, remaining) ->
           let op_string = List.fold_left (fun acc c -> acc ^ String.make 1 c) "" op_chars in
           Some (op_string, remaining)
       | None -> None)
  | _ -> None

(* whenever there's a special character, parse an operator *)

let bop_from_char_list (lst : char list) =
  let s : string = List.fold_left (fun acc c -> acc ^ String.make 1 c) "" lst in

  if s = "->" then Arrow
  else if s = "<-" then BindArrow
  else if s = "=>" then SwitchArrow
  else if s = "=" then Equals
  else if s = "!" then Bang
  else if s = "|" then Pipe  (* Single | should be Pipe, not an operator *)
  else
    match lst with
    | h :: _ when is_addop_prefix h -> Addop s
    | h :: _ when is_mulop_prefix h -> Mulop s
    | h :: _ when is_relop_prefix h -> Relop s
    | h :: _ when is_logop_prefix h -> Logop s
    | _ -> failwith "invalid bop passed to bop_from_char_list"

let lex_bop (lst : char list) =
  let rec get_bop_chars (lst : char list) (acc : char list) :
      char list * char list =
    match lst with
    | h :: t when is_special h -> (
        (* Don't combine '>' with another '>' to allow nested type applications
           like Pair<Pair<int>> *)
        (* But DO combine if there's another operator char after, like >>= *)
        (* Also don't combine operators with standalone delimiters like , ; : *)
        match (acc, h) with
        | '>' :: _, '>' -> (
            (* Check if there's another operator character after the second > *)
            (* We want to allow >>= but not >>> (for nested types like Box<Box<Box<int>>>) *)
            match t with
            | next :: _ when is_special next && next <> '>' && next <> ',' && next <> ';' && next <> ':' ->
                (* There's another operator char (not >), so keep building (e.g., >>= ) *)
                get_bop_chars t (h :: acc)
            | _ ->
                (* No continuation or next is >, stop here to allow Pair<Pair<int>> *)
                (List.rev acc, lst))
        | _ :: _, (',' | ';' | ':') -> (List.rev acc, lst)
        | [], (',' | ';' | ':') -> (List.rev acc, lst)
        | _ -> get_bop_chars t (h :: acc))
    | _ ->
        (* no more chars are added to the bop *)
        (List.rev acc, lst)
  in
  let bop_chars, remaining_chars = get_bop_chars lst [] in
  (* Float arithmetic: [+.], [-.], [*.] and [/.] (a float literal never starts
     with a dot, so the dot cannot belong to a number). *)
  let bop_chars, remaining_chars =
    match (bop_chars, remaining_chars) with
    | [ ('+' | '-' | '*' | '/') ], '.' :: rest when (match rest with '.' :: _ -> false | _ -> true) ->
        (bop_chars @ [ '.' ], rest)
    | _ -> (bop_chars, remaining_chars)
  in
  (bop_from_char_list bop_chars, remaining_chars)

let string_of_char = String.make 1
let ( ^^ ) (s : string) (c : char) = s ^ string_of_char c

let keywords =
  [
    ("true", Boolean true);
    ("false", Boolean false);
    ("Int", IntegerType);
    ("Bool", BooleanType);
    ("String", StringType);
    ("Char", CharType);
    ("Unit", UnitType);
    ("if", If);
    ("then", Then);
    ("else", Else);
    ("in", In);
    ("let", Let);
    ("rec", Rec);
    ("and", And);
    ("fn", Fn);
    ("for", For);
    ("case", Case);
    ("when", When);
    ("do", Do);
    ("Float", FloatType);
    ("of", Of);
    ("type", Type);
    ("val", Val);
    ("with", With);
    ("trait", Trait);
    ("impl", Impl);
    ("where", Where);
    ("end", End);
    ("requires", Requires);
    ("mod", ModKw);
    ("use", Use);
    ("import", Import);
    ("macro_rules", MacroRules);
  ]
  |> List.map (fun (s, t) -> (list_of_string s, t))

let rec is_prefix (prefix : 'a list) (lst : 'a list) : bool * char list =
  match (prefix, lst) with
  (* if the prefix is [], return true, lst *)
  | [], _ -> (true, lst)
  (* if the prefix is not [], and the list is [], return false, [] *)
  | _, [] -> (false, [])
  | h1 :: t1, h2 :: t2 -> if h1 = h2 then is_prefix t1 t2 else (false, [])

let rec find_leading_keyword_if_it_exists (lst : char list) kw :
    token_type option * char list =
  (* a keyword is leading if the following holds

     it is a prefix of the list of chars the next character after the keyword is
     not a letter, number, or underscore *)
  match kw with
  | [] -> (None, [])
  | (keyword, token_type) :: t ->
      let is_prefix, remainder = is_prefix keyword lst in
      if is_prefix then
        match remainder with
        | [] -> (Some token_type, [])
        | h :: _ when is_alpha_num h ->
            (* Shorter keyword prefix (e.g. [in] vs [int]); try next keyword. *)
            find_leading_keyword_if_it_exists lst t
        | _ -> (Some token_type, remainder)
      else find_leading_keyword_if_it_exists lst t

let rec lex_int (lst : char list) (acc : int) : token * char list =
  match lst with
  | n :: t when is_num n ->
      let n_int : int = int_from_char n in
      lex_int t ((acc * 10) + n_int)
  | _ -> ({ token_type = Integer acc; line = 0; byte_start = 0; byte_end = 0 }, lst)

let is_num_or_dot : char -> bool = function
  | '.' -> true
  | c -> is_num c

let int_of_literal (acc : string) : int =
  match int_of_string_opt acc with
  | Some n -> n
  | None -> lex_error ("integer literal " ^ acc ^ " is too large")

let float_of_literal (acc : string) : float =
  match float_of_string_opt acc with
  | Some f -> f
  | None -> lex_error ("malformed number " ^ acc)

let rec lex_num (lst : char list) (acc : string) : token * char list =
  let exponent sign rest =
    let rec digits acc = function n :: t when is_num n -> digits (acc ^ string_of_char n) t | l -> (acc, l) in
    let text, rest = digits (acc ^ "e" ^ sign) rest in
    ({ token_type = FloatToken (float_of_literal text); line = 0; byte_start = 0; byte_end = 0 }, rest)
  in
  match lst with
  | ('e' | 'E') :: (n :: _ as rest) when is_num n -> exponent "" rest
  | ('e' | 'E') :: (('+' | '-') as sign) :: (n :: _ as rest) when is_num n ->
      exponent (string_of_char sign) rest
  | '.' :: '.' :: _ ->
      (* stop before .. so the ... enum operator is not consumed into this token *)
      if String.contains acc '.' then
        ( { token_type = FloatToken (float_of_literal acc); line = 0; byte_start = 0; byte_end = 0 }, lst )
      else
        ( { token_type = Integer (int_of_literal acc); line = 0; byte_start = 0; byte_end = 0 }, lst )
  | n :: t when is_num_or_dot n ->
      let n_string : string = string_of_char n in
      lex_num t (acc ^ n_string)
  | _ ->
      (* if theres a ., it's an int if there is not a ., it's a float *)
      if String.contains acc '.' then
        ( {
            token_type = FloatToken (float_of_literal acc);
            line = 0;
            byte_start = 0;
            byte_end = 0;
          },
          lst )
      else
        ( {
            token_type = Integer (int_of_literal acc);
            line = 0;
            byte_start = 0;
            byte_end = 0;
          },
          lst )

let decode_char_escape = function
  | '\\' -> '\\'
  | '\'' -> '\''
  | '"' -> '"'
  | 'n' -> '\n'
  | 't' -> '\t'
  | 'r' -> '\r'
  | '0' -> '\000'
  | c -> lex_error (Printf.sprintf "unknown escape \\%s (write \\\\ for a backslash)" (String.make 1 c))

(* Body of a string literal after the opening quote. *)
let lex_string (lst : char list) (_acc : string) : token * char list =
  let buf = Buffer.create 16 in
  let start = !line_of_lex_error in
  let rec go = function
    | '"' :: t ->
        ( { token_type = StringToken (Buffer.contents buf); line = 0; byte_start = 0; byte_end = 0 },
          t )
    | '\\' :: e :: t ->
        Buffer.add_char buf (decode_char_escape e);
        go t
    | c :: t ->
        if c = '\n' then incr line_of_lex_error;
        Buffer.add_char buf c;
        go t
    | [] ->
        line_of_lex_error := start;
        lex_error "unterminated string literal (missing closing \")"
  in
  go lst

let lex_char_literal (lst : char list) : token * char list =
  match lst with
  | '\\' :: escaped :: '\'' :: rest ->
      let ch = decode_char_escape escaped in
      ( {
          token_type = CharToken ch;
          line = 0;
          byte_start = 0;
          byte_end = 0;
        },
        rest )
  | c :: '\'' :: rest ->
      ( { token_type = CharToken c; line = 0; byte_start = 0; byte_end = 0 },
        rest )
  | _ -> lex_error "malformed character literal (expected 'c' or an escape like '\\n')"

let rec lex_id (lst : char list) (acc : string) : token * char list =
  (* the first char has to be a letter the following characters can be letters,
     numbers, or underscores *)
  match lst with
  | c :: t when is_letter c -> lex_id t (acc ^^ c) (* a letter *)
  | c :: t when is_num c && not (acc = "") ->
      lex_id t (acc ^^ c) (* a digit, and not the first character *)
  | _ ->
      ({ token_type = Id acc; line = 0; byte_start = 0; byte_end = 0 }, lst)

(* Helper functions for token creation and emission *)
let make_token line_number ~start ~end_ token_type =
  { token_type; line = line_number; byte_start = start; byte_end = end_ }

let emit_token line_number ~start ~end_ token_type remaining_chars lex_fn =
  make_token line_number ~start ~end_ token_type :: lex_fn remaining_chars

(* Multi-character sequences that need to be checked before single chars. Order
   matters: longer sequences should come before shorter ones. *)
let multi_char_sequences =
  [
    ([ '('; ')' ], Unit);
    ([ '.'; '.'; '.' ], Enum);
    ([ ':'; ':' ], ConsToken);
    ([ ':'; '=' ], Assign);
    (* [|>] before [|] so [|>] is not split into [|] + [>] *)
    ([ '|'; '>' ], Pipeline);
    ([ '|'; '|' ], OR);
    ([ '&'; '&' ], AND);
    ([ '~'; '-' ], Opposite);
  ]

(* Single-character tokens *)
let single_char_tokens =
  [
    (';', Semicolon);
    (':', Colon);
    (',', Comma);
    ('|', Pipe);
    ('[', LBracket);
    (']', RBracket);
    ('{', LBrace);
    ('}', RBrace);
    (')', RParen);
    ('_', WildcardPattern);
    ('$', Dollar);
    ('.', Dot);
  ]

(* Try to match a multi-character sequence *)
let rec try_multi_char_sequence lst sequences =
  match sequences with
  | [] -> None
  | (char_seq, token_type) :: rest -> (
      let rec matches chars tokens =
        match (chars, tokens) with
        | [], remaining -> Some (token_type, remaining)
        | c :: cs, t :: ts when c = t -> matches cs ts
        | _ -> None
      in
      match matches char_seq lst with
      | Some result -> Some result
      | None -> try_multi_char_sequence lst rest)

(* Try to match a single-character token *)
let try_single_char_token lst tokens =
  match lst with
  | [] -> None
  | h :: t ->
      let rec find_token = function
        | [] -> None
        | (ch, token_type) :: rest ->
            if ch = h then Some (token_type, t) else find_token rest
      in
      find_token tokens

(* Skip single-line comment (// comment until end of line) *)
let rec skip_single_line_comment (lst : char list) : char list =
  match lst with
  | [] -> []
  | '\n' :: _ as rest -> rest  (* Keep the newline for line counting *)
  | _ :: t -> skip_single_line_comment t

(* Skip multi-line comment (/* comment */)
   Returns (remaining_chars, newline_count) *)
let rec skip_multi_line_comment (lst : char list) (newlines : int) : char list * int =
  match lst with
  | [] -> lex_error "unterminated block comment (missing */)"
  | '*' :: '/' :: t -> (t, newlines)  (* End of multi-line comment *)
  | '\n' :: t -> skip_multi_line_comment t (newlines + 1)
  | _ :: t -> skip_multi_line_comment t newlines

(** Number of characters between [lst] and its suffix [rest]. Every sub-lexer
    returns a physical tail of its input, so this walks only the consumed
    prefix (linear overall); it falls back to comparing lengths otherwise. *)
let consumed (lst : char list) (rest : char list) : int =
  let rec go l n =
    if l == rest then Some n
    else match l with [] -> None | _ :: t -> go t (n + 1)
  in
  match go lst 0 with
  | Some n -> n
  | None -> List.length lst - List.length rest

(** In an [impl], an equation that starts a new line ends the one before it:
    a comma is put between them, unless the program has one. (Without it,
    [q x = x] and then [w x = x] would read as [q x = x w x = x].) *)
let separate_impl_methods (tokens : token list) : token list =
  let opens = function LParen | LBracket | LBrace -> true | _ -> false in
  let closes = function RParen | RBracket | RBrace -> true | _ -> false in
  (* Parameters up to [=], at the brackets' depth [d]. A line ends the search,
     outside brackets: the [=] would be that of the method after this one. *)
  let rec equation line d = function
    | { line = l; _ } :: _ when d = 0 && l > line -> false
    | { token_type = Equals; _ } :: _ when d = 0 -> true
    | { token_type = t; _ } :: rest when opens t -> equation line (d + 1) rest
    | { token_type = t; line; _ } :: rest when closes t -> d > 0 && equation line (d - 1) rest
    | { token_type = Id _ | Integer _ | FloatToken _ | Boolean _ | CharToken _ | StringToken _ | Unit
        | WildcardPattern; _ } :: rest ->
        equation line d rest
    | _ :: rest -> d > 0 && equation line d rest
    | [] -> false
  in
  let starts_method = function
    | { token_type = Id _; line; _ } :: rest -> equation line 0 rest
    | { token_type = LParen; _ } :: _ :: { token_type = RParen; line; _ } :: rest -> equation line 0 rest
    | _ -> false
  in
  (* [prev]: the token before. [depth]: of brackets, inside an [impl]'s body,
     or [None] outside. [in_let]: between a [let] and its [=]. *)
  let rec go acc prev depth in_let tokens =
    match tokens with
    | [] -> List.rev acc
    | t :: rest -> (
        let continue ?(in_let = in_let) depth = go (t :: acc) (Some t) depth in_let rest in
        match (depth, prev) with
        | None, _ -> if t.token_type = Impl then header (t :: acc) rest else continue None
        | Some 0, Some p
          when t.line > p.line && (not in_let) && p.token_type <> Comma && p.token_type <> Where
               && starts_method tokens ->
            let comma =
              { token_type = Comma; line = p.line; byte_start = p.byte_end; byte_end = p.byte_end }
            in
            go (comma :: acc) (Some comma) depth false tokens
        | Some 0, _ when t.token_type = End -> continue None
        | Some 0, _ when t.token_type = Let || t.token_type = And -> continue ~in_let:true depth
        | Some 0, _ when t.token_type = Equals -> continue ~in_let:false depth
        | Some d, _ ->
            if opens t.token_type then continue (Some (d + 1))
            else if closes t.token_type then continue (Some (max 0 (d - 1)))
            else continue depth)
  and header acc = function
    | ({ token_type = Where; _ } as t) :: rest -> go (t :: acc) (Some t) (Some 0) false rest
    | t :: rest -> header (t :: acc) rest
    | [] -> List.rev acc
  in
  go [] None None false tokens

(** Whether an expression can end, or start, with this token. *)
let ends_expression : token_type -> bool = function
  | Id _ | Integer _ | FloatToken _ | Boolean _ | CharToken _ | StringToken _ | Unit | RParen
  | RBracket | RBrace ->
      true
  | _ -> false

let starts_expression : token_type -> bool = function
  | Id _ | Integer _ | FloatToken _ | Boolean _ | CharToken _ | StringToken _ | Unit | LParen
  | LBracket | LBrace | Deref ->
      true
  | _ -> false

(** {1 [deriving Show]}

    [type T = ... deriving Show] is the type followed by an [impl Show for T],
    written here as source text. A type prints as the program would write its
    values, except that strings and characters have no quotes. *)

type field_type =
  | Named of string * field_type list  (** [T<a, b>], a type parameter or a basic type *)
  | Tuple of field_type list
  | Record of (string * field_type) list
  | Arrow_type

(** Reads the tokens of a type; [None] if they are not one. *)
let rec read_type (toks : token list) : (field_type * token list) option =
  match read_simple_type toks with
  | Some (_, { token_type = Arrow; _ } :: rest) -> (
      match read_type rest with Some (_, rest) -> Some (Arrow_type, rest) | None -> None)
  | r -> r

and read_simple_type = function
  | { token_type = IntegerType | BooleanType | StringType | CharType | UnitType | FloatType; _ } :: rest ->
      Some (Named ("", []), rest)
  | { token_type = Id n; _ } :: { token_type = Relop "<"; _ } :: rest -> (
      match read_types (Relop ">") rest with Some (ts, rest) -> Some (Named (n, ts), rest) | None -> None)
  | { token_type = Id _; _ } :: { token_type = Dot; _ } :: ({ token_type = Id _; _ } :: _ as rest) ->
      read_simple_type rest
  | { token_type = Id n; _ } :: rest -> Some (Named (n, []), rest)
  | { token_type = LParen; _ } :: rest -> (
      match read_types RParen rest with
      | Some ([ t ], rest) -> Some (t, rest)
      | Some (ts, rest) -> Some (Tuple ts, rest)
      | None -> None)
  | { token_type = LBracket; _ } :: rest -> (
      match read_types RBracket rest with
      | Some ([ t ], rest) -> Some (Named ("List", [ t ]), rest)
      | _ -> None)
  | { token_type = LBrace; _ } :: rest ->
      let rec fields acc = function
        | { token_type = Id f; _ } :: { token_type = Colon; _ } :: rest -> (
            match read_type rest with
            | Some (t, { token_type = Comma; _ } :: rest) -> fields ((f, t) :: acc) rest
            | Some (t, { token_type = RBrace; _ } :: rest) -> Some (Record (List.rev ((f, t) :: acc)), rest)
            | _ -> None)
        | _ -> None
      in
      fields [] rest
  | _ -> None

(** Types separated by commas, up to [close]. *)
and read_types (close : token_type) (toks : token list) : (field_type list * token list) option =
  match read_type toks with
  | Some (t, { token_type = Comma; _ } :: rest) -> (
      match read_types close rest with Some (ts, rest) -> Some (t :: ts, rest) | None -> None)
  | Some (t, { token_type = c; _ } :: rest) when c = close -> Some ([ t ], rest)
  | _ -> None

(** The name of a constructor: it can be that of a basic type, as in
    [| Int of Int]. *)
let constructor_name : token_type -> string option = function
  | Id s -> Some s
  | IntegerType -> Some "Int"
  | FloatType -> Some "Float"
  | BooleanType -> Some "Bool"
  | StringType -> Some "String"
  | CharType -> Some "Char"
  | UnitType -> Some "Unit"
  | _ -> None

type declared = {
  name : string;
  params : string list;
  body : [ `Sum of (string * field_type option) list | `Record of (string * field_type) list | `Other ];
}

(** The declarations after [type] or [type rec]. *)
let rec read_declared (toks : token list) : (declared list * token list) option =
  let rec ctors acc = function
    | { token_type = Pipe; _ } :: { token_type = c; _ } :: rest when constructor_name c <> None -> (
        let c = Stdlib.Option.get (constructor_name c) in
        match rest with
        | { token_type = Of; _ } :: rest -> (
            match read_type rest with Some (t, rest) -> ctors ((c, Some t) :: acc) rest | None -> None)
        | rest -> ctors ((c, None) :: acc) rest)
    | rest -> Some (List.rev acc, rest)
  in
  let body name params rest =
    let result =
      match rest with
      | { token_type = Pipe; _ } :: _ -> (
          match ctors [] rest with Some (cs, rest) -> Some (`Sum cs, rest) | None -> None)
      | _ -> (
          match read_type rest with
          | Some (Record fs, rest) -> Some (`Record fs, rest)
          | Some (_, rest) -> Some (`Other, rest)
          | None -> None)
    in
    match result with
    | Some (body, { token_type = And; _ } :: rest) -> (
        match read_declared rest with
        | Some (ds, rest) -> Some ({ name; params; body } :: ds, rest)
        | None -> None)
    | Some (body, rest) -> Some ([ { name; params; body } ], rest)
    | None -> None
  in
  match toks with
  | { token_type = Id name; _ } :: { token_type = Equals; _ } :: rest -> body name [] rest
  | { token_type = Id name; _ } :: { token_type = Relop "<"; _ } :: rest -> (
      match read_types (Relop ">") rest with
      | Some (ts, { token_type = Equals; _ } :: rest) ->
          body name (List.map (function Named (n, _) -> n | _ -> "") ts) rest
      | _ -> None)
  | _ -> None

let rec mentions (names : string list) (t : field_type) : bool =
  match t with
  | Named (n, ts) -> List.mem n names || List.exists (mentions names) ts
  | Tuple ts -> List.exists (mentions names) ts
  | Record fs -> List.exists (fun (_, t) -> mentions names t) fs
  | Arrow_type -> false

(** Whether a record is written in [t]: it has no instance of its own. *)
let rec has_record (t : field_type) : bool =
  match t with
  | Record _ -> true
  | Named (("List" | "Option"), ts) | Tuple ts -> List.exists has_record ts
  | Named _ | Arrow_type -> false

let derived_show (group : declared list) : string =
  (* Instances are defined one after the other. The types of a group need each
     other, so these are printed by functions, and the instances call them. *)
  let mutual = match group with [ _ ] -> [] | _ -> List.map (fun d -> d.name) group in
  let counter = ref 0 in
  let fresh () = incr counter; Printf.sprintf "__v%d" !counter in
  let sequence l = String.concat " ^ \", \" ^ " l in
  let rec print (t : field_type) (e : string) : string =
    match t with
    | t when not (mentions mutual t || has_record t) -> "show " ^ e
    | Named (n, _) when List.mem n mutual -> Printf.sprintf "__show_%s %s" n e
    | Named ((("List" | "Option") as n), [ t ]) ->
        let x = fresh () in
        Printf.sprintf "__show_%s (fn %s -> %s) %s" (String.lowercase_ascii n) x (print t x) e
    | Tuple ts ->
        let xs = List.map (fun _ -> fresh ()) ts in
        Printf.sprintf "(case %s do | (%s) -> %s)" e (String.concat ", " xs) (tuple ts xs)
    | Record fs ->
        let x = fresh () in
        Printf.sprintf "(let %s = %s in %s)" x e (record fs x)
    | Named (n, _) ->
        lex_error
          (Printf.sprintf
             "cannot derive Show: `%s` holds a type of the same `type rec ... and ...` (only lists, options, \
              tuples and records can)"
             n)
    | Arrow_type -> "show " ^ e
  and tuple ts xs = "\"(\" ^ " ^ sequence (List.map2 print ts xs) ^ " ^ \")\""
  and record fs x =
    let field (f, t) = Printf.sprintf "\"%s: \" ^ %s" f (print t (Printf.sprintf "%s.%s" x f)) in
    "\"{ \" ^ " ^ sequence (List.map field fs) ^ " ^ \" }\""
  in
  let shown (d : declared) : string =
    match d.body with
    | `Record fs -> record fs "__x"
    | `Sum cs ->
        let arm (c, payload) =
          match payload with
          | None -> Printf.sprintf "| %s -> \"%s\"" c c
          | Some (Tuple ts) ->
              let xs = List.map (fun _ -> fresh ()) ts in
              Printf.sprintf "| %s (%s) -> \"%s \" ^ %s" c (String.concat ", " xs) c (tuple ts xs)
          | Some t ->
              let x = fresh () in
              let s = print t x in
              let shown =
                match t with
                | Named (n, _) when List.mem n d.params -> Printf.sprintf "__shown %s" x
                | Named (n, _) when n <> "" && n <> "List" -> Printf.sprintf "__show_argument (%s)" s
                | _ -> s
              in
              Printf.sprintf "| %s %s -> \"%s \" ^ %s" c x c shown
        in
        "case __x do " ^ String.concat " " (List.map arm cs)
    | `Other -> lex_error "`deriving Show` is for types with constructors and for records"
  in
  let used d p =
    let in_type t = mentions [ p ] t in
    match d.body with
    | `Sum cs -> List.exists (fun (_, t) -> Stdlib.Option.fold ~none:false ~some:in_type t) cs
    | `Record fs -> List.exists (fun (_, t) -> in_type t) fs
    | `Other -> false
  in
  let functions =
    if mutual = [] then ""
    else
      "let rec "
      ^ String.concat " and " (List.map (fun d -> Printf.sprintf "__show_%s __x = %s" d.name (shown d)) group)
      ^ "\n"
  in
  let instance d =
    let head = if d.params = [] then d.name else Printf.sprintf "%s<%s>" d.name (String.concat ", " d.params) in
    let needed =
      match List.filter (used d) d.params with
      | [] -> ""
      | ps -> " requires " ^ String.concat ", " (List.map (Printf.sprintf "Show<%s>") ps)
    in
    Printf.sprintf "impl Show for %s%s where show __x = %s end\n" head needed
      (if mutual = [] then shown d else Printf.sprintf "__show_%s __x" d.name)
  in
  functions ^ String.concat "" (List.map instance group)

(** The instances of [Eq] or [Ord] for a type: what [==] and [<] say. *)
let derived_comparison (trait : string) (group : declared list) : string =
  let instance d =
    let head = if d.params = [] then d.name else Printf.sprintf "%s<%s>" d.name (String.concat ", " d.params) in
    let needed =
      if d.params = [] then ""
      else " requires " ^ String.concat ", " (List.map (Printf.sprintf "%s<%s>" trait) d.params)
    in
    if d.body = `Other then
      lex_error (Printf.sprintf "`deriving %s` is for types with constructors and for records" trait);
    Printf.sprintf "impl %s for %s%s where %s end\n" trait head needed
      (if trait = "Eq" then "(==) __x __y = __x == __y"
       else "compare __x __y = if __x < __y then LT else if __x == __y then EQ else GT")
  in
  String.concat "" (List.map instance group)

(** Replace each [deriving Show] by the definitions it stands for, whose
    tokens are at its place in the source. *)
let expand_deriving (lex_source : string -> token list) (tokens : token list) : token list =
  let rec go acc = function
    | [] -> List.rev acc
    | ({ token_type = Type; _ } as t) :: rest -> (
        let declared, after_rec =
          match rest with
          | ({ token_type = Rec; _ } as r) :: rest -> ([ r; t ], rest)
          | _ -> ([ t ], rest)
        in
        match read_declared after_rec with
        | Some (group, ({ token_type = Id "deriving"; _ } as d) :: rest') -> (
            let rec before acc l = if l == rest' then List.tl acc else before (List.hd l :: acc) (List.tl l) in
            let typ = before (declared @ acc) after_rec in
            line_of_lex_error := d.line;
            (* [Show, Eq, Ord]: the traits, and the tokens after them *)
            let rec traits acc = function
              | ({ token_type = Id name; _ } as s) :: rest -> (
                  if not (List.mem name [ "Show"; "Eq"; "Ord" ]) then
                    lex_error "only `Show`, `Eq` and `Ord` can be derived";
                  if List.mem_assoc name acc then lex_error (Printf.sprintf "`%s` is derived twice" name);
                  let acc = (name, s) :: acc in
                  match rest with
                  | { token_type = Comma; _ } :: rest -> traits acc rest
                  | rest -> (List.rev acc, rest))
              | _ -> lex_error "only `Show`, `Eq` and `Ord` can be derived"
            in
            let derived, rest' = traits [] rest' in
            (* An instance of [Ord] needs one of [Eq], which comes first. *)
            let derived = List.stable_sort (fun (a, _) (b, _) -> compare (a = "Ord") (b = "Ord")) derived in
            let definitions (name, s) =
              let text = if name = "Show" then derived_show group else derived_comparison name group in
              let place t = { t with line = d.line; byte_start = s.byte_end; byte_end = s.byte_end } in
              List.map place (lex_source text)
            in
            go (List.rev_append (List.concat_map definitions derived) typ) rest')
        | _ -> go (t :: acc) rest)
    | t :: rest -> go (t :: acc) rest
  in
  if List.exists (fun t -> t.token_type = Id "deriving") tokens then go [] tokens else tokens

(** [private] is a word only before a definition, on the same line: a program
    can use it as a name. *)
let mark_private (tokens : token list) : token list =
  let rec go acc = function
    | ({ token_type = Id "private"; _ } as t)
      :: ({ token_type = Let | Type | Trait | ModKw | Impl | Use | Import | MacroRules; _ } as next) :: rest
      when t.line = next.line ->
        go (next :: { t with token_type = Private } :: acc) rest
    | t :: rest -> go (t :: acc) rest
    | [] -> List.rev acc
  in
  if List.exists (fun t -> t.token_type = Id "private") tokens then go [] tokens else tokens

let rec lex (lst : char list) : token list =
  let line_number : int ref = ref 1 in
  let byte_offset : int ref = ref 0 in
  line_of_lex_error := 1;
  let bump_chars (chars : char list) (n : int) : unit =
    let rec go l k =
      if k > 0 then
        match l with
        | c :: t ->
            if c = '\n' then incr line_number;
            incr byte_offset;
            go t (k - 1)
        | [] -> ()
    in
    go chars n;
    line_of_lex_error := !line_number
  in
  (* Emit a token for the characters between [lst] and [rest], then continue.
     [acc] has the tokens so far, the last one first.
     The token (and its line) is built before lexing the rest of the input. *)
  let rec emit acc (lst : char list) (rest : char list) (tt : token_type) : token list =
    let start = !byte_offset and line = !line_number in
    bump_chars lst (consumed lst rest);
    let tok = { token_type = tt; line; byte_start = start; byte_end = !byte_offset } in
    lex_from (tok :: acc) rest
  and skip acc (lst : char list) (rest : char list) : token list =
    bump_chars lst (consumed lst rest);
    lex_from acc rest
  and lex_from acc (lst : char list) : token list =
    line_of_lex_error := !line_number;
    (* Check for keywords first *)
    match find_leading_keyword_if_it_exists lst keywords with
    | Some token_type, remainder -> emit acc lst remainder token_type
    | _ -> (
        (* Try multi-character sequences first *)
        match try_multi_char_sequence lst multi_char_sequences with
        | Some (token_type, remaining) -> emit acc lst remaining token_type
        | None -> (
            match lst with
            | [] -> List.rev acc
            (* Whitespace (including the CR of CRLF line endings) *)
            | (' ' | '\t' | '\n' | '\r') :: t -> skip acc lst t
            | '(' :: rest -> emit acc lst rest LParen
            (* Char literals: 'x' or '\n' etc. (type variables are plain ids: a, b, …) *)
            | '\'' :: after_quote -> (
                match after_quote with
                | '\\' :: _ ->
                    let char_token, remainder = lex_char_literal after_quote in
                    emit acc lst remainder char_token.token_type
                | c :: '\'' :: rest -> emit acc lst rest (CharToken c)
                | _ ->
                    lex_error
                      "malformed character literal (expected 'c' or an escape like '\\n')")
            (* String literals *)
            | '"' :: t ->
                let new_token, remainder = lex_string t "" in
                emit acc lst remainder new_token.token_type
            (* Comments and operators starting with / need special handling *)
            (* Check for // comment, but only if not followed by more operator chars *)
            | '/' :: '/' :: c :: _ when is_bop_prefix c ->
                (* This is an operator like ///, not a comment *)
                let bop, chars_after = lex_bop lst in
                emit acc lst chars_after bop
            | '/' :: '/' :: t -> skip acc lst (skip_single_line_comment t)
            (* Multi-line comment: /* */ *)
            | '/' :: '*' :: t ->
                let remaining, _newlines = skip_multi_line_comment t 0 in
                skip acc lst remaining
            | '!' :: rest
              when (match rest with '!' :: _ | [] -> true | c :: _ -> not (is_special c)) ->
                let after_name =
                  match acc with
                  | { token_type = Id _ | MacroRules; byte_end; _ } :: _ -> byte_end = !byte_offset
                  | _ -> false
                in
                emit acc lst rest (if after_name then Bang else Deref)
            (* Operators (including binary operators) *)
            | h :: _ when is_bop_prefix h ->
                let bop, chars_after = lex_bop lst in
                emit acc lst chars_after bop
            (* Numbers (including floats) - only start with digits, not dots *)
            | n :: _ when is_num n ->
                let num_token, tail = lex_num lst "" in
                emit acc lst tail num_token.token_type
            (* Identifiers (keywords were checked earlier) *)
            | c :: _ when is_letter c ->
                let id_token, tail = lex_id lst "" in
                emit acc lst tail id_token.token_type
            (* Try single-character tokens *)
            | c :: _ -> (
                match try_single_char_token lst single_char_tokens with
                | Some (token_type, remaining) -> emit acc lst remaining token_type
                | None ->
                    let shown =
                      if Char.code c >= 32 && Char.code c < 127 then Printf.sprintf "'%c'" c
                      else Printf.sprintf "byte 0x%02X" (Char.code c)
                    in
                    lex_error ("unexpected character " ^ shown))))
  in
  let tokens = mark_private (lex_from [] lst) in
  separate_impl_methods (expand_deriving (fun text -> lex (List.of_seq (String.to_seq text))) tokens)

let rec remove_line_numbers (tokens : token list) : token_type list =
  match tokens with
  | [] -> []
  | h :: t -> h.token_type :: remove_line_numbers t
[@@coverage off]

let rec print_tokens_list : token list -> unit = function
  | [] -> ()
  | token :: tail ->
      token |> string_of_token |> print_endline;
      print_tokens_list tail
