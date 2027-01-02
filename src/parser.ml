open Lex
open Expr

(* Idea - Make a module for each level of parser - Use a functor to combine them
   - Use another functor to then combine all of those into condensed parser

   Wrap each parser definition in lazy so that they can be mutually recursive
   without any problems Could also thunk as unit -> 'a parser, which would be
   fully evaluated already, so the mutual recursion would work

   Use recursive modules to organize the parsers for the different levels in the
   grammar

   Make sure each chain of <|> has the correct order of parsers. Larger parsers
   should usually come earlier in the chain.

   The reason the parser is very slow is because of <|>. We are not using
   lookahead in order to determine which parser to use. At leach level, we use
   at least 2 parsers, which compounds, and makes the time complexity really
   bad. *)

type 'a parser_result = 'a option
type 'a parser = token_type list -> ('a * token_type list) parser_result
type 'a lazy_parser = unit -> 'a parser

module ParserUtils = struct
  let ( <|> ) (p1 : 'a parser) (p2 : 'a parser) : 'a parser =
   fun tokens ->
    match p1 tokens with
    | Some (result, remaining_tokens) -> Some (result, remaining_tokens)
    | None -> p2 tokens

  let ( <* ) (parser_one : 'a parser) (parser_two : 'b parser) : 'b parser =
   fun tokens ->
    match parser_one tokens with
    | Some (_, remaining_tokens) -> parser_two remaining_tokens
    | None -> None

  let ( *> ) parser_one parser_two =
   fun tokens ->
    match parser_one tokens with
    | Some (_, remaining_tokens) -> parser_two remaining_tokens
    | None -> None

  let ( >>= ) (parser : 'a parser) (f : 'a -> 'b parser) : 'b parser =
   fun tokens ->
    match parser tokens with
    | Some (result, remaining_tokens) -> f result remaining_tokens
    | None -> None

  (** * Parser is a parser for 'a * tokens is a list of tokens * Returns a
      parser that parses 'a while possible, and returns the list of 'a *)
  let parse_several (parser : 'a parser) =
    let rec parse_several' acc tokens =
      match parser tokens with
      | Some (result, remaining_tokens) ->
          parse_several' (result :: acc) remaining_tokens
      | None -> Some (List.rev acc, tokens)
    in
    parse_several' []

  (** * Parses a list of 'a, separated by delimiters. Takes: * - a parser for 'a
      * - a delimiter token_type * Returns a list of 'a (parsed results) * There
      will be one more 'a than delimiters if parsing succeeds. * First, parses
      an 'a, if possible. If not possible, returns [], [] * Otherwise, parses
      'a, and then (delim, 'a) pairs until there isn't a delimiter next *)
  let parse_sep_delim (parser : 'a parser) (delim : token_type) : 'a list parser
      =
    let rec helper acc_values tokens =
      match parser tokens with
      | Some (value, remaining_tokens) -> (
          match remaining_tokens with
          | delim_token :: rest when delim_token = delim ->
              helper (value :: acc_values) rest
          | _ -> Some (List.rev (value :: acc_values), remaining_tokens))
      | None -> Some (List.rev acc_values, tokens)
    in
    fun tokens -> helper [] tokens

  (** One or more [item] parses; an optional [Comma] may appear after each item
      (including between items). Stops when [item] fails; requires at least one
      successful parse. *)
  let parse_one_or_more_opt_commas (item : 'a parser) : 'a list parser =
    let rec go acc tokens =
      match item tokens with
      | Some (v, rest) ->
          let rest =
            match rest with
            | Comma :: t -> t
            | t -> t
          in
          go (v :: acc) rest
      | None -> if acc = [] then None else Some (List.rev acc, tokens)
    in
    go []

  (** Parses a list of 'a, separated by delimiters. Takes:
      - a parser for 'a
      - a predicate function to check if a token is a delimiter Returns a tuple
        of:
      - a list of 'a (parsed results)
      - a list of token_type (delimiters encountered) There will be one more 'a
        than delimiters if parsing succeeds. *)
  let parse_with_delims (parser : 'a parser) (is_delim : token_type -> bool) :
      ('a list * token_type list) parser =
    (* [before_delim] is the input just before the last delimiter consumed:
       if the operand after a delimiter does not parse, the delimiter is given
       back (e.g. [1 +] or [x == -1]) so the caller sees a well-formed
       operand/operator alternation and can report a normal parse error. *)
    let rec helper acc_values acc_delims before_delim tokens =
      match parser tokens with
      | Some (value, remaining_tokens) -> (
          (* Check for a delimiter *)
          match remaining_tokens with
          | delim :: rest when is_delim delim ->
              (* Parse the delimiter and continue *)
              helper (value :: acc_values) (delim :: acc_delims) remaining_tokens rest
          | _ ->
              (* No more delimiters, return results *)
              Some
                ( (List.rev (value :: acc_values), List.rev acc_delims),
                  remaining_tokens ))
      | None -> (
          (* Parsing failed for the first item or subsequent values *)
          match (acc_values, acc_delims) with
          | [], _ -> None
          | _, _ :: delims -> Some ((List.rev acc_values, List.rev delims), before_delim)
          | _, [] -> Some ((List.rev acc_values, []), tokens))
    in
    fun tokens -> helper [] [] tokens tokens

  let ( let* ) = ( >>= )

  let ( >== ) (x : 'a option) (f : 'a -> 'b option) : 'b option =
    match x with
    | Some x -> f x
    | None -> None

  let ( let= ) = ( >== )

  (** Error reporting: while [track_furthest] is set (only when re-parsing a
      definition that failed), every failed token test records how many tokens
      were left; the smallest count marks the furthest point the parser
      reached, which is where the syntax error is reported. *)
  module SuffixTbl = Hashtbl.Make (struct
    type t = token_type list

    let equal = ( == )
    let hash = Hashtbl.hash
  end)

  (** While tracking, maps every suffix of the token list being parsed
      (physically) to its index, so recording a failure costs O(1). *)
  let suffix_index : int SuffixTbl.t option ref = ref None

  let furthest_index = ref (-1)

  (** Line of the token that has this many tokens from it to the end. *)
  let line_of_remaining : (int -> int) ref = ref (fun _ -> 0)

  (** The last list {!remaining} was asked about, and its length. *)
  let last_counted : (token_type list * int) ref = ref ([], 0)

  (** [List.length tokens]. The lists asked about are mostly suffixes of one
      list and close to each other, so this walks from the last one to this
      one, or from this one to the last one, whichever comes first. *)
  let remaining (tokens : token_type list) : int =
    let last, length = !last_counted in
    let rec go k ahead behind =
      if ahead == tokens then length - k
      else if behind == last then length + k
      else
        match (ahead, behind) with
        | _, [] -> k
        | [], _ :: b -> go (k + 1) [] b
        | _ :: a, _ :: b -> go (k + 1) a b
    in
    let n = go 0 last tokens in
    last_counted := (tokens, n);
    n

  (** Set while [line_of_remaining] is valid (macro bodies are parsed later,
      from their own token lists). *)
  let parsing_file = ref false

  (** Position of the first of [tokens], when a source file is being parsed. *)
  let position (tokens : token_type list) : pos =
    if !Loc.enabled && !parsing_file then
      Some (!Loc.file, !line_of_remaining (remaining tokens))
    else None

  (** The alternatives of the grammar start alike ([(e)] and [(e, e)]), so the
      parser reads the same tokens many times: twice as often with each level
      of nesting, and more often still when a bracket is not closed. While
      [remembering], expressions, patterns and types keep what they found at
      each place, and are read once. *)
  let remembering = ref false

  (** Empty the tables of all the {!remember}ed parsers. *)
  let forget : (unit -> unit) list ref = ref []

  let remember () : 'a parser -> 'a parser =
    let found : ('a * token_type list) option SuffixTbl.t = SuffixTbl.create 64 in
    forget := (fun () -> SuffixTbl.reset found) :: !forget;
    fun parser tokens ->
      if not !remembering then parser tokens
      else
        match SuffixTbl.find_opt found tokens with
        | Some result -> result
        | None ->
            let result = parser tokens in
            SuffixTbl.replace found tokens result;
            result

  (** Run [f] (one parse of one list of tokens) with memory. *)
  let with_memory (f : unit -> 'a) : 'a =
    let clear () = List.iter (fun g -> g ()) !forget in
    clear ();
    remembering := true;
    Fun.protect ~finally:(fun () -> remembering := false; clear ()) f

  let note_failure (tokens : token_type list) : unit =
    match !suffix_index with
    | None -> ()
    | Some tbl -> (
        match SuffixTbl.find_opt tbl tokens with
        | Some i -> if i > !furthest_index then furthest_index := i
        | None -> ())

  let expect_token (expected : token_type) : unit parser =
   fun tokens ->
    match tokens with
    | [] ->
        note_failure tokens;
        None
    | token :: remaining_tokens ->
        if token = expected then Some ((), remaining_tokens)
        else (
          note_failure tokens;
          None)

  let expect_token_get_data (pred : token_type -> 'a option) : 'a parser =
   fun tokens ->
    match tokens with
    | [] ->
        note_failure tokens;
        None
    | token :: remaining_tokens -> (
        match pred token with
        | Some data -> Some (data, remaining_tokens)
        | None ->
            note_failure tokens;
            None)

  let return (result : 'a) : 'a parser = fun tokens -> Some (result, tokens)
  let fail : 'a parser = fun _ -> None

  let combine_parsers (parsers : 'a parser list) : 'a parser =
    List.fold_left ( <|> ) fail parsers

  let unimplemented_parser (parser_name : string) : 'a parser =
    ignore parser_name;
    fail

  let remove_last (lst : 'a list) : 'a * 'a list =
    match List.rev lst with
    | [] -> failwith "remove_last: empty list"
    | last :: rest -> (last, List.rev rest)

  let combine_expressions exprs seps =
    (* note that the reversed lists are inputted into the aux function *)
    let rec combine_expressions_aux exprs_rev seps_rev terminal_function
        combine_function =
      match (exprs_rev, seps_rev) with
      | [], [] -> failwith "impossible"
      | e :: [], [] -> terminal_function e
      | e :: e_rest, s :: s_rest ->
          combine_function
            (combine_expressions_aux e_rest s_rest terminal_function
               combine_function)
            e s
      | _ -> failwith "impossible"
    in
    combine_expressions_aux (List.rev exprs) (List.rev seps)

  let combine_arith_exprs_into_rel_expr arith_exprs rel_ops =
    combine_expressions arith_exprs rel_ops
      (fun a -> ArithmeticUnderRelExpr a)
      (fun rel_expr arith_expr rel_op ->
        match rel_op with
        | Relop s when s = "==" -> Relation (EQ, rel_expr, arith_expr)
        | Relop s when s = "!=" -> Relation (NE, rel_expr, arith_expr)
        | Relop s when s = "<" -> Relation (LT, rel_expr, arith_expr)
        | Relop s when s = ">" -> Relation (GT, rel_expr, arith_expr)
        | Relop s when s = "<=" -> Relation (LE, rel_expr, arith_expr)
        | Relop s when s = ">=" -> Relation (GE, rel_expr, arith_expr)
        | Relop s -> CustomRelExpr (s, rel_expr, arith_expr)
        | _ -> failwith "impossible")

  (* Each factor comes with the tokens it starts at. *)
  let combine_factors_into_term factors mulops =
    combine_expressions factors mulops
      (fun (f, _) -> Factor f)
      (fun term (factor, at) mulop ->
        match mulop with
        | Mulop "*" -> Mul (term, factor)
        | Mulop "/" -> Div (term, factor, position at)
        | Mulop "%" -> Mod (term, factor, position at)
        | Mulop s -> CustomTerm (s, term, factor)
        | _ -> failwith "impossible")

  let combine_terms_into_arith_expr terms addops =
    combine_expressions terms addops
      (fun t -> Term t)
      (fun arith_expr term addop ->
        match addop with
        | Addop "+" -> Plus (arith_expr, term)
        | Addop "-" -> Minus (arith_expr, term)
        | Addop s -> CustomArithExpr (s, arith_expr, term)
        | _ -> failwith "impossible")

  let parse_print (msg : string) : unit parser =
    ignore msg;
    return ()

  (** [parse_print_tokens ()] is a parser utility function for debugging.

      When invoked, it prints all tokens currently available to the parser to
      standard output, one per line, prefixed by "Tokens:". It does not consume
      or modify the token stream, and always succeeds, returning
      [Some ((), tokens)].

      This is useful for inspecting the state of the token list at a particular
      point in the parsing process. *)
  let parse_print_tokens () : unit parser = fun tokens -> Some ((), tokens)

  (** [dispatch_parser dispatch_list default_parsers] creates a parser that
      selects an appropriate sub-parser based on the current input tokens.

      - [dispatch_list]: A list of predicate-parser pairs. Each predicate is a
        function of type [token_type list -> bool] that checks whether the
        current token list satisfies a condition. If the predicate returns
        [true], the corresponding parser is invoked.

      - [default_parsers]: A list of fallback parsers to try if none of the
        predicates in [dispatch_list] match. These parsers are combined using
        [<|>] (logical OR).

      If none of the predicates match and no [default_parsers] succeed, the
      combined parser will return [None].

      Example usage:
      {[
        let factor_parser : factor parser =
          dispatch_parser
            [
              (function
              | tokens -> (
                  match tokens with
                  | Boolean _ :: _ -> true
                  | _ -> (false, boolean_parser)));
              (function
              | tokens -> (
                  match tokens with
                  | Integer _ :: _ -> true
                  | _ -> (false, integer_parser)));
            ]
            [ fail ]
      ]}
      This creates a [factor_parser] that tries: 1. [boolean_parser] if the
      first token is a [Boolean]. 2. [integer_parser] if the first token is an
      [Integer]. 3. Falls back to [fail] if no predicates match. *)

  let dispatch_parser
      (dispatch_list : ((token_type list -> bool) * 'a parser) list)
      (default_parsers : 'a parser list) : 'a parser =
    let rec try_dispatch dispatch_list tokens =
      match dispatch_list with
      | [] ->
          (* None of the predicate functions matched; use default_parsers *)
          List.fold_left ( <|> ) fail default_parsers tokens
      | (predicate, parser) :: rest ->
          if predicate tokens then parser tokens else try_dispatch rest tokens
    in
    fun tokens -> try_dispatch dispatch_list tokens

  let check_tokens (next_token : token_type) : bool parser =
   fun tokens ->
    match tokens with
    | [] -> Some (false, tokens)
    | token :: _ -> Some (token = next_token, tokens)

  (** Lowercase type parameters / type variables in source ([a], [ab], …). *)
  let is_plain_type_var_name (s : string) : bool =
    s <> "" && String.for_all (fun c -> c >= 'a' && c <= 'z') s

  let qualified_id_segments_parser : string list parser =
    let* first =
      expect_token_get_data (function
        | Id s -> Some s
        | _ -> None)
    in
    let* rest =
      parse_several
        (let* () = expect_token Dot in
         expect_token_get_data (function
           | Id s -> Some s
           | _ -> None))
    in
    return (first :: rest)

  let qualified_id_parser : string parser =
    let* segments = qualified_id_segments_parser in
    return (String.concat "." segments)

  let int_to_expr (i : int) : expr =
    ConsExpr
      (DisjunctionUnderCons
         (ConjunctionUnderDisjunction
            (RelationUnderConjunction
               (ArithmeticUnderRelExpr
                  (Term (Factor (FactorUnderApplication (Integer i))))))))

  let app_factor_to_expr (af : app_factor) : expr =
    ConsExpr
      (DisjunctionUnderCons
         (ConjunctionUnderDisjunction
            (RelationUnderConjunction
               (ArithmeticUnderRelExpr (Term (Factor af))))))

  let id_to_expr (s : string) : expr =
    ConsExpr
      (DisjunctionUnderCons
         (ConjunctionUnderDisjunction
            (RelationUnderConjunction
               (ArithmeticUnderRelExpr
                  (Term (Factor (FactorUnderApplication (Id s))))))))

  (** Wraps an expression body in a series of function abstractions. Takes a
      body expression and a list of (pattern, type annotation) pairs, and
      returns the body wrapped in nested Function constructors. *)
  let rec wrap_e1_in_functions body
      (arg_pats_and_type_annotations : (pat * compound_type option) list) =
    match arg_pats_and_type_annotations with
    | [] -> body
    | (pat, cto) :: rest -> Function (pat, cto, wrap_e1_in_functions body rest)

  let rec parse_macro_group (delim : macro_delim) (close_tok : token_type) :
      macro_tt parser =
   fun tokens ->
    let rec collect acc toks =
      match toks with
      | [] -> None
      | tok :: rest when tok = close_tok ->
          Some (MacroTTGroup (delim, List.rev acc), rest)
      | _ -> (
          match parse_macro_tt toks with
          | Some (tt, rest') -> collect (tt :: acc) rest'
          | None -> None)
    in
    collect [] tokens

  and parse_macro_tt : macro_tt parser =
   fun tokens ->
    match tokens with
    | Unit :: rest -> Some (MacroTTGroup (MacroParen, []), rest)
    | LParen :: rest -> parse_macro_group MacroParen RParen rest
    | LBracket :: rest -> parse_macro_group MacroBracket RBracket rest
    | LBrace :: rest -> parse_macro_group MacroBrace RBrace rest
    | (RParen | RBracket | RBrace) :: _ -> None
    | tok :: rest -> Some (MacroTTToken tok, rest)
    | [] -> None

  let parse_macro_tts_until (stop : token_type list -> bool) : macro_tt list parser
      =
   fun tokens ->
    let rec go acc toks =
      if stop toks then Some (List.rev acc, toks)
      else
        match toks with
        | [] -> Some (List.rev acc, [])
        | _ -> (
            match parse_macro_tt toks with
            | Some (tt, rest) -> go (tt :: acc) rest
            | None -> None)
    in
    go [] tokens

  let parse_macro_delimited_body : macro_tt list parser =
   fun tokens ->
    match tokens with
    | Unit :: rest -> Some ([], rest)
    | (LParen | LBracket | LBrace) :: _ -> (
        match parse_macro_tt tokens with
        | Some (MacroTTGroup (_, inner), rest) -> Some (inner, rest)
        | _ -> None)
    | _ -> None
end

open ParserUtils

(* factor parsers *)

module rec PatParser : sig
  val pat_parser : pat parser
  val alternatives_parser : pat parser
end = struct
  module rec SubPatParser : sig
    val sub_pat_parser : sub_pat parser
  end = struct
    let is_uppercase_first (s : string) : bool =
      if String.length s = 0 then false
      else
        let c = String.get s 0 in
        c >= 'A' && c <= 'Z'

    let id_or_variant_pat_parser : sub_pat parser =
      (* next token should be id *)
      let* id = expect_token_get_data constructor_name in

      (* Check if it starts with uppercase - if so, it's a constructor *)
      if is_uppercase_first id then
        (* A constructor may be qualified by its module: [M.C], [M.N.C]. *)
        let* rest =
          parse_several
            (let* () = expect_token Dot in
             expect_token_get_data (fun t ->
                 match constructor_name t with
                 | Some s when is_uppercase_first s -> Some s
                 | _ -> None))
        in
        let id = String.concat "." (id :: rest) in
        (* Try to parse an optional payload pattern *)
        let* payload_option =
          (let* payload_sub_pat = SubPatParser.sub_pat_parser in
           let payload_pat = SubPat payload_sub_pat in
           return (Some payload_pat))
          <|> return None
        in
        return (VariantPat (id, payload_option))
      else
        (* Lowercase - it's a variable pattern *)
        return (IdPat id)

    let id_pat_parser : sub_pat parser = id_or_variant_pat_parser

    let unit_pat_parser : sub_pat parser =
      let* () = expect_token Unit in
      return UnitPat

    let bool_pat_parser : sub_pat parser =
      let* b =
        expect_token_get_data (function
          | Boolean b -> Some b
          | _ -> None)
      in

      return (BoolPat b)

    let int_pat_parser : sub_pat parser =
     fun tokens ->
      match tokens with
      | Integer i :: rest -> Some (IntPat i, rest)
      | (Addop "-" | Opposite) :: Integer i :: rest -> Some (IntPat (-i), rest)
      | _ -> None

    let string_pat_parser : sub_pat parser =
      let* s =
        expect_token_get_data (function
          | StringToken s -> Some s
          | _ -> None)
      in

      return (StringPat s)

    let char_pat_parser : sub_pat parser =
      let* c =
        expect_token_get_data (function
          | CharToken c -> Some c
          | _ -> None)
      in
      return (CharPat c)

    (* [[p, q]] is [p :: q :: []]. *)
    let list_pat_parser : sub_pat parser =
      let* () = expect_token LBracket in
      let* pats = parse_sep_delim PatParser.alternatives_parser Comma in
      let* () = expect_token RBracket in
      if pats = [] then return NilPat
      else return (Pat (List.fold_right (fun p l -> ConsPat (Pat p, l)) pats (SubPat NilPat)))

    let infix_pat_parser : sub_pat parser =
      let* s =
        expect_token_get_data (function
          | Relop s | Addop s | Mulop s | Logop s -> Some s
          | _ -> None)
      in

      return (InfixPat s)

    let paren_infix_pat_parser : sub_pat parser =
      (* ( op ) *)
      let* () = expect_token LParen in
      let* s =
        expect_token_get_data (function
          | Relop s | Addop s | Mulop s | Logop s -> Some s
          | Deref -> Some "!"
          | Assign -> Some ":="
          | AND -> Some "&&"
          | OR -> Some "||"
          | ConsToken -> Some "::"
          | _ -> None)
      in
      let* () = expect_token RParen in
      return (InfixPat s)

    let wildcard_pat_parser : sub_pat parser =
      let* () = expect_token WildcardPattern in
      return WildcardPat

    (* [(p : T)] inside a pattern, e.g. [Some (x : Int)]. *)
    let annot_pat_parser : sub_pat parser =
      let* () = expect_token LParen in
      let* p = PatParser.alternatives_parser in
      let* () = expect_token Colon in
      let* ct = CompoundTypeParser.compound_type_parser in
      let* () = expect_token RParen in
      return (AnnotPat (p, ct))

    let vector_pat_parser : sub_pat parser =
      let* () = expect_token LParen in
      let* pats = parse_sep_delim PatParser.alternatives_parser Comma in
      let* () = expect_token RParen in
      return (VectorPat pats)

    let record_pat_parser : sub_pat parser =
      let* () = expect_token LBrace in
      let parse_field () =
        let* field_name =
          expect_token_get_data (function
            | Id id -> Some id
            | _ -> None)
        in
        (let* () = expect_token Colon in
         let* p = PatParser.alternatives_parser in
         return (field_name, p))
        <|>
        (* Punning: [{ x, y }] binds fields [x] and [y] to variables of the
           same name. *)
        return (field_name, SubPat (IdPat field_name))
      in
      let* fields = parse_sep_delim (parse_field ()) Comma in
      let* () = expect_token RBrace in
      return (RecordPat fields)

    let sub_pat_parser : sub_pat parser =
      combine_parsers
        [
          unit_pat_parser;
          bool_pat_parser;
          int_pat_parser;
          string_pat_parser;
          char_pat_parser;
          id_pat_parser;
          list_pat_parser;
          infix_pat_parser;
          paren_infix_pat_parser;
          wildcard_pat_parser;
          annot_pat_parser;
          vector_pat_parser;
          record_pat_parser;
        ]
  end

  and PatParser : sig
    val pat_parser : pat parser

    val alternatives_parser : pat parser
    (** [p | q]: in brackets, and in the arms of a [case]. *)
  end = struct
    let rec pat_parser () : pat parser =
      let* sub_pat = SubPatParser.sub_pat_parser in
      (* check for :: *)
      let* next_cons = check_tokens ConsToken in
      match next_cons with
      | false -> return (SubPat sub_pat)
      | true ->
          let* () = expect_token ConsToken in
          let* pat = pat_parser () in
          return (ConsPat (sub_pat, pat))

    (** Whether a value of its type may fail to match (constructors count,
        whatever their type). *)
    let rec refutable : pat -> bool = function
      | ConsPat _ | LocPat _ | OrPat _ -> true
      | SubPat sp -> (
          match sp with
          | IdPat _ | UnitPat | WildcardPat | InfixPat _ -> false
          | VectorPat ps -> List.exists refutable ps
          | RecordPat fs -> List.exists (fun (_, p) -> refutable p) fs
          | Pat p | AnnotPat (p, _) -> refutable p
          | IntPat _ | CharPat _ | StringPat _ | BoolPat _ | NilPat | VariantPat _ -> true)

    let pat_parser : pat parser =
     fun tokens ->
      match pat_parser () tokens with
      | Some (p, rest) when !Loc.enabled && refutable p -> Some (LocPat (position tokens, p), rest)
      | r -> r

    let alternatives_parser : pat parser =
      remember () @@
      let* p = pat_parser in
      let* others =
        parse_several
          (let* () = expect_token Pipe in
           pat_parser)
      in
      return (if others = [] then p else OrPat (p :: others))
  end

  include PatParser
end

and FactorParser : sig
  val factor_parser : factor parser
end = struct
  open ExprParser

  let rec boolean_parser : factor parser =
    let* b =
      expect_token_get_data (function
        | Boolean b -> Some b
        | _ -> None)
    in
    return (Boolean b)

  and string_parser : factor parser =
    let* s =
      expect_token_get_data (function
        | StringToken s -> Some s
        | _ -> None)
    in
    return (String s)

  and char_parser : factor parser =
    let* c =
      expect_token_get_data (function
        | CharToken c -> Some c
        | _ -> None)
    in
    return (Char c)

  and unit_parser : factor parser =
    let* () = expect_token Unit in
    return Unit

  and integer_parser () : factor parser =
    let* i =
      expect_token_get_data (function
        | Integer i -> Some i
        | _ -> None)
    in
    return (Integer i)

  and float_factor_parser : factor parser =
    let* f =
      expect_token_get_data (function
        | FloatToken f -> Some f
        | _ -> None)
    in
    return (FloatFactor f)

  and id_parser : factor parser =
    let* id =
      expect_token_get_data (function
        | Id id -> Some id
        | _ -> None)
    in
    return (Id id)

  and macro_invoke_parser : factor parser =
    let* name =
      expect_token_get_data (function
        | Id id -> Some id
        | _ -> None)
    in
    let* () = expect_token Bang in
    let* args = parse_macro_delimited_body in
    return (MacroInvoke (name, args))

  and type_as_id_parser : factor parser =
    (* Handle type tokens (BooleanType, IntegerType, etc.) as identifiers in
       expressions *)
    let* id =
      expect_token_get_data (function
        | BooleanType -> Some "Bool"
        | IntegerType -> Some "Int"
        | StringType -> Some "String"
        | CharType -> Some "Char"
        | FloatType -> Some "Float"
        | UnitType -> Some "Unit"
        | _ -> None)
    in
    return (Id id)

  and infix_id_parser () : factor parser =
    (* ( op ) *)
    let* () = expect_token LParen in
    let* id =
      expect_token_get_data (function
        | Relop s | Addop s | Mulop s | Logop s -> Some s
        | Deref -> Some "!"
        | Assign -> Some ":="
        | AND -> Some "&&"
        | OR -> Some "||"
        | ConsToken -> Some "::"
        | _ -> None)
    in

    let* () = expect_token RParen in
    return (Id id)

  and paren_factor_parser : factor parser =
    let* () = expect_token LParen in
    let* expr = expr_parser in
    let* () = expect_token RParen in
    return (ParenFactor expr)

  (* What [-] or [!] is for: a factor without its fields, but with its modules,
     as [!M.r.x] is [(!M.r).x]. *)
  and operand_parser () : factor parser =
   fun tokens ->
    let is_module n = n <> "" && n.[0] >= 'A' && n.[0] <= 'Z' in
    let field = let* () = expect_token Dot in expect_token_get_data (function Id n -> Some n | _ -> None) in
    let rec go base =
      let* n = field in
      let e = FieldAccess (base, n, position tokens) in
      if is_module n then go e else return e
    in
    ((let* m = expect_token_get_data (function Id n when is_module n -> Some n | _ -> None) in
      go (Id m))
    <|> factor_parser ())
      tokens

  and opposite_parser () : factor parser =
    let* () = expect_token Opposite in
    let* factor = operand_parser () in
    return (Opposite factor)

  and deref_parser () : factor parser =
    (* [!r] is [(!) r] *)
    let* () = expect_token Deref in
    let* factor = operand_parser () in
    return (ParenFactor (app_factor_to_expr (Application (FactorUnderApplication (Id "!"), factor))))

  and vector_parser () : factor parser =
    (* The first token should be left paren *)
    let* () = expect_token LParen in
    (* parse a list of expressions seperated by , *)
    let* exprs = parse_sep_delim expr_parser Comma in
    (* the last token should be right paren *)
    let* () = expect_token RParen in
    return (Vector exprs)

  and nil_parser : factor parser =
    let* () = expect_token LBracket in
    let* () = expect_token RBracket in
    return Nil

  and list_sugar_parser () : factor parser =
    let* () = expect_token LBracket in
    let* exprs = parse_sep_delim expr_parser Comma in
    let* () = expect_token RBracket in
    return (ListSugar exprs)

  and list_enumeration_parser () : factor parser =
    (* [a ... b]

       is equivalent to

       [a, a + 1, a + 2, ..., b]

       where a and b are integers *)
    let* () = expect_token LBracket in
    let* a = expr_parser in
    let* () = expect_token Enum in
    let* b = expr_parser in
    let* () = expect_token RBracket in
    return (ListEnumeration (a, b))

  and list_comprehension_branch_parser : (pat * expr) parser =
    (let* pat = PatParser.pat_parser in
     let* () = expect_token BindArrow in
     let* expr = expr_parser in
     return (pat, expr))
    <|>
    (* A guard [cond] keeps the elements for which it holds; it is sugar for
       the refutable generator [true <- [cond]]. *)
    let* cond = expr_parser in
    return (SubPat (BoolPat true), ConsExpr
      (DisjunctionUnderCons
         (ConjunctionUnderDisjunction
            (RelationUnderConjunction
               (ArithmeticUnderRelExpr
                  (Term (Factor (FactorUnderApplication (ListSugar [ cond ])))))))))

  and list_comprehension_parser () : factor parser =
    (* [e | p1 = e1, pn = pn] *)
    let* () = expect_token LBracket in
    let* expr = expr_parser in
    let* () = expect_token Pipe in
    let* branches = parse_sep_delim list_comprehension_branch_parser Comma in
    let* () = expect_token RBracket in
    return (ListComprehension (expr, branches))

  and record_update_parser () : factor parser =
    (* { expr with field1 = expr1, field2 = expr2, ... } *)
    let* () = expect_token LBrace in
    let* record_expr = expr_parser in
    let* () = expect_token With in
    let parse_field_update () =
      let* field_name =
        expect_token_get_data (function
          | Id id -> Some id
          | _ -> None)
      in
      let* () = expect_token Equals in
      let* field_expr = expr_parser in
      return (field_name, field_expr)
    in
    let* updates = parse_sep_delim (parse_field_update ()) Comma in
    let* () = expect_token RBrace in
    return (RecordUpdate (record_expr, updates))

  and record_lit_parser () : factor parser =
    (* {field1: expr1, field2: expr2, ...} *)
    let* () = expect_token LBrace in
    (* Parse comma-separated field:value pairs *)
    let parse_fields () =
      let* field_name =
        expect_token_get_data (function
          | Id id -> Some id
          | _ -> None)
      in
      let* () = expect_token Colon in
      let* field_expr = expr_parser in
      return (field_name, field_expr)
    in
    let* fields = parse_sep_delim (parse_fields ()) Comma in
    let* () = expect_token RBrace in
    return (RecordLit fields)

  and factor_parser () =
    dispatch_parser
      [
        ( (function
          | LBracket :: _ -> true
          | _ -> false),
          list_sugar_parser () <|> list_enumeration_parser ()
          <|> list_comprehension_parser ()
          <|> nil_parser );
        ( (function
          | LParen :: _ -> true
          | _ -> false),
          infix_id_parser () <|> paren_factor_parser <|> vector_parser () );
        ( (function
          | LBrace :: _ -> true
          | _ -> false),
          record_update_parser () <|> record_lit_parser () );
      ]
      [
        boolean_parser;
        string_parser;
        char_parser;
        unit_parser;
        integer_parser ();
        float_factor_parser;
        macro_invoke_parser;
        id_parser;
        type_as_id_parser;
        paren_factor_parser;
        opposite_parser ();
        deref_parser ();
      ]

  (* Parse field access: factor.field.field... *)
  and field_access_parser () : factor parser =
    let rec parse_field_accesses pos base_factor =
      let* () = expect_token Dot in
      let* field_name = expect_token_get_data constructor_name in
      let new_factor = FieldAccess (base_factor, field_name, pos) in
      (* Try to parse more field accesses *)
      parse_field_accesses pos new_factor <|> return new_factor
    in
    fun tokens ->
      (let* base = factor_parser () in
       parse_field_accesses (position tokens) base <|> return base)
        tokens

  let factor_with_field_access_parser = field_access_parser ()
  let factor_parser = factor_with_field_access_parser
end

and AppFactorParser : sig
  val app_factor_parser : app_factor parser
end = struct
  open FactorParser

  let factor_under_application_parser : app_factor parser =
    let* factor = factor_parser in
    return (FactorUnderApplication factor)

  let application_parser : app_factor parser =
    (* parse a list of factors, then combine them *)
    let* factors = parse_several factor_parser in

    (* combine the factors into a single app factor *)
    let rec combine_factors factors : app_factor option =
      match factors with
      | [] -> None
      | [ factor ] -> Some (FactorUnderApplication factor)
      | factors_list -> (
          (* make the recursive call *)
          match combine_factors (List.tl factors_list) with
          | Some app_factor ->
              Some (Application (app_factor, List.hd factors_list))
          | None -> None)
    in

    let combine_factors factors = combine_factors (List.rev factors) in

    match combine_factors factors with
    | Some app_factor -> return app_factor
    | None -> fail

  let app_factor_parser = application_parser <|> factor_under_application_parser
end

and TermParser : sig
  val term_parser : term parser
end = struct
  open AppFactorParser

  (** Operand of [*]/[/]/[%]: an application, optionally preceded by unary
      minus ([-f x] is [-(f x)]; [-a * b] is [(-a) * b]). A [-] that follows
      an operand is binary, so [f -1] is [f - 1] as in OCaml. *)
  let rec signed_app_factor_parser : app_factor parser =
   fun tokens ->
    match tokens with
    | Addop "-" :: rest -> (
        match signed_app_factor_parser rest with
        | Some (af, rest') ->
            let f =
              match af with
              | FactorUnderApplication f -> f
              | Application _ -> ParenFactor (app_factor_to_expr af)
            in
            Some (FactorUnderApplication (Opposite f), rest')
        | None -> None)
    | (Fn | If | Case) :: _ -> (
        (* [m >>= fn x -> e], [1 + if c then a else b]: such an operand goes on
           as far as it can. An expression that starts so is not read here. *)
        match ExprParser.expr_parser tokens with
        | Some (e, rest) -> Some (FactorUnderApplication (ParenFactor e), rest)
        | None -> None)
    | LBrace :: _ -> (
        (* A record, or a block: [ok && { set x; true }] *)
        match app_factor_parser tokens with
        | Some _ as record -> record
        | None -> (
            match ExprParser.block_parser tokens with
            | Some (e, rest) -> Some (FactorUnderApplication (ParenFactor e), rest)
            | None -> None))
    | _ -> app_factor_parser tokens

  let factor_parser : term parser =
    let* factor = signed_app_factor_parser in
    return (Factor factor)

  let term_op_parser : term parser =
    (* first, parse app_factors separated by delimiters *)
    let* app_factors, seps =
      parse_with_delims
        (fun tokens ->
          (let* af = signed_app_factor_parser in
           return (af, tokens))
            tokens)
        (function
        | Plus | Minus | Times | Mod | Divide | Mulop _ -> true
        | _ -> false)
    in

    (* combine the app factors into a single term *)
    return (combine_factors_into_term app_factors seps)

  (* combine them into a single term *)

  let term_parser : term parser = term_op_parser <|> factor_parser
end

and ArithExprParser : sig
  val arith_expr_parser : arith_expr parser
end = struct
  let term_parser : arith_expr parser =
    let* term = TermParser.term_parser in
    return (Term term)

  let arith_op_parser : arith_expr parser =
    let* terms, addops =
      parse_with_delims TermParser.term_parser (function
        | Plus | Minus | Addop _ -> true
        | _ -> false)
    in

    return (combine_terms_into_arith_expr terms addops)

  let arith_expr_parser : arith_expr parser = arith_op_parser <|> term_parser
end

and RelExprParser : sig
  val rel_expr_parser : rel_expr parser
end = struct
  let arith_expr_parser : rel_expr parser =
    let* arith_expr = ArithExprParser.arith_expr_parser in
    return (ArithmeticUnderRelExpr arith_expr)

  let relation_parser : rel_expr parser =
    (* parse a lit of arith_exprs *)
    let* arith_expr, rel_ops =
      parse_with_delims ArithExprParser.arith_expr_parser (function
        | LT | GT | LE | GE | EQ | NE | Relop _ -> true
        | _ -> false)
    in

    (* combine the arith_exprs and rel_ops into a rel_expr *)
    return (combine_arith_exprs_into_rel_expr arith_expr rel_ops)

  let rel_expr_parser () : rel_expr parser =
    relation_parser <|> arith_expr_parser

  let rel_expr_parser : rel_expr parser = rel_expr_parser ()
end

and ConjunctionParser : sig
  val conjunction_parser : conjunction parser
end = struct
  let rec conjunction_parser () : conjunction parser =
    let* rel_expr = RelExprParser.rel_expr_parser in
    let* next_and = check_tokens AND in
    match next_and with
    | false -> return (RelationUnderConjunction rel_expr)
    | true ->
        let* () = expect_token AND in
        let* conjunction = conjunction_parser () in
        return (Conjunction (rel_expr, conjunction))

  let conjunction_parser : conjunction parser = conjunction_parser ()
end

and DisjunctionParser : sig
  val disjunction_parser : disjunction parser
end = struct
  let rec disjunction_parser () : disjunction parser =
    let* conjunction = ConjunctionParser.conjunction_parser in
    let* next_or = check_tokens OR in
    match next_or with
    | false -> return (ConjunctionUnderDisjunction conjunction)
    | true ->
        let* () = expect_token OR in
        let* disjunction = disjunction_parser () in
        return (Disjunction (conjunction, disjunction))

  let disjunction_parser : disjunction parser = disjunction_parser ()
end

and ConsExprParser : sig
  val cons_expr_parser : cons_expr parser
end = struct
  (* [::] only — disjunctions and nested [::], no [|>] *)
  let rec cons_chain_parser () : cons_expr parser =
    let* disjunction = DisjunctionParser.disjunction_parser in
    let* next_cons = check_tokens ConsToken in
    match next_cons with
    | false -> return (DisjunctionUnderCons disjunction)
    | true ->
        let* () = expect_token ConsToken in
        let* rest = cons_chain_parser () in
        return (Cons (disjunction, rest))

  let rec pipeline_after (acc : cons_expr) : cons_expr parser =
    let* next_pipe = check_tokens Pipeline in
    match next_pipe with
    | false -> return acc
    | true ->
        let* () = expect_token Pipeline in
        let* rhs = cons_chain_parser () in
        pipeline_after (Pipeline (acc, rhs))

  let cons_expr_parser : cons_expr parser =
    let* first = cons_chain_parser () in
    pipeline_after first
end

and ExprParser : sig
  val expr_parser : expr parser
  val block_parser : expr parser
  val pat_and_type_annotation_parser : (pat * compound_type option) parser
end = struct
  let remembered : expr parser -> expr parser = remember ()

  let rec cons_expr_parser : expr parser =
    let* cons_expr = ConsExprParser.cons_expr_parser in
    return (ConsExpr cons_expr)

  and block_parser () : expr parser =
    (* TODO: I'm pretty sure this code works. I think once we get rid of let
       expressions, it will be fine. *)
    let* () = expect_token LBrace in

    let* parts =
      parse_sep_delim ExprOrDefnParser.expr_or_defn_parser Semicolon
    in
    let* () = expect_token RBrace in
    return (Block parts)

  and function_parser () : expr parser =
    let* () = expect_token Fn in
    let* pat, type_annotation_option = pat_and_type_annotation_parser in
    (* Optional result annotation [fn (x : Int) : Int -> e]: checked by binding
       the body to an annotated name. The annotation is a single type factor
       (parenthesise function types: [: (Int -> Int)]) so that the [->] that
       starts the body is not read as part of the type. *)
    let* return_type_option =
      (let* () = expect_token Colon in
       let* ft = FactorTypeParser.factor_type_parser in
       return (Some (BasicType ft)))
      <|> return None
    in
    let* () = expect_token Arrow in
    let* body = expr_parser () in
    let body =
      match return_type_option with
      | None -> body
      | Some ct ->
          Bind (SubPat (IdPat "__fn_result"), Some ct, body, id_to_expr "__fn_result", None)
    in
    return (Function (pat, type_annotation_option, body))

  and ternary_parser () : expr parser =
    (* parse if *)
    let* () = expect_token If in
    (* parse the condition *)
    let* condition = expr_parser () in
    (* parse then *)
    let* () = expect_token Then in
    (* parse the then branch *)
    let* then_branch = expr_parser () in
    (* parse else *)
    let* () = expect_token Else in
    (* parse the else branch *)
    let* else_branch = expr_parser () in
    return (Ternary (condition, then_branch, else_branch))

  and pat_and_type_annotation_parser =
    (* Try to parse (pat : type) first *)
    (let* () = expect_token LParen in
     let* pat = PatParser.pat_parser in
     let* () = expect_token Colon in
     let* ct = CompoundTypeParser.compound_type_parser in
     let* () = expect_token RParen in
     return (pat, Some ct))
    <|>
    (* Otherwise parse just pat without annotation *)
    let* pat = PatParser.pat_parser in
    return (pat, None)

  (* Helper to parse a single binding component (pattern, args, type, body) for
     expressions *)
  and parse_single_bind_component () :
      (pat * compound_type option * expr * compound_type option * int) parser =
    let* pat, cto = pat_and_type_annotation_parser in
    (* parse argument patterns *)
    let* arg_pats_and_type_annotations : (pat * compound_type option) list =
      parse_several pat_and_type_annotation_parser
    in
    (* parse optional return type annotation : Type *)
    let* return_type_option : compound_type option =
      (let* () = expect_token Colon in
       let* ct = CompoundTypeParser.compound_type_parser in
       return (Some ct))
      <|> return None
    in
    let* () = expect_token Equals in
    let* e1 = expr_parser () in

    (* wrap body in functions *)
    let num_explicit_params = List.length arg_pats_and_type_annotations in
    return
      ( pat,
        cto,
        wrap_e1_in_functions e1 arg_pats_and_type_annotations,
        Stdlib.Option.map (whole_type num_explicit_params) return_type_option,
        num_explicit_params )

  (* In [let f p q : T = e in ...], [T] is the type of what [f] gives after its
     [n] parameters: the whole is [_ -> _ -> T]. *)
  and whole_type (n : int) (t : compound_type) : compound_type =
    if n = 0 then t else FunctionType (TypeVarWritten "_", whole_type (n - 1) t)

  and bind_rec_parser () : expr parser =
    let* () = expect_token Let in
    let* () = expect_token Rec in
    let* first_bind = parse_single_bind_component () in

    (* Try to parse 'and' clauses for mutual recursion *)
    let* and_binds =
      parse_several
        (let* () = expect_token And in
         parse_single_bind_component ())
    in

    let* () = expect_token In in
    let* e2 = expr_parser () in

    (* If we have and clauses, return BindMutRec, otherwise BindRec *)
    match and_binds with
    | [] ->
        let pat, cto, e1, return_type_option, _ = first_bind in
        return (BindRec (pat, cto, e1, e2, return_type_option))
    | _ -> return (BindMutRec (first_bind :: and_binds, e2))

  and bind_parser () : expr parser =
    let* () = expect_token Let in
    let* pat, cto = pat_and_type_annotation_parser in
    (* parse argument patterns *)
    let* arg_pats_and_type_annotations : (pat * compound_type option) list =
      parse_several pat_and_type_annotation_parser
    in
    (* parse optional return type annotation : Type *)
    let* return_type_option : compound_type option =
      (let* () = expect_token Colon in
       let* ct = CompoundTypeParser.compound_type_parser in
       return (Some ct))
      <|> return None
    in
    let* () = expect_token Equals in
    let* e1 = expr_parser () in
    let* () = expect_token In in
    (* TODO: Try printing what the remaining tokens are here *)
    let* e2 = expr_parser () in

    (* wrap body in functions *)
    return
      (Bind
         ( pat,
           cto,
           wrap_e1_in_functions e1 arg_pats_and_type_annotations,
           e2,
           Stdlib.Option.map (whole_type (List.length arg_pats_and_type_annotations)) return_type_option ))

  and branch_parser () : switch_branch parser =
    (* | pat -> expr, | p | q when guard -> expr *)
    let* () = expect_token Pipe in
    let* pat = PatParser.alternatives_parser in
    let* guard =
      (let* () = expect_token When in
       let* g = expr_parser () in
       return (Some g))
      <|> return None
    in
    let* () = expect_token Arrow in
    let* expr = expr_parser () in
    return
      ( pat,
        match guard with
        | None -> expr
        | Some g -> Ternary (g, expr, id_to_expr Env.next_arm) )

  and switch_parser () : expr parser =
    (* case e do branches *)
    (*
      Branches have the form
      | pat -> expr
    *)
    fun tokens ->
    (let* () = expect_token Case in
    let* e = expr_parser () in
    let* () = expect_token Do in
    (* parse the branches (at least one) *)
    let* branches = parse_several (branch_parser ()) in
    if branches = [] then fail else return (Switch (e, branches, position tokens))) tokens

  and expr_parser () : expr parser =
   fun tokens -> remembered (any_expr_parser ()) tokens

  and any_expr_parser () : expr parser =
    block_parser () <|> function_parser () <|> bind_rec_parser ()
    <|> bind_parser () <|> switch_parser () <|> ternary_parser ()
    <|> assignment_parser ()

  (* [r := e] is [(:=) r e] *)
  and assignment_parser () : expr parser =
   fun tokens ->
    match tokens with
    | (Fn | If | Case) :: _ -> None
    | _ -> operators_parser () tokens

  and operators_parser () : expr parser =
    let* left = cons_expr_parser in
    let* assigns = check_tokens Assign in
    if not assigns then return left
    else
      let* () = expect_token Assign in
      let* right = expr_parser () in
      return
        (app_factor_to_expr
           (Application
              (Application (FactorUnderApplication (Id ":="), ParenFactor left), ParenFactor right)))

  let expr_parser : expr parser = expr_parser ()
  let block_parser : expr parser = remember () (block_parser ())
end

and FactorTypeParser : sig
  val factor_type_parser : factor_type parser
end = struct
  let integer_type_parser : factor_type parser =
    let* () = expect_token IntegerType in
    return IntegerType

  let string_type_parser : factor_type parser =
    let* () = expect_token StringType in
    return StringType

  let boolean_type_parser : factor_type parser =
    let* () = expect_token BooleanType in
    return BooleanType

  let unit_type_parser : factor_type parser =
    let* () = expect_token UnitType in
    return UnitType

  let float_type_parser : factor_type parser =
    let* () = expect_token FloatType in
    return FloatType

  let char_type_parser : factor_type parser =
    let* () = expect_token CharType in
    return CharType

  let type_var_written_parser : factor_type parser =
    let* s =
      expect_token_get_data (function
        | Id s when is_plain_type_var_name s -> Some s
        | _ -> None)
    in
    return (TypeVarWritten s)

  let type_name_parser : factor_type parser =
    let* s = qualified_id_parser in
    if is_plain_type_var_name s then fail else return (TypeName s)

  let paren_factor_type_parser : factor_type parser =
    let* () = expect_token LParen in
    let* ct = CompoundTypeParser.compound_type_parser in
    let* () = expect_token RParen in
    return (ParenFactorType ct)

  let vector_type_parser : factor_type parser =
    let* () = expect_token LParen in
    let* cts = parse_sep_delim CompoundTypeParser.compound_type_parser Comma in
    let* () = expect_token RParen in
    return (VectorType cts)

  let list_type_parser : factor_type parser =
    let* () = expect_token LBracket in
    let* ct = CompoundTypeParser.compound_type_parser in
    let* () = expect_token RBracket in
    return (ListType ct)

  let type_app_parser : factor_type parser =
    (* type_name < args > where args is comma-separated

       treat type_name as an id token each argument in args is a
       compound_type *)

    (* New type declaration syntax: type triple<a, b, c> = (a, b, c) type
       option<a> = Some a | None type either<a, b> = Left a | Right b *)
    let* name : string = qualified_id_parser in
    let* () =
      expect_token_get_data (function
        | Relop "<" -> Some ()
        | _ -> None)
    in
    let* args = parse_sep_delim CompoundTypeParser.compound_type_parser Comma in
    let* () =
      expect_token_get_data (function
        | Relop ">" -> Some ()
        | _ -> None)
    in
    return (TypeApp (name, args))

  let record_type_parser : factor_type parser =
    (* Record type: {field1: type1, field2: type2, ...} *)
    let* () = expect_token LBrace in
    let field_parser : (string * compound_type) parser =
      let* field_name =
        expect_token_get_data (function
          | Id s -> Some s
          | _ -> None)
      in
      let* () = expect_token Colon in
      let* field_type = CompoundTypeParser.compound_type_parser in
      return (field_name, field_type)
    in
    let* fields = parse_sep_delim field_parser Comma in
    let* () = expect_token RBrace in
    return (RecordTypeWritten fields)

  let factor_type_parser () : factor_type parser =
    integer_type_parser <|> string_type_parser <|> boolean_type_parser
    <|> unit_type_parser <|> float_type_parser <|> char_type_parser
    <|> paren_factor_type_parser <|> vector_type_parser <|> list_type_parser
    <|> type_app_parser <|> record_type_parser <|> type_var_written_parser
    <|> type_name_parser

  let factor_type_parser = factor_type_parser ()
end

and CompoundTypeParser : sig
  val compound_type_parser : compound_type parser
end = struct
  (* Parse [factor (-> compound_type)*] without committing to an arrow until we
     see one — so [impl Show for int where] does not consume [int] then fail. *)
  let rec compound_type_parser () : compound_type parser =
    let* ft = FactorTypeParser.factor_type_parser in
    (let* () = expect_token Arrow in
     let* ct = compound_type_parser () in
     return (FunctionType (ft, ct)))
    <|> return (BasicType ft)

  let compound_type_parser : compound_type parser = remember () (compound_type_parser ())
end

and DefnParser : sig
  val defn_parser : defn parser
  val defns_parser : defn list parser
end = struct
  let class_constraint_parser : (string * compound_type) parser =
    let* cls = qualified_id_parser in
    let* ty = CompoundTypeParser.compound_type_parser in
    return (cls, ty)

  let optional_class_constraints_parser : (string * compound_type) list parser =
    (let* () = expect_token LBracket in
     let* cs = parse_sep_delim class_constraint_parser Comma in
     let* () = expect_token RBracket in
     (* [let f [] = e]: a parameter that is the empty list *)
     if cs = [] then fail else return cs)
    <|> (let* () =
           expect_token_get_data (function
             | Relop "<" -> Some ()
             | _ -> None)
         in
         let* cs = parse_sep_delim class_constraint_parser Comma in
         let* () =
           expect_token_get_data (function
             | Relop ">" -> Some ()
             | _ -> None)
         in
         return cs)
    <|> return []

  let let_defn_parser () : defn parser =
    let* () = expect_token Let in
    let* pat, cto = ExprParser.pat_and_type_annotation_parser in
    let* class_constraints = optional_class_constraints_parser in
    (* parse argument patterns *)
    let* arg_pats_and_type_annotations : (pat * compound_type option) list =
      parse_several ExprParser.pat_and_type_annotation_parser
    in
    (* parse optional type annotation : Type *)
    let* type_annot_option : compound_type option =
      (let* () = expect_token Colon in
       let* ct = CompoundTypeParser.compound_type_parser in
       return (Some ct))
      <|> return None
    in
    let* () = expect_token Equals in
    let* e1 = ExprParser.expr_parser in

    (* Determine if this is a value type annotation or return type annotation *)
    let final_cto, return_type_option =
      match (arg_pats_and_type_annotations, cto, type_annot_option) with
      | [], None, Some t ->
          (* No arguments and no prior type annotation: this is a value type
             annotation *)
          (Some t, None)
      | _, _, Some t ->
          (* Has arguments or prior type annotation: this is a return type
             annotation *)
          (cto, Some t)
      | _, _, None ->
          (* No type annotation after arguments *)
          (cto, None)
    in

    (* wrap body in functions *)
    let num_explicit_params = List.length arg_pats_and_type_annotations in
    return
      (Defn
         ( pat,
           class_constraints,
           final_cto,
           wrap_e1_in_functions e1 arg_pats_and_type_annotations,
           return_type_option,
           num_explicit_params ))

  (* Helper to parse a single definition component (pattern, args, type,
     body) *)
  let parse_single_defn_component () :
      (pat
      * (string * compound_type) list
      * compound_type option
      * expr
      * compound_type option
      * int)
      parser =
    let* pat, cto = ExprParser.pat_and_type_annotation_parser in
    let* class_constraints = optional_class_constraints_parser in
    (* parse argument patterns *)
    let* arg_pats_and_type_annotations : (pat * compound_type option) list =
      parse_several ExprParser.pat_and_type_annotation_parser
    in
    (* parse optional type annotation : Type *)
    let* type_annot_option : compound_type option =
      (let* () = expect_token Colon in
       let* ct = CompoundTypeParser.compound_type_parser in
       return (Some ct))
      <|> return None
    in
    let* () = expect_token Equals in
    let* e1 = ExprParser.expr_parser in

    (* Determine if this is a value type annotation or return type annotation *)
    let final_cto, return_type_option =
      match (arg_pats_and_type_annotations, cto, type_annot_option) with
      | [], None, Some t ->
          (* No arguments and no prior type annotation: this is a value type
             annotation *)
          (Some t, None)
      | _, _, Some t ->
          (* Has arguments or prior type annotation: this is a return type
             annotation *)
          (cto, Some t)
      | _, _, None ->
          (* No type annotation after arguments *)
          (cto, None)
    in

    (* wrap body in functions *)
    let num_explicit_params = List.length arg_pats_and_type_annotations in
    return
      ( pat,
        class_constraints,
        final_cto,
        wrap_e1_in_functions e1 arg_pats_and_type_annotations,
        return_type_option,
        num_explicit_params )

  let let_rec_defn_parser () : defn parser =
    let* () = expect_token Let in
    let* () = expect_token Rec in
    let* first_defn = parse_single_defn_component () in

    (* Try to parse 'and' clauses for mutual recursion *)
    let* and_defns =
      parse_several
        (let* () = expect_token And in
         parse_single_defn_component ())
    in

    (* If we have and clauses, return DefnMutRec, otherwise DefnRec *)
    match and_defns with
    | [] ->
        let ( pat,
              class_constraints,
              final_cto,
              body,
              return_type_option,
              num_explicit_params ) =
          first_defn
        in
        return
          (DefnRec
             ( pat,
               class_constraints,
               final_cto,
               body,
               return_type_option,
               num_explicit_params ))
    | _ -> return (DefnMutRec (first_defn :: and_defns))

  let string_parser : string parser =
    let* s =
      expect_token_get_data (function
        | Id s when is_plain_type_var_name s -> Some s
        | _ -> None)
    in
    return s

  let method_name_after_val_parser : string parser =
    expect_token_get_data (function
      | Id s -> Some s
      | _ -> None)
    <|>
    (* [val (>>=) : …] — same parenthesized-operator syntax as expressions *)
    let* () = expect_token LParen in
    let* s =
      expect_token_get_data (function
        | Relop s | Addop s | Mulop s | Logop s -> Some s
        | Deref -> Some "!"
        | Assign -> Some ":="
        | AND -> Some "&&"
        | OR -> Some "||"
        | ConsToken -> Some "::"
        | _ -> None)
    in
    let* () = expect_token RParen in
    return s

  let method_row_parser : (string * compound_type) parser =
    let* () = expect_token Val in
    let* name = method_name_after_val_parser in
    let* () = expect_token Colon in
    let* ct = CompoundTypeParser.compound_type_parser in
    return (name, ct)

  (** [Super<f>] or [Super f] after [requires]. *)
  let requires_super_parser : (string * compound_type) parser =
    let* cls = qualified_id_parser in
    (let* () =
       expect_token_get_data (function
         | Relop s when s = "<" -> Some ()
         | _ -> None)
     in
     let* args =
       parse_sep_delim CompoundTypeParser.compound_type_parser Comma
     in
     let* () =
       expect_token_get_data (function
         | Relop s when s = ">" -> Some ()
         | _ -> None)
     in
     let () =
       if List.length args <> 1 then
         failwith
           "parser: requires Super<trait_param> must have exactly one type \
            argument (e.g. Functor<f>)"
     in
     return (cls, List.hd args))
    <|>
    let* ct = CompoundTypeParser.compound_type_parser in
    return (cls, ct)

  let trait_let_row_parser : trait_item parser =
    let* () = expect_token Let in
    let* name, body_expr =
      (let* () = expect_token Rec in
       let* ( pat,
              class_constraints,
              final_cto,
              body,
              return_type_option,
              _num_explicit_params ) =
         parse_single_defn_component ()
       in
       let () =
         match (class_constraints, final_cto, return_type_option) with
         | [], None, None -> ()
         | _ ->
             failwith
               "parser: constraints/type annotations are not allowed on trait \
                default let"
       in
       let name =
         match pat with
         | SubPat (IdPat s) | SubPat (InfixPat s) -> s
         | _ ->
             failwith
               "parser: trait defaults must use a simple name (e.g. let (>>=) \
                x f = …)"
       in
       let e2 = id_to_expr name in
       return (name, BindRec (pat, final_cto, body, e2, return_type_option)))
      <|>
      let* ( pat,
             class_constraints,
             final_cto,
             body,
             return_type_option,
             _num_explicit_params ) =
        parse_single_defn_component ()
      in
      let () =
        match (class_constraints, final_cto, return_type_option) with
        | [], None, None -> ()
        | _ ->
            failwith
              "parser: constraints/type annotations are not allowed on trait \
               default let"
      in
      let name =
        match pat with
        | SubPat (IdPat s) | SubPat (InfixPat s) -> s
        | _ ->
            failwith
              "parser: trait defaults must use a simple name (e.g. let (>>=) x \
               f = …)"
      in
      return (name, body)
    in
    return (TraitLet (name, body_expr))

  let trait_item_parser : trait_item parser =
    (let* name, ct = method_row_parser in
     return (TraitVal (name, ct)))
    <|> trait_let_row_parser

  (** One trait type parameter: [a] or [m<_>] / [f<_, _>] (kind = count of
      [_]). Without a kind annotation, arity is [-1] (inferred).

      Kind slots use [_] or [_] as [Id "_"]: the lexer treats a lone [_] as an
      identifier because underscore is [is_letter]. *)
  let kind_slot_parser : unit parser =
    expect_token WildcardPattern
    <|> expect_token_get_data (function
          | Id s when s = "_" -> Some ()
          | _ -> None)

  let trait_type_param_parser : (string * int) parser =
    let* name = string_parser in
    (let* () =
       expect_token_get_data (function
         | Relop s when s = "<" -> Some ()
         | _ -> None)
     in
     let* slots = parse_sep_delim kind_slot_parser Comma in
     let* () =
       expect_token_get_data (function
         | Relop s when s = ">" -> Some ()
         | _ -> None)
     in
     return (name, List.length slots))
    <|> return (name, -1)

  let trait_param_list_parser : (string * int) list parser =
    (let* () =
       expect_token_get_data (function
         | Relop s when s = "<" -> Some ()
         | _ -> None)
     in
     let* ps = parse_sep_delim trait_type_param_parser Comma in
     let* () =
       expect_token_get_data (function
         | Relop s when s = ">" -> Some ()
         | _ -> None)
     in
     return ps)
    <|> return []

  let class_defn_parser () : defn parser =
    let* () = expect_token Trait in
    let* class_name = qualified_id_parser in
    let* params = trait_param_list_parser in
    let* requires =
      (let* () = expect_token Requires in
       let* rs = parse_sep_delim requires_super_parser Comma in
       return rs)
      <|> return []
    in
    let* items =
      let* () = expect_token Where in
      let* ms = parse_one_or_more_opt_commas trait_item_parser in
      let* () = expect_token End in
      return ms
    in
    return (ClassDef (class_name, params, requires, items))

  let instance_defn_parser () : defn parser =
    let impl_method_name_parser : string parser =
      expect_token_get_data (function
        | Id s -> Some s
        | _ -> None)
      <|>
      (* [(++)] / [(>>=)] style method equations *)
      let* () = expect_token LParen in
      let* s =
        expect_token_get_data (function
          | Relop s | Addop s | Mulop s | Logop s -> Some s
          | Deref -> Some "!"
          | Assign -> Some ":="
          | AND -> Some "&&"
          | OR -> Some "||"
          | ConsToken -> Some "::"
          | _ -> None)
      in
      let* () = expect_token RParen in
      return s
    in
    let impl_row_parser : (string * expr) parser =
      let* starts_let = check_tokens Let in
      let* () =
        if starts_let then
          failwith
            "parser: impl methods use equations (e.g. show x = ...) and must \
             not start with [let] or [let rec]"
        else return ()
      in
      let* name = impl_method_name_parser in
      let* arg_pats_and_type_annotations : (pat * compound_type option) list =
        parse_several ExprParser.pat_and_type_annotation_parser
      in
      let* return_type_option : compound_type option =
        (let* () = expect_token Colon in
         let* ct = CompoundTypeParser.compound_type_parser in
         return (Some ct))
        <|> return None
      in
      let () =
        match return_type_option with
        | None -> ()
        | Some _ ->
            failwith
              "parser: return type annotations are not allowed on impl method \
               equations (types come from the trait)"
      in
      let* () = expect_token Equals in
      let* rhs = ExprParser.expr_parser in
      let body_expr = wrap_e1_in_functions rhs arg_pats_and_type_annotations in
      return (name, body_expr)
    in
    let* () = expect_token Impl in
    let* cls = qualified_id_parser in
    let* () = expect_token For in
    let* head_ty = CompoundTypeParser.compound_type_parser in
    let* requires =
      (let* () = expect_token Requires in
       parse_sep_delim requires_super_parser Comma)
      <|> return []
    in
    let* () = expect_token Where in
    let* impls = parse_one_or_more_opt_commas impl_row_parser <|> return [] in
    let* () = expect_token End in
    return (InstanceDef (cls, head_ty, requires, impls))

  let constructor_parser : (string * compound_type option) parser =
    let* () = expect_token Pipe in
    (* Try special constructor names: [] and (::) *)
    (let* () = expect_token LBracket in
     let* () = expect_token RBracket in
     return ("[]", None))
    <|>
    (let* () = expect_token LParen in
     let* () = expect_token ConsToken in
     let* () = expect_token RParen in
     let* payload_type =
       (let* () = expect_token Of in
        let* ct = CompoundTypeParser.compound_type_parser in
        return (Some ct))
       <|> return None
     in
     return ("(::)", payload_type))
    <|>
    (let* name = expect_token_get_data constructor_name in
    (* Check if constructor name starts with uppercase *)
    let () =
      if
        name = ""
        || not (Char.uppercase_ascii (String.get name 0) = String.get name 0)
      then failwith ("Constructor name must start with uppercase: " ^ name)
    in
    (* Check for "of" keyword - if present, parse type, otherwise nullary *)
    let* payload_type =
      (let* () = expect_token Of in
       let* ct = CompoundTypeParser.compound_type_parser in
       return (Some ct))
      <|> return None
    in
    return (name, payload_type))

  let type_alias_defn_parser_no_args () : defn parser =
    let* () = expect_token Type in
    let* name =
      expect_token_get_data (function
        | Id s -> Some s
        | _ -> None)
    in
    let* () = expect_token Equals in
    (* Check if next token is Pipe - if so, it's a sum type, otherwise type
       alias *)
    let* is_sum_type = check_tokens Pipe in
    if is_sum_type then
      let* constructors = parse_several constructor_parser in
      if constructors = [] then fail else return (SumTypeDef (name, [], constructors))
    else
      let* ct = CompoundTypeParser.compound_type_parser in
      return (TypeDef (name, [], ct))

  (* Helper to parse a single sum type component (name, args, constructors) *)
  let parse_single_sum_type_component () :
      (string * string list * (string * compound_type option) list) parser =
    let* name =
      expect_token_get_data (function
        | Id s -> Some s
        | _ -> None)
    in
    (* Try to parse type parameters <a, b, ...> *)
    let* args : string list =
      (let* () =
         expect_token_get_data (function
           | Relop "<" -> Some ()
           | _ -> None)
       in
       let* type_params = parse_sep_delim string_parser Comma in
       let* () =
         expect_token_get_data (function
           | Relop ">" -> Some ()
           | _ -> None)
       in
       return type_params)
      <|> return []
    in
    let* () = expect_token Equals in
    (* Parse constructors (at least one) *)
    let* constructors = parse_several constructor_parser in
    if constructors = [] then fail else return (name, args, constructors)

  let rec_sum_type_defn_parser_with_args () : defn parser =
    let* () = expect_token Type in
    let* () = expect_token Rec in
    let* first_type = parse_single_sum_type_component () in

    (* Try to parse 'and' clauses for mutual recursion *)
    let* and_types =
      parse_several
        (let* () = expect_token And in
         parse_single_sum_type_component ())
    in

    (* If we have and clauses, return SumTypeDefMutRec, otherwise
       SumTypeDefRec *)
    match and_types with
    | [] ->
        let name, args, constructors = first_type in
        return (SumTypeDefRec (name, args, constructors))
    | _ -> return (SumTypeDefMutRec (first_type :: and_types))

  let rec_sum_type_defn_parser_no_args () : defn parser =
    let* () = expect_token Type in
    let* () = expect_token Rec in
    let* first_type = parse_single_sum_type_component () in

    (* Try to parse 'and' clauses for mutual recursion *)
    let* and_types =
      parse_several
        (let* () = expect_token And in
         parse_single_sum_type_component ())
    in

    (* If we have and clauses, return SumTypeDefMutRec, otherwise
       SumTypeDefRec *)
    match and_types with
    | [] ->
        let name, args, constructors = first_type in
        return (SumTypeDefRec (name, args, constructors))
    | _ -> return (SumTypeDefMutRec (first_type :: and_types))

  let sum_type_defn_parser_with_args () : defn parser =
    let* () = expect_token Type in
    let* name =
      expect_token_get_data (function
        | Id s -> Some s
        | _ -> None)
    in
    let* () =
      expect_token_get_data (function
        | Relop "<" -> Some ()
        | _ -> None)
    in
    (* Parse a list of identifiers and store the strings *)
    let* args : string list = parse_sep_delim string_parser Comma in
    let* () =
      expect_token_get_data (function
        | Relop ">" -> Some ()
        | _ -> None)
    in
    let* () = expect_token Equals in
    (* Parse constructors (at least one) *)
    let* constructors = parse_several constructor_parser in
    if constructors = [] then fail else return (SumTypeDef (name, args, constructors))

  let sum_type_defn_parser_no_args () : defn parser =
    let* () = expect_token Type in
    let* name =
      expect_token_get_data (function
        | Id s -> Some s
        | _ -> None)
    in
    let* () = expect_token Equals in
    (* Parse constructors (at least one) *)
    let* constructors = parse_several constructor_parser in
    if constructors = [] then fail else return (SumTypeDef (name, [], constructors))

  let type_alias_defn_parser_with_args () : defn parser =
    let* () = expect_token Type in
    let* name =
      expect_token_get_data (function
        | Id s -> Some s
        | _ -> None)
    in
    let* () =
      expect_token_get_data (function
        | Relop "<" -> Some ()
        | _ -> None)
    in
    (* Parse a list of identifiers and store the strings *)
    let* args : string list = parse_sep_delim string_parser Comma in
    let* () =
      expect_token_get_data (function
        | Relop ">" -> Some ()
        | _ -> None)
    in
    let* () = expect_token Equals in
    (* Check if next token is Pipe - if so, it's a sum type, otherwise type
       alias *)
    let* is_sum_type = check_tokens Pipe in
    if is_sum_type then
      let* constructors = parse_several constructor_parser in
      if constructors = [] then fail else return (SumTypeDef (name, args, constructors))
    else
      let* ct = CompoundTypeParser.compound_type_parser in
      return (TypeDef (name, args, ct))

  (* [type rec ... and ...] whose members may be record types:
     [type rec Value = | Clo of Lam and Lam = { env: List<Value> }]. Record
     types are structural, so a record member is an alias, written out in
     the group's constructors; it may not refer to itself, even through
     other records (that would be an infinite type). *)
  let rec_group_with_records_parser () : defn list parser =
    let member =
      let* name = expect_token_get_data (function Id s -> Some s | _ -> None) in
      let* args =
        (let* () = expect_token_get_data (function Relop "<" -> Some () | _ -> None) in
         let* ps = parse_sep_delim string_parser Comma in
         let* () = expect_token_get_data (function Relop ">" -> Some () | _ -> None) in
         return ps)
        <|> return []
      in
      let* () = expect_token Equals in
      let* is_sum = check_tokens Pipe in
      if is_sum then
        let* ctors = parse_several constructor_parser in
        if ctors = [] then fail else return (`Sum (name, args, ctors))
      else
        let* is_record = check_tokens LBrace in
        if not is_record then fail
        else
          let* ct = CompoundTypeParser.compound_type_parser in
          return (`Record (name, args, ct))
    in
    let* () = expect_token Type in
    let* () = expect_token Rec in
    let* first = member in
    let* rest = parse_several (let* () = expect_token And in member) in
    let members = first :: rest in
    let records = List.filter_map (function `Record r -> Some r | `Sum _ -> None) members in
    let sums = List.filter_map (function `Sum s -> Some s | `Record _ -> None) members in
    if records = [] then fail
    else
      (* Replace the records' names by their bodies. *)
      let rec subst_ct (recs : (string * string list * compound_type) list) (ct : compound_type) =
        match ct with
        | BasicType ft -> BasicType (subst_ft recs ft)
        | FunctionType (ft, out) -> FunctionType (subst_ft recs ft, subst_ct recs out)
      and subst_ft recs ft =
        let expand name args =
          match List.find_opt (fun (n, _, _) -> String.equal n name) recs with
          | Some (_, params, body) when List.length params = List.length args ->
              let sub = List.combine params args in
              let rec inst_ct = function
                | BasicType f -> BasicType (inst_ft f)
                | FunctionType (f, o) -> FunctionType (inst_ft f, inst_ct o)
              and inst_ft = function
                | (TypeVarWritten p | TypeName p) as t -> (
                    match List.assoc_opt p sub with Some a -> ParenFactorType a | None -> t)
                | ParenFactorType c -> ParenFactorType (inst_ct c)
                | VectorType cs -> VectorType (List.map inst_ct cs)
                | ListType c -> ListType (inst_ct c)
                | TypeApp (n, cs) -> TypeApp (n, List.map inst_ct cs)
                | RecordTypeWritten fs -> RecordTypeWritten (List.map (fun (n, c) -> (n, inst_ct c)) fs)
                | t -> t
              in
              Some (ParenFactorType (inst_ct body))
          | _ -> None
        in
        match ft with
        | TypeName n -> ( match expand n [] with Some t -> t | None -> ft)
        | TypeApp (n, cs) -> (
            let cs = List.map (subst_ct recs) cs in
            match expand n cs with Some t -> t | None -> TypeApp (n, cs))
        | ParenFactorType c -> ParenFactorType (subst_ct recs c)
        | VectorType cs -> VectorType (List.map (subst_ct recs) cs)
        | ListType c -> ListType (subst_ct recs c)
        | RecordTypeWritten fs -> RecordTypeWritten (List.map (fun (n, c) -> (n, subst_ct recs c)) fs)
        | t -> t
      in
      let rec mentions names ct =
        match ct with
        | BasicType ft -> mentions_ft names ft
        | FunctionType (ft, out) -> mentions_ft names ft || mentions names out
      and mentions_ft names = function
        | TypeName n -> List.mem n names
        | TypeApp (n, cs) -> List.mem n names || List.exists (mentions names) cs
        | ParenFactorType c | ListType c -> mentions names c
        | VectorType cs -> List.exists (mentions names) cs
        | RecordTypeWritten fs -> List.exists (fun (_, c) -> mentions names c) fs
        | _ -> false
      in
      let names = List.map (fun (n, _, _) -> n) records in
      let rec resolve recs k =
        if k = 0 then recs
        else resolve (List.map (fun (n, ps, b) -> (n, ps, subst_ct recs b)) recs) (k - 1)
      in
      let records = resolve records (List.length records) in
      match List.find_opt (fun (_, _, b) -> mentions names b) records with
      | Some (n, _, _) ->
          failwith
            ("the record type " ^ n
           ^ " refers to itself: a recursive type needs a constructor (write `| "
           ^ String.capitalize_ascii n ^ " of { ... }` in a sum type)")
      | None ->
          let sums =
            List.map
              (fun (n, ps, ctors) ->
                (n, ps, List.map (fun (c, p) -> (c, Stdlib.Option.map (subst_ct records) p)) ctors))
              sums
          in
          let sum_defns =
            match sums with
            | [] -> []
            | [ (n, ps, ctors) ] -> [ SumTypeDefRec (n, ps, ctors) ]
            | _ -> [ SumTypeDefMutRec sums ]
          in
          return (sum_defns @ List.map (fun (n, ps, b) -> TypeDef (n, ps, b)) records)

  let rec defn_parser : defn parser =
   fun tokens ->
    (import_defn_parser () <|> use_defn_parser () <|> mod_defn_parser ()
    <|> macro_defn_parser ()
    <|> class_defn_parser ()
    <|> instance_defn_parser ()
    <|> type_alias_defn_parser_with_args ()
    <|> type_alias_defn_parser_no_args ()
    <|> rec_sum_type_defn_parser_with_args ()
    <|> rec_sum_type_defn_parser_no_args ()
    <|> sum_type_defn_parser_with_args ()
    <|> sum_type_defn_parser_no_args ()
    <|> let_rec_defn_parser () <|> let_defn_parser ())
      tokens

  and macro_defn_parser () : defn parser =
    let macro_arm_parser : macro_arm parser =
      let* matcher = parse_macro_delimited_body in
      let* () = expect_token SwitchArrow in
      let* body =
        parse_macro_tts_until (function
          | Semicolon :: _ | Comma :: _ | End :: _ -> true
          | _ -> false)
      in
      let* () = (expect_token Semicolon <|> expect_token Comma <|> return ()) in
      return (matcher, body)
    in
    let* () = expect_token MacroRules in
    let* () = expect_token Bang in
    let* name =
      expect_token_get_data (function
        | Id s -> Some s
        | _ -> None)
    in
    let* () = expect_token Where in
    let* arms = parse_several macro_arm_parser in
    let* () = expect_token End in
    let () =
      if arms = [] then
        failwith ("parser: macro_rules! " ^ name ^ " must define at least one arm")
    in
    return (MacroDef (name, arms))

  and import_defn_parser () : defn parser =
    let* () = expect_token Import in
    let* path =
      expect_token_get_data (function
        | StringToken s -> Some s
        | _ -> None)
    in
    (let* () = expect_token (Id "as") in
     let* name = expect_token_get_data (function Id s -> Some s | _ -> None) in
     return (ImportAs (path, name)))
    <|> return (ImportDef path)

  and use_defn_parser () : defn parser =
    let* () = expect_token Use in
    let* path = qualified_id_segments_parser in
    return (UseDef path)

  and mod_defn_parser () : defn parser =
    let* () = expect_token ModKw in
    let* mod_name =
      expect_token_get_data (function
        | Id s -> Some s
        | _ -> None)
    in
    let* () = expect_token Where in
    let* inner_defns = parse_several defns_parser in
    let* () = expect_token End in
    return (ModDef (mod_name, List.concat inner_defns))

  and defns_parser : defn list parser = function
    | Private :: ((Let | Type | Trait | ModKw) :: _ as tokens) ->
        let line = if !Loc.enabled then !line_of_remaining (remaining tokens) else 0 in
        Stdlib.Option.map
          (fun (ds, rest) ->
            let ds = List.map (fun d -> Expr.Private d) ds in
            List.iter (fun d -> Loc.record d line) ds;
            (ds, rest))
          (public_defns_parser tokens)
    | Private :: _ -> failwith "`private` goes before `let`, `type`, `trait` or `mod`"
    | tokens -> public_defns_parser tokens

  and public_defns_parser : defn list parser =
   fun tokens ->
    let read =
      rec_group_with_records_parser ()
      <|> let* d = defn_parser in
          return [ d ]
    in
    let result =
      match (tokens, read tokens) with
      (* [type A = ... and B = ...] is [type rec A = ... and B = ...]. *)
      | Type :: (Id _ :: _ as rest), (Some (_, And :: _) as first) -> (
          match read (Type :: Rec :: rest) with
          | Some _ as group -> group
          | None -> first)
      | _, result -> result
    in
    (match result with
    | Some (ds, _) when !Loc.enabled ->
        let line = !line_of_remaining (remaining tokens) in
        List.iter (fun d -> Loc.record d line) ds
    | _ -> ());
    result
end

and ExprOrDefnParser : sig
  val expr_or_defn_parser : expr_or_defn parser
end = struct
  let expr_or_defn_parser : expr_or_defn parser =
    (let* expr = ExprParser.expr_parser in
     return (Expr expr))
    <|>
    let* defn = DefnParser.defn_parser in
    return (Definition defn)
end

and ProgramParser : sig
  val program_parser : program parser
end = struct
  let program_parser : program parser =
    let* ds = parse_several DefnParser.defns_parser in
    return (List.concat ds)
end

(** {1 Whole-program parsing with diagnostics} *)

(** A syntax error: message and 1-based line. *)
exception Parse_error of string * int

(** Parse a lexed program. On failure, re-parses with failure tracking and
    raises [Parse_error] at the furthest token any alternative reached (the
    usual heuristic for backtracking parsers); errors raised by the parser
    itself with [failwith] (e.g. a lowercase constructor name) are reported
    at the furthest token reached when they were raised. *)
let rec parse_program_tokens ?(boundary : int option) (tokens : Lex.token list) : program =
  match boundary with
  | Some b ->
      (* A prepended prefix (the prelude) and the user's code are parsed as
         separate programs, so the user's first tokens can never extend the
         prefix's last definition. *)
      let prefix, rest = List.partition (fun t -> t.Lex.byte_start < b) tokens in
      parse_program_tokens prefix @ parse_program_tokens rest
  | None -> parse_one_program tokens

and parse_one_program (tokens : Lex.token list) : program =
  let tts = List.map (fun t -> t.Lex.token_type) tokens in
  let total = List.length tts in
  let arr = Array.of_list tokens in
  let line_of_index i =
    if total = 0 then 1
    else if i < total then arr.(i).Lex.line
    else arr.(total - 1).Lex.line
  in
  line_of_remaining := (fun n -> line_of_index (max 0 (total - n)));
  parsing_file := true;
  last_counted := (tts, total);
  Fun.protect ~finally:(fun () -> parsing_file := false; last_counted := ([], 0)) @@ fun () ->
  let near i =
    if i >= total then "unexpected end of input"
    else "syntax error near `" ^ Lex.source_of_token_type arr.(i).Lex.token_type ^ "`"
  in
  let error_from_tracked_parse () =
    let tbl = SuffixTbl.create (2 * total + 1) in
    let rec fill i l =
      SuffixTbl.replace tbl l i;
      match l with [] -> () | _ :: t -> fill (i + 1) t
    in
    fill 0 tts;
    suffix_index := Some tbl;
    furthest_index := -1;
    let outcome =
      try
        match with_memory (fun () -> ProgramParser.program_parser tts) with
        | Some (_, rest) -> `Leftover (total - List.length rest)
        | None -> `Leftover 0
      with Failure msg -> `Failed msg
    in
    suffix_index := None;
    let at = max 0 !furthest_index in
    match outcome with
    | `Failed msg -> raise (Parse_error (msg, line_of_index at))
    | `Leftover start ->
        let at = max at start in
        let msg =
          match (at = start, if start < total then Some arr.(start).Lex.token_type else None) with
          | true, Some (Id _ | Integer _ | FloatToken _ | StringToken _ | CharToken _ | Boolean _ | LParen) ->
              near at
              ^ " (top-level code must be a definition such as `let () = …`)"
          | _, _
            when at > 0 && at < total
                 && (match arr.(at).Lex.token_type with If | Case | Fn | Let -> true | _ -> false)
                 && Lex.ends_expression arr.(at - 1).Lex.token_type
                 && arr.(at).Lex.line > arr.(at - 1).Lex.line ->
              near at ^ " (to do one thing and then another, put `;` between them, inside `{ }`)"
          | _ -> near at
        in
        raise (Parse_error (msg, line_of_index at))
  in
  match (try `Parsed (with_memory (fun () -> ProgramParser.program_parser tts)) with Failure _ -> `Failure) with
  | `Parsed (Some (program, [])) -> program
  | `Parsed _ | `Failure -> error_from_tracked_parse ()
