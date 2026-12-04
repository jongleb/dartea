type problem = { row : int; column : int; lines : string list }

type read = { token : Glsl_parser.token; start : int; stop : int }

let declarations source =
  let rejected ~quoted offset lines =
    let before = String.sub source 0 (min offset (String.length source)) in
    let line_start =
      Option.fold ~none:0 ~some:(fun at -> at + 1) (String.rindex_opt before '\n')
    in
    let row = List.length (String.split_on_char '\n' before) in
    let column =
      String.fold_left
        (fun column character ->
          match character with
          | '\t' -> column + 8 - ((column - 1) mod 8)
          | _ -> column + 1)
        1
        (String.sub before line_start (String.length before - line_start))
    in
    let shown =
      if offset >= String.length source then "unexpected end of input"
      else
        let character = source.[offset] in
        let written =
          match (character, quoted) with
          | '"', `Double -> "\\\""
          | '\'', `Single -> "\\'"
          | '\\', _ -> "\\\\"
          | '\t', _ -> "\\t"
          | '\r', _ -> "\\r"
          | '\011', _ -> "\\v"
          | '\012', _ -> "\\f"
          | ' ' .. '~', _ -> String.make 1 character
          | _ ->
              let decoded = String.get_utf_8_uchar source offset in
              "\\" ^ string_of_int (Uchar.to_int (Uchar.utf_decode_uchar decoded))
        in
        match quoted with
        | `Double -> "unexpected \"" ^ written ^ "\""
        | `Single -> "unexpected '" ^ written ^ "'"
    in
    Error { row; column; lines = shown :: lines }
  in
  let text { start; stop; _ } = String.sub source start (stop - start) in
  let keyword (read : read) =
    match read.token with
    | VOID | STRUCT | ATTRIBUTE | CONST | UNIFORM | VARYING | IN | OUT | INOUT
    | CENTROID | LAYOUT | SMOOTH | FLAT | NOPERSPECTIVE | INVARIANT | LOWP
    | MEDIUMP | HIGHP | PRECISION | BREAK | CONTINUE | DO | FOR | WHILE | SWITCH
    | CASE | DEFAULT | IF | ELSE | DISCARD | RETURN | TRUE | FALSE | BUILTIN _ ->
        Some (text read ^ " is a keyword")
    | IDENT _ | INTCONST | FLOATCONST | LPAREN | RPAREN | LBRACKET | RBRACKET
    | LBRACE | RBRACE | DOT | COMMA | COLON | SEMI | QUESTION | EQUAL | PLUS_EQ
    | MINUS_EQ | STAR_EQ | SLASH_EQ | PERCENT_EQ | AMP_EQ | CARET_EQ | BAR_EQ
    | PLUS | MINUS | STAR | SLASH | PERCENT | LSHIFT | RSHIFT | LT | GT | LE | GE
    | EQ | NE | AMP | CARET | BAR | AND | OR | INC | DEC | BANG | TILDE | EOF ->
        None
  in
  let committed history =
    let declaration =
      List.rev
        (List.fold_left
           (fun current (read : read) ->
             match read.token with SEMI | LBRACE | RBRACE -> [] | _ -> read :: current)
           [] (List.rev history))
    in
    let past_storage = function
      | { token = CENTROID; _ } :: _ :: rest -> rest
      | { token = CONST | ATTRIBUTE | VARYING | IN | OUT | UNIFORM; _ } :: rest -> rest
      | rest -> rest
    in
    let rec past_layout depth = function
      | { token = RPAREN; _ } :: rest when depth = 1 -> rest
      | { token = RPAREN; _ } :: rest -> past_layout (depth - 1) rest
      | { token = LPAREN; _ } :: rest -> past_layout (depth + 1) rest
      | _ :: rest -> past_layout depth rest
      | [] -> []
    in
    let qualified =
      match declaration with
      | { token = CONST | ATTRIBUTE | VARYING | IN | OUT | UNIFORM | CENTROID; _ } :: _ ->
          Some (past_storage declaration)
      | { token = LAYOUT; _ } :: rest -> Some (past_storage (past_layout 0 rest))
      | { token = SMOOTH | FLAT | NOPERSPECTIVE; _ } :: rest -> Some (past_storage rest)
      | _ -> None
    in
    Option.bind qualified (function
      | typed :: rest -> begin
          match (keyword typed, typed.token, rest) with
          | Some message, _, _ -> Some (typed.stop, [ message ])
          | None, IDENT _, { token = LBRACE; _ } :: _ -> None
          | None, IDENT _, next :: _ -> Some (next.start, [])
          | None, _, _ -> None
        end
      | [] -> None)
  in
  let lexbuf = Lexing.from_string source in
  let rec run history (waiting : _ Glsl_parser.MenhirInterpreter.checkpoint option) checkpoint =
    match (checkpoint : _ Glsl_parser.MenhirInterpreter.checkpoint) with
    | Glsl_parser.MenhirInterpreter.InputNeeded _ -> begin
        match Glsl_lexer.token lexbuf with
        | exception Glsl_lexer.Stray offset ->
            let quoted =
              if Glsl_parser.MenhirInterpreter.acceptable checkpoint Glsl_parser.EOF lexbuf.Lexing.lex_start_p
              then `Single
              else `Double
            in
            rejected ~quoted offset []
        | token ->
            let start = lexbuf.Lexing.lex_start_p in
            let read = { token; start = start.pos_cnum; stop = lexbuf.Lexing.lex_curr_p.pos_cnum } in
            run (read :: history) (Some checkpoint)
              (Glsl_parser.MenhirInterpreter.offer checkpoint
                 (token, start, lexbuf.Lexing.lex_curr_p))
      end
    | Glsl_parser.MenhirInterpreter.Shifting _ | Glsl_parser.MenhirInterpreter.AboutToReduce _ ->
        run history waiting (Glsl_parser.MenhirInterpreter.resume checkpoint)
    | Glsl_parser.MenhirInterpreter.HandlingError _ | Glsl_parser.MenhirInterpreter.Rejected -> begin
        match (history, waiting) with
        | failed :: earlier, Some waiting ->
            let position = lexbuf.Lexing.lex_start_p in
            let accepts token = Glsl_parser.MenhirInterpreter.acceptable waiting token position in
            let quoted = if accepts Glsl_parser.EOF then `Single else `Double in
            let plain =
              match failed.token with
              | FLOATCONST when source.[failed.start] = '.' && accepts Glsl_parser.DOT ->
                  rejected ~quoted (failed.start + 1) []
              | _ ->
                  Option.fold ~none:(rejected ~quoted failed.start [])
                    ~some:(fun message ->
                      if accepts (Glsl_parser.IDENT "") then
                        rejected ~quoted failed.stop [ message ]
                      else rejected ~quoted failed.start [])
                    (keyword failed)
            in
            Option.fold ~none:plain
              ~some:(fun (offset, lines) -> rejected ~quoted:`Double offset lines)
              (committed earlier)
        | _ -> rejected ~quoted:`Double 0 []
      end
    | Glsl_parser.MenhirInterpreter.Accepted found -> Ok (Data.Shader.make ~source found)
  in
  match run [] None (Glsl_parser.Incremental.translation_unit lexbuf.Lexing.lex_curr_p) with
  | outcome -> outcome
  | exception Glsl_lexer.Problem { offset; lines } -> rejected ~quoted:`Double offset lines
  | exception Glsl_refusal.At position -> rejected ~quoted:`Double position.pos_cnum []
