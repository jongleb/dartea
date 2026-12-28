{
  open Parser

  type raw =
    | Token of token
    | Line_start of int
    | Skip
    | Remark of { start : Lexing.position; after : raw }  (** A documentation comment. *)

  let get = Lexing.lexeme

  let region lexbuf =
    Data.Region.of_lexing (lexbuf.Lexing.lex_start_p, lexbuf.Lexing.lex_curr_p)

  let reject lexbuf problem =
    raise (Reporting.Error.Found (Reporting.Error.syntax ~region:(region lexbuf) problem))

  let reject_from start lexbuf problem =
    let region = Data.Region.of_lexing (start, lexbuf.Lexing.lex_curr_p) in
    raise (Reporting.Error.Found (Reporting.Error.syntax ~region problem))

  let token_start lexbuf = lexbuf.Lexing.lex_start_p

  let minus lexbuf =
    let around index =
      if index >= 0 && index < lexbuf.Lexing.lex_buffer_len then
        Some (Bytes.get lexbuf.Lexing.lex_buffer index)
      else None
    in
    match
      (around (lexbuf.Lexing.lex_start_pos - 1), around lexbuf.Lexing.lex_curr_pos)
    with
    | _, Some (' ' | '\n') -> SUBTRACT
    | Some (' ' | '\n'), Some _ -> NEGATE
    | _ -> MINUS

  let position lexbuf = lexbuf.Lexing.lex_curr_p.Lexing.pos_cnum

  let advance_lines lexbuf lexeme =
    let base = lexbuf.Lexing.lex_start_p.Lexing.pos_cnum in
    String.iteri
      (fun index character ->
        if character = '\n' then
          let current = lexbuf.Lexing.lex_curr_p in
          lexbuf.Lexing.lex_curr_p <-
            { current with
              Lexing.pos_lnum = current.Lexing.pos_lnum + 1;
              Lexing.pos_bol = base + index + 1 })
      lexeme

  let from_token_start lexbuf scan =
    let start = lexbuf.Lexing.lex_start_p in
    let value = scan lexbuf in
    lexbuf.Lexing.lex_start_p <- start;
    value

  let line_start lexbuf lexeme =
    match String.rindex_opt lexeme '\n' with
    | None -> position lexbuf
    | Some last -> position lexbuf - (String.length lexeme - last - 1)

  let without_leading_zeros lexbuf =
    let found = Lexing.lexeme lexbuf in
    if String.length found > 1 && found.[0] = '0' && '0' <= found.[1] && found.[1] <= '9' then
      reject lexbuf Reporting.Syntax_error.Leading_zeros
    else found

  let whole lexbuf =
    let found = without_leading_zeros lexbuf in
    match int_of_string_opt found with
    | Some number -> Token (INT number)
    | None -> reject lexbuf (Reporting.Syntax_error.Number_too_big { found })

  let escaped lexbuf digits =
    let buffer = Buffer.create 4 in
    let unknown () =
      reject lexbuf (Reporting.Syntax_error.Unknown_escape { found = Lexing.lexeme lexbuf })
    in
    let code digits =
      match String.length digits with
      | 4 | 5 | 6 -> int_of_string ("0x" ^ digits)
      | _ -> reject lexbuf (Reporting.Syntax_error.Bad_code_point { digits })
    in
    let add code =
      if Uchar.is_valid code then Buffer.add_utf_8_uchar buffer (Uchar.of_int code)
      else unknown ()
    in
    begin
      match List.map code digits with
      | [ high; low ]
        when 0xD800 <= high && high <= 0xDBFF && 0xDC00 <= low && low <= 0xDFFF ->
          add (0x10000 + ((high - 0xD800) lsl 10) + (low - 0xDC00))
      | codes -> List.iter add codes
    end;
    Buffer.contents buffer

  let escaped_characters = [
    ("\"", "\"");
    ("\\", "\\");
    ("\'", "'");
    ("n", "\n");
    ("t", "\t");
    ("r", "\r");
  ]
}

let ucname = ['A'-'Z'] ['a'-'z' 'A'-'Z' '0'-'9' '_']*
let ucname_q = ucname ('.' ucname)*
let lcname = ['a'-'z'] ['a'-'z' 'A'-'Z' '0'-'9' '_']*
let utf8_tail = ['\x80'-'\xbf']
let utf8_character =
    ['\x00'-'\x7f']
  | ['\xc2'-'\xdf'] utf8_tail
  | ['\xe0'-'\xef'] utf8_tail utf8_tail
  | ['\xf0'-'\xf4'] utf8_tail utf8_tail utf8_tail
let int = ['0'-'9']+
let word_character = ['a'-'z' 'A'-'Z' '0'-'9' '_']
let operator_character = ['+' '-' '/' '*' '=' '.' '<' '>' ':' '&' '|' '^' '?' '%' '!']
let hex_digit = ['0'-'9' 'a'-'f' 'A'-'F']
let hexadecimal = "0x" hex_digit+
let exponent = ['e' 'E'] ['+' '-']? int
let float = int ('.' int exponent? | exponent)

rule token = parse
  | ('\n' ' '*)+ as nl { advance_lines lexbuf nl; Line_start (line_start lexbuf nl) }
  | ' '             { Skip }
  | '\t'            { reject lexbuf Reporting.Syntax_error.Tab }
  | "--" [^ '\n']* { Skip }
  | "{-|"          { let start = token_start lexbuf in
                     Remark { start; after = block_comment start 1 None lexbuf } }
  | "{-"           { block_comment (token_start lexbuf) 1 None lexbuf }
  | "type"          { Token TYPE }
  | "alias"         { Token ALIAS }
  | "case"          { Token CASE }
  | "of"            { Token OF }
  | "let"           { Token LET }
  | "if"            { Token IF }
  | "then"          { Token (THEN) }
  | "else"          { Token ELSE }
  | "in"            { Token IN }
  | "exposing"      { Token (EXPOSING) }
  | "port" ' '+ "module" { Token (PORT_MODULE) }
  | "module"        { Token (MODULE) }
  | "port"          { Token (PORT) }
  | "import"        { Token (IMPORT) }
  | "infix"         { Token (INFIX) }
  | "as"            { Token (AS) }
  | "where" | '.' ("type" | "case" | "of" | "let" | "in" | "if" | "then" | "else" | "exposing" | "port" | "module" | "import" | "as" | "where")
                    { reject lexbuf (Reporting.Syntax_error.Reserved_word { found = Lexing.lexeme lexbuf }) }
  | lcname          { Token (LCNAME (Lexing.lexeme lexbuf)) }
  | ucname          { Token (UCNAME (Lexing.lexeme lexbuf)) }
  | ucname_q        { Token (UCNAME_PATH (Lexing.lexeme lexbuf)) }
  | ucname_q '.' lcname { Token (QUAL_LCNAME (Lexing.lexeme lexbuf)) }
  | '='             { Token EQUAL }
  | eof             { Token EOF }
  | "("             { Token (LPAREN) }
  | ")"             { Token (RPAREN) } 
  | "{"             { Token LBRACE }
  | "}"             { Token RBRACE }
  | "[glsl|"        { let start = token_start lexbuf in
                      Token (SHADER (from_token_start lexbuf (shader start (Buffer.create 256)))) }
  | "["             { Token (LBRACKET) }
  | "]"             { Token (RBRACKET) }
  | ","             { Token (COMMA) }
  | ":"             { Token COLON }
  | "|"             { Token (PIPE) }
  | "\\"            { Token (BACKSLASH) }
  | "->"            { Token ARROW }
  | "</>"           { Token (SLASH_GT) }
  | "<?>"           { Token (LT_QUESTION) }
  | "|="            { Token (PIPE_EQ) }
  | "|."            { Token (PIPE_DOT) }
  | "|>"            { Token (PIPE_GT) }
  | "<|"            { Token (APPLY_L) }
  | "<<"            { Token (COMPOSE_L) }
  | ">>"            { Token (COMPOSE_R) }
  | "++"            { Token (CONCAT) }
  | "//"            { Token (IDIV) }
  | "^"             { Token (POW) }
  | "+"             { Token (PLUS) }
  | "-"             { Token (minus lexbuf) }
  | "_"             { Token (WILDCARD) }
  | "*"             { Token (TIMES) }
  | "::"            { Token (CONS) }
  | ".."            { Token (TWO_DOTS) }
  | "/"             { Token (DIV) }
  | "()"            { Token (UNIT) }
  | "=="            { Token (EQ_EQ) }
  | "/="            { Token (NOT_EQ) }
  | ">="            { Token (GT_EQ) }
  | "<="            { Token (LT_EQ) }
  | "&&"            { Token (AND) }
  | "||"            { Token (OR) }
  | ">"             { Token (GT) }
  | "<"             { Token (LT) }
  | hexadecimal     { whole lexbuf }
  | int             { whole lexbuf }
  | float           { Token (FLOAT (float_of_string (without_leading_zeros lexbuf))) }
  | ['0'-'9'] word_character* ('.' word_character*)?
                    { reject lexbuf (Reporting.Syntax_error.Weird_number { found = Lexing.lexeme lexbuf }) }
  | '_' word_character+
                    { reject lexbuf (Reporting.Syntax_error.Underscore_name { found = Lexing.lexeme lexbuf }) }
  | (['+' '*' '/' '<' '>' '^' '&'] operator_character
    | '-' ['+' '/' '*' '=' '.' '<' ':' '&' '|' '^' '?' '%' '!']) operator_character*
                    { reject lexbuf (Reporting.Syntax_error.Unknown_operator { found = Lexing.lexeme lexbuf }) }
  | "\"\"\""       { let start = token_start lexbuf in
                      Token (STRING (from_token_start lexbuf (block_string start ""))) }
  | '"'             { let start = token_start lexbuf in
                      Token (STRING (from_token_start lexbuf (string start ""))) }
  | '\''            { let start = token_start lexbuf in
                      Token (CHAR (from_token_start lexbuf (character start))) }
  | "." (lcname as n)      { Token (ACCESS n) }
  | _               { reject lexbuf (Reporting.Syntax_error.Unknown_character { found = Lexing.lexeme lexbuf }) }

  and block_comment start depth opened_line = parse
  | "{-"                { block_comment start (depth + 1) opened_line lexbuf }
  | "-}"                { if depth > 1 then block_comment start (depth - 1) opened_line lexbuf
                          else
                            match opened_line with
                            | None -> Skip
                            | Some start -> Line_start start
                        }
  | '\n'                { advance_lines lexbuf (Lexing.lexeme lexbuf);
                          block_comment start depth (Some (position lexbuf)) lexbuf }
  | [^ '{' '-' '\n']+   { block_comment start depth opened_line lexbuf }
  | eof                 { reject_from start lexbuf (Reporting.Syntax_error.Unterminated { what = Block_comment }) }
  | _                   { block_comment start depth opened_line lexbuf }

  and block_string start acc = parse
  | "\"\"\""            { acc }
  | '\\'                { let esc = escape lexbuf in block_string start (acc ^ esc) lexbuf }
  | [^'"' '\\']+        { advance_lines lexbuf (Lexing.lexeme lexbuf);
                          block_string start (acc ^ (Lexing.lexeme lexbuf)) lexbuf }
  | '"'                 { block_string start (acc ^ "\"") lexbuf }
  | eof                 { reject_from start lexbuf (Reporting.Syntax_error.Unterminated { what = Block_text }) }

  and shader start written = parse
  | "|]"                { match Glsl.declarations (Buffer.contents written) with
                          | Ok shader -> shader
                          | Error { row; column; lines } ->
                              let line = start.Lexing.pos_lnum + row - 1 in
                              let column =
                                if row = 1 then start.Lexing.pos_cnum - start.Lexing.pos_bol + 1 + 6 + column
                                else column
                              in
                              let at = { Data.Region.offset = start.Lexing.pos_cnum; line; column } in
                              raise (Reporting.Error.Found
                                (Reporting.Error.syntax
                                   ~region:{ Data.Region.file = start.Lexing.pos_fname; start = at;
                                             stop = { at with column = column + 1 } }
                                   (Reporting.Syntax_error.Shader_problem { lines }))) }
  | [^ '|' '\n']+ as chunk
                        { Buffer.add_string written chunk; shader start written lexbuf }
  | '\n'                { advance_lines lexbuf "\n"; Buffer.add_char written '\n';
                          shader start written lexbuf }
  | '|'                 { Buffer.add_char written '|'; shader start written lexbuf }
  | eof                 { let opening = { start with Lexing.pos_cnum = start.Lexing.pos_cnum + 6 } in
                          raise (Reporting.Error.Found
                            (Reporting.Error.syntax
                               ~region:(Data.Region.of_lexing (start, opening))
                               Reporting.Syntax_error.Endless_shader)) }

  and character start = parse
  | '\''                { reject_from start lexbuf Reporting.Syntax_error.Empty_character }
  | '\\'                { let esc = escape lexbuf in closing_quote start esc lexbuf }
  | '\n'                { reject_from start lexbuf (Reporting.Syntax_error.Unterminated { what = Character }) }
  | [^'\'' '\\' '\n' '\x80'-'\xff']
                        { closing_quote start (Lexing.lexeme lexbuf) lexbuf }
  | utf8_character      { closing_quote start (Lexing.lexeme lexbuf) lexbuf }
  | eof                 { reject_from start lexbuf (Reporting.Syntax_error.Unterminated { what = Character }) }
  | _                   { reject_from start lexbuf Reporting.Syntax_error.Empty_character }

  and closing_quote start value = parse
  | '\''                { value }
  | eof                 { reject_from start lexbuf (Reporting.Syntax_error.Unterminated { what = Character }) }
  | _                   { reject_from start lexbuf Reporting.Syntax_error.Crowded_character }

  and string start acc = parse
  | '"'                 { acc }
  | '\\'                { let esc = escape lexbuf in string start (acc ^ esc) lexbuf }
  | [^'"' '\\' '\n']+   { string start (acc ^ (Lexing.lexeme lexbuf)) lexbuf }
  | '\n' | eof          { reject_from start lexbuf (Reporting.Syntax_error.Unterminated { what = Text }) }
  
  and escape = parse
  | 'u' '{' (hex_digit+ as high) '}' '\\' 'u' '{' (hex_digit+ as low) '}'
                        { escaped lexbuf
                            [ high; low ] }
  | 'u' '{' (hex_digit+ as code) '}'
                        { escaped lexbuf [ code ] }
  | _                   { let str = Lexing.lexeme lexbuf in
                          try List.assoc str escaped_characters
                          with Not_found ->
                            reject lexbuf (Reporting.Syntax_error.Unknown_escape { found = str }) 
                        }


