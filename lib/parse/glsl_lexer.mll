{
  open Glsl_parser

  exception Problem of { offset : int; lines : string list }
  exception Stray of int

  let words =
    let named token written = List.map (fun word -> (word, token word)) (String.split_on_char ' ' written) in
    [
      ("attribute", ATTRIBUTE); ("const", CONST); ("uniform", UNIFORM); ("varying", VARYING);
      ("layout", LAYOUT); ("centroid", CENTROID); ("flat", FLAT); ("smooth", SMOOTH);
      ("noperspective", NOPERSPECTIVE); ("break", BREAK); ("continue", CONTINUE); ("do", DO);
      ("for", FOR); ("while", WHILE); ("switch", SWITCH); ("case", CASE); ("default", DEFAULT);
      ("if", IF); ("else", ELSE); ("in", IN); ("out", OUT); ("inout", INOUT); ("void", VOID);
      ("true", TRUE); ("false", FALSE); ("invariant", INVARIANT); ("discard", DISCARD);
      ("return", RETURN); ("lowp", LOWP); ("mediump", MEDIUMP); ("highp", HIGHP);
      ("precision", PRECISION); ("struct", STRUCT);
    ]
    @ named (fun word -> BUILTIN word)
        "float int uint bool mat2 mat3 mat4 mat2x2 mat2x3 mat2x4 mat3x2 mat3x3 mat3x4 \
         mat4x2 mat4x3 mat4x4 vec2 vec3 vec4 ivec2 ivec3 ivec4 bvec2 bvec3 bvec4 uvec2 \
         uvec3 uvec4 sampler1D sampler2D sampler3D samplerCube sampler1DShadow \
         sampler2DShadow samplerCubeShadow sampler1DArray sampler2DArray \
         sampler1DArrayShadow sampler2DArrayShadow isampler1D isampler2D isampler3D \
         isamplerCube isampler1DArray isampler2DArray usampler1D usampler2D usampler3D \
         usamplerCube usampler1DArray usampler2DArray sampler2DRect sampler2DRectShadow \
         isampler2DRect usampler2DRect samplerBuffer isamplerBuffer usamplerBuffer \
         sampler2DMS isampler2DMS usampler2DMS sampler2DMSArray isampler2DMSArray \
         usampler2DMSArray"

  let reserved =
    String.split_on_char ' '
        "common partition active asm class union enum typedef template this packed \
         goto inline noinline volatile public static extern external interface long \
         short double half fixed unsigned superp input output hvec2 hvec3 hvec4 dvec2 \
         dvec3 dvec4 fvec2 fvec3 fvec4 sampler3DRect filter image1D image2D image3D \
         imageCube iimage1D iimage2D iimage3D iimageCube uimage1D uimage2D uimage3D \
         uimageCube image1DArray image2DArray iimage1DArray iimage2DArray \
         uimage1DArray uimage2DArray image1DShadow image2DShadow image1DArrayShadow \
         image2DArrayShadow imageBuffer iimageBuffer uimageBuffer sizeof cast \
         namespace using row_major"

  let identifier lexbuf written =
    let refuse line = raise (Problem { offset = Lexing.lexeme_end lexbuf; lines = [ line ] }) in
    let rec scan = function
      | '_' :: '_' :: _ -> refuse (written ^ " is reserved (two consecutive underscores)")
      | _ :: rest -> scan rest
      | [] -> IDENT written
    in
    Option.fold
      ~none:(fun () -> scan (List.of_seq (String.to_seq written)))
      ~some:(fun _ () -> refuse (written ^ " is reserved"))
      (List.find_opt (String.equal written) reserved)
      ()
}

let digit = ['0'-'9']
let octal = ['0'-'7']
let hex = ['0'-'9' 'a'-'f' 'A'-'F']
let exponent = ['e' 'E'] ['+' '-']? digit+
let space = [' ' '\t' '\n' '\r' '\011' '\012']

rule token = parse
  | space                      { token lexbuf }
  | "//" [^ '\n']*             { token lexbuf }
  | "/*"                       { comment lexbuf; token lexbuf }
  | ['a'-'z' 'A'-'Z' '_'] ['a'-'z' 'A'-'Z' '0'-'9' '_']* as written
                               { Option.fold ~none:(fun () -> identifier lexbuf written)
                                   ~some:(fun found () -> found)
                                   (List.assoc_opt written words) () }
  | '0' ['x' 'X'] hex+ ['u' 'U']?  { INTCONST }
  | '0' octal+ ['u' 'U']?          { INTCONST }
  | ('0' | ['1'-'9'] digit*) ['u' 'U']? { INTCONST }
  | '0' ['8' '9' 'a'-'f' 'A'-'F'] hex*
                               { raise (Problem { offset = Lexing.lexeme_end lexbuf;
                                                  lines = [ "Invalid octal number" ] }) }
  | ['1'-'9'] digit* exponent ['f' 'F']?                { FLOATCONST }
  | ('0' | ['1'-'9'] digit*) '.' digit* exponent? ['f' 'F']? { FLOATCONST }
  | '.' digit+ exponent? ['f' 'F']?                      { FLOATCONST }
  | "<<="                      { lexbuf.Lexing.lex_curr_pos <- lexbuf.Lexing.lex_start_pos + 1;
                                 lexbuf.Lexing.lex_curr_p <-
                                   { lexbuf.Lexing.lex_curr_p with
                                     pos_cnum = lexbuf.Lexing.lex_start_p.pos_cnum + 1 };
                                 LT }
  | ">>="                      { lexbuf.Lexing.lex_curr_pos <- lexbuf.Lexing.lex_start_pos + 1;
                                 lexbuf.Lexing.lex_curr_p <-
                                   { lexbuf.Lexing.lex_curr_p with
                                     pos_cnum = lexbuf.Lexing.lex_start_p.pos_cnum + 1 };
                                 GT }
  | "<<"                       { LSHIFT }
  | ">>"                       { RSHIFT }
  | "<="                       { LE }
  | ">="                       { GE }
  | "=="                       { EQ }
  | "!="                       { NE }
  | "&&"                       { AND }
  | "||"                       { OR }
  | "++"                       { INC }
  | "--"                       { DEC }
  | "+="                       { PLUS_EQ }
  | "-="                       { MINUS_EQ }
  | "*="                       { STAR_EQ }
  | "/="                       { SLASH_EQ }
  | "%="                       { PERCENT_EQ }
  | "&="                       { AMP_EQ }
  | "^="                       { CARET_EQ }
  | "|="                       { BAR_EQ }
  | '<'                        { LT }
  | '>'                        { GT }
  | '='                        { EQUAL }
  | '+'                        { PLUS }
  | '-'                        { MINUS }
  | '*'                        { STAR }
  | '/'                        { SLASH }
  | '%'                        { PERCENT }
  | '&'                        { AMP }
  | '^'                        { CARET }
  | '|'                        { BAR }
  | '!'                        { BANG }
  | '~'                        { TILDE }
  | '?'                        { QUESTION }
  | ':'                        { COLON }
  | ';'                        { SEMI }
  | ','                        { COMMA }
  | '.'                        { DOT }
  | '('                        { LPAREN }
  | ')'                        { RPAREN }
  | '['                        { LBRACKET }
  | ']'                        { RBRACKET }
  | '{'                        { LBRACE }
  | '}'                        { RBRACE }
  | eof                        { EOF }
  | _                          { raise (Stray (Lexing.lexeme_start lexbuf)) }

and comment = parse
  | "*/"                       { () }
  | eof                        { raise (Problem { offset = Lexing.lexeme_end lexbuf; lines = [] }) }
  | _                          { comment lexbuf }
