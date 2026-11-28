%{
  type shape = Conditional | Wider

  let declared typed names =
    match names with
    | [ name ] -> Option.map (fun (storage, input) -> (storage, input, name)) typed
    | [] | _ :: _ :: _ -> None

  let stored storage input =
    Option.bind storage (fun storage -> Option.map (fun input -> (storage, input)) input)

  let input_of = function
    | "int" -> Some Data.Shader.Int
    | "float" -> Some Data.Shader.Float
    | "vec2" -> Some Data.Shader.Vec2
    | "vec3" -> Some Data.Shader.Vec3
    | "vec4" -> Some Data.Shader.Vec4
    | "mat4" -> Some Data.Shader.Mat4
    | "sampler2D" -> Some Data.Shader.Texture
    | _ -> None
%}

%token <string> IDENT
%token <string> BUILTIN
%token VOID STRUCT
%token ATTRIBUTE CONST UNIFORM VARYING IN OUT INOUT CENTROID
%token LAYOUT SMOOTH FLAT NOPERSPECTIVE INVARIANT
%token LOWP MEDIUMP HIGHP PRECISION
%token BREAK CONTINUE DO FOR WHILE SWITCH CASE DEFAULT IF ELSE DISCARD RETURN
%token TRUE FALSE INTCONST FLOATCONST
%token LPAREN RPAREN LBRACKET RBRACKET LBRACE RBRACE DOT COMMA COLON SEMI QUESTION
%token EQUAL PLUS_EQ MINUS_EQ STAR_EQ SLASH_EQ PERCENT_EQ
%token AMP_EQ CARET_EQ BAR_EQ
%token PLUS MINUS STAR SLASH PERCENT LSHIFT RSHIFT LT GT LE GE EQ NE
%token AMP CARET BAR AND OR INC DEC BANG TILDE
%token EOF

%nonassoc NO_ELSE
%nonassoc ELSE
%nonassoc BELOW_ASSIGN
%right EQUAL PLUS_EQ MINUS_EQ STAR_EQ SLASH_EQ PERCENT_EQ AMP_EQ CARET_EQ BAR_EQ
%left OR
%left AND
%left BAR
%left CARET
%left AMP
%left EQ NE
%left LT GT LE GE
%left LSHIFT RSHIFT
%left PLUS MINUS
%left STAR SLASH PERCENT

%start <(Data.Shader.storage * Data.Shader.input * string) list> translation_unit

%%

translation_unit:
  | found=nonempty_list(external_declaration) EOF { List.filter_map Fun.id found }

external_declaration:
  | prototype SEMI { None }
  | prototype compound { None }
  | found=declaration { found }
  | type_ident declarators SEMI { None }

prototype:
  | fully_specified_type IDENT LPAREN parameters RPAREN {}
  | type_ident IDENT LPAREN parameters RPAREN {}
  | invariant_head IDENT LPAREN parameters RPAREN {}

parameters:
  | separated_list(COMMA, parameter) {}

parameter:
  | option(CONST) option(parameter_qualifier) type_specifier option(parameter_name) {}

parameter_qualifier:
  | IN {}
  | OUT {}
  | INOUT {}

parameter_name:
  | IDENT {}
  | IDENT LBRACKET conditional RBRACKET {}

declaration:
  | typed=fully_specified_type names=declarators SEMI { declared typed names }
  | invariant_declaration { None }
  | PRECISION precision type_no_precision SEMI { None }
  | qualifier SEMI { None }
  | qualifier_invariant SEMI { None }
  | qualifier IDENT LBRACE fields RBRACE block_instance SEMI { None }
  | qualifier_invariant IDENT LBRACE fields RBRACE block_instance SEMI { None }

invariant_declaration:
  | INVARIANT SEMI {}
  | invariant_head SEMI {}
  | invariant_head EQUAL assignment list(preceded(COMMA, init_declarator)) SEMI {}
  | invariant_head COMMA separated_nonempty_list(COMMA, init_declarator) SEMI {}
  | invariant_head separated_nonempty_list(COMMA, init_declarator) SEMI {}
  | INVARIANT IDENT LBRACE fields RBRACE block_instance SEMI {}

invariant_head:
  | INVARIANT IDENT {}
  | INVARIANT IDENT array_suffix {}

type_ident:
  | IDENT {}
  | IDENT array_suffix {}

block_instance:
  | {}
  | IDENT {}
  | IDENT LBRACKET option(conditional) RBRACKET {}

declarators:
  | names=separated_list(COMMA, init_declarator) { names }

init_declarator:
  | name=IDENT option(array_suffix) option(preceded(EQUAL, assignment)) { name }

fully_specified_type:
  | type_specifier_unnamed { None }
  | storage=qualifier input=type_specifier { stored storage input }
  | qualifier_invariant type_specifier { None }
  | INVARIANT type_specifier_unnamed { None }

qualifier:
  | storage=storage { storage }
  | layout option(storage) { None }
  | interpolation option(storage) { None }

qualifier_invariant:
  | INVARIANT storage {}
  | INVARIANT interpolation storage {}

any_qualifier:
  | qualifier {}
  | qualifier_invariant {}
  | INVARIANT {}

storage:
  | CONST { None }
  | ATTRIBUTE { Some Data.Shader.Attribute }
  | VARYING { Some Data.Shader.Varying }
  | IN { None }
  | OUT { None }
  | CENTROID VARYING { None }
  | CENTROID IN { None }
  | CENTROID OUT { None }
  | UNIFORM { Some Data.Shader.Uniform }

layout:
  | LAYOUT LPAREN separated_list(COMMA, layout_id) RPAREN {}

layout_id:
  | IDENT {}
  | IDENT EQUAL INTCONST {}

interpolation:
  | SMOOTH {}
  | FLAT {}
  | NOPERSPECTIVE {}

precision:
  | HIGHP {}
  | MEDIUMP {}
  | LOWP {}

type_specifier:
  | precision input=type_no_precision { input }
  | input=type_no_precision { input }

type_specifier_unnamed:
  | precision input=type_no_precision { input }
  | input=type_unnamed_no_precision { input }

type_no_precision:
  | input=type_unnamed_no_precision { input }
  | IDENT { None }
  | IDENT array_suffix { None }

type_unnamed_no_precision:
  | input=nonarray_unnamed { input }
  | input=nonarray_unnamed array_suffix { input }

nonarray_unnamed:
  | VOID { None }
  | written=BUILTIN { input_of written }
  | struct_specifier { None }

array_suffix:
  | LBRACKET RBRACKET {}
  | LBRACKET conditional RBRACKET {}

struct_specifier:
  | STRUCT option(IDENT) LBRACE fields RBRACE {}

fields:
  | nonempty_list(field) {}

field:
  | option(any_qualifier) type_specifier separated_list(COMMA, field_declarator) SEMI {}

field_declarator:
  | IDENT {}
  | IDENT LBRACKET option(conditional) RBRACKET {}

compound:
  | LBRACE list(statement) RBRACE {}

statement:
  | compound {}
  | declaration {}
  | IDENT separated_nonempty_list(COMMA, init_declarator) SEMI {}
  | IDENT LBRACKET RBRACKET declarators SEMI {}
  | index=indexed first=init_declarator more=list(preceded(COMMA, init_declarator)) SEMI
      { ignore (first, more);
        match index with
        | Conditional -> ()
        | Wider -> raise (Glsl_refusal.At $startpos(first)) }
  | expression SEMI {}
  | SEMI {}
  | IF LPAREN expression RPAREN statement %prec NO_ELSE {}
  | IF LPAREN expression RPAREN statement ELSE statement {}
  | SWITCH LPAREN expression RPAREN LBRACE list(statement) RBRACE {}
  | CASE expression COLON {}
  | DEFAULT COLON {}
  | WHILE LPAREN condition RPAREN statement {}
  | DO statement WHILE LPAREN expression RPAREN SEMI {}
  | FOR LPAREN for_init option(condition) SEMI option(expression) RPAREN statement {}
  | CONTINUE SEMI {}
  | BREAK SEMI {}
  | RETURN SEMI {}
  | RETURN expression SEMI {}
  | DISCARD SEMI {}

for_init:
  | expression SEMI {}
  | SEMI {}
  | declaration {}

condition:
  | expression {}
  | fully_specified_type IDENT EQUAL assignment {}
  | INVARIANT type_ident IDENT EQUAL assignment {}

expression:
  | shape=assignment { shape }
  | expression COMMA assignment { Wider }

assignment:
  | conditional %prec BELOW_ASSIGN { Conditional }
  | conditional assignment_operator assignment { Wider }

assignment_operator:
  | EQUAL {}
  | PLUS_EQ {}
  | MINUS_EQ {}
  | STAR_EQ {}
  | SLASH_EQ {}
  | PERCENT_EQ {}
  | AMP_EQ {}
  | CARET_EQ {}
  | BAR_EQ {}

conditional:
  | binary {}
  | binary QUESTION expression COLON assignment {}

binary:
  | unary {}
  | binary OR binary {}
  | binary AND binary {}
  | binary BAR binary {}
  | binary CARET binary {}
  | binary AMP binary {}
  | binary EQ binary {}
  | binary NE binary {}
  | binary LT binary {}
  | binary GT binary {}
  | binary LE binary {}
  | binary GE binary {}
  | binary LSHIFT binary {}
  | binary RSHIFT binary {}
  | binary PLUS binary {}
  | binary MINUS binary {}
  | binary STAR binary {}
  | binary SLASH binary {}
  | binary PERCENT binary {}

unary:
  | postfix {}
  | INC unary {}
  | DEC unary {}
  | PLUS unary {}
  | MINUS unary {}
  | BANG unary {}
  | TILDE unary {}

postfix:
  | IDENT {}
  | indexed {}
  | complex {}

indexed:
  | IDENT LBRACKET shape=expression RBRACKET { shape }

complex:
  | INTCONST {}
  | FLOATCONST {}
  | TRUE {}
  | FALSE {}
  | LPAREN expression RPAREN {}
  | call {}
  | indexed LBRACKET expression RBRACKET {}
  | complex LBRACKET expression RBRACKET {}
  | postfix DOT IDENT {}
  | postfix DOT call {}
  | postfix INC {}
  | postfix DEC {}

call:
  | IDENT LPAREN arguments RPAREN {}
  | type_specifier_unnamed LPAREN arguments RPAREN {}

arguments:
  | VOID {}
  | separated_list(COMMA, assignment) {}
