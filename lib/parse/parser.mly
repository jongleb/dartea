%{
    open Frontend
    open Data
    open Expr
    open Pattern

    let at loc value = Located.at (Region.of_lexing loc) value

    let distinct ~name ~problem items =
      let rec go seen items =
        match items with
        | [] -> ()
        | item :: rest ->
            let { Located.thing; region } = name item in
            if List.mem thing seen then Reporting.Error.raise_name ~region (problem thing)
            else go (thing :: seen) rest
      in
      go [] items;
      items

    let distinct_fields ~name fields =
      distinct ~name ~problem:(fun name -> Reporting.Name_error.Duplicate_field { name }) fields

    let distinct_parameters ~type_name parameters =
      distinct parameters
        ~name:Fun.id
        ~problem:(fun name -> Reporting.Name_error.Duplicate_type_parameter { type_name; name })

    let record_rows fields =
      distinct_fields ~name:fst fields
      |> List.map (fun (name, value) -> { name = Located.unwrap name; value })

    let within_tuple_size loc parts =
      match parts with
      | [ _; _ ] | [ _; _; _ ] -> parts
      | parts ->
          Reporting.Error.raise_syntax ~region:(Region.of_lexing loc)
            (Reporting.Syntax_error.Too_many_tuple_parts { given = List.length parts })

    let named_as ~annotated defined =
      if String.equal (Located.unwrap annotated) (Located.unwrap defined) then defined
      else
        Reporting.Error.raise_name ~region:defined.Located.region
          (Reporting.Name_error.Annotation_mismatch
             { annotated = Located.unwrap annotated; defined = Located.unwrap defined })
%}

%token <string> LCNAME
%token <string> UCNAME
%token <string> UCNAME_PATH
%token <string> QUAL_LCNAME
%token <string> ACCESS
%token <string> ACCESSOR
%token <int> INT
%token <string> STRING
%token <string> CHAR
%token <float> FLOAT
%token <Data.Shader.t> SHADER
%token EQUAL
%token EOF
%token LPAREN
%token RPAREN 
%token LBRACE
%token RBRACE
%token COMMA
%token ARROW
%token LBRACKET
%token RBRACKET
%token LET
%token IN
%token PLUS
%token MINUS
%token NEGATE
%token SUBTRACT
%token TIMES
%token DIV
%token IF
%token THEN
%token ELSE
%token CASE
%token OF
%token WILDCARD
%token UNIT
%token TWO_DOTS
%token EXPOSING
%token IMPORT
%token AS
%token EQ_EQ GT LT NOT_EQ GT_EQ LT_EQ AND OR
%token MODULE PORT_MODULE
%token PORT
%token INDENT DEDENT
%token PIPE_GT
%token APPLY_L
%token COMPOSE_L
%token COMPOSE_R
%token IDIV
%token POW
%token UMINUS
%token CONS
%token BACKSLASH
%token TYPE
%token ALIAS
%token COLON
%token PIPE
%token CONCAT
%token INFIX
%token SLASH_GT
%token LT_QUESTION
%token PIPE_EQ
%token PIPE_DOT

%nonassoc ELSE IN
%nonassoc ARROW
%nonassoc AS

%right APPLY_L
%left PIPE_GT
%right OR
%right AND
%nonassoc EQ_EQ NOT_EQ GT LT GT_EQ LT_EQ
%left PIPE_EQ
%right CONCAT CONS
%left PLUS MINUS SUBTRACT PIPE_DOT
%left TIMES DIV IDIV
%right SLASH_GT
%right POW
%left LT_QUESTION
%left COMPOSE_L
%right COMPOSE_R
%nonassoc UMINUS

%type <Frontend.Expr.t> expr
%type <Frontend.Typedef.Impl.t> type_expr
%type <Frontend.Typedef.Kind.t> type_atom_no_parens
%type <Frontend.Typedef.Impl.t> type_in_parens

%start <Frontend.Impl.t list> prog
%%

prog:
    m=ioption(module_)
    imports = list(import_)
    lst = top_decls;
    EOF { List.concat [Option.value ~default:[] m; imports; lst] }

top_decls: l=list(top_decl) { l }

top_decl:
    | d=value_decl_with_type { d }
    | d=infix_decl { d }
    | d=port_decl { d }
    | d=type_alias_decl { d }
    | d=type_decl { d }

infix_decl:
    | INFIX LCNAME INT LPAREN op=loc(package_operator) RPAREN EQUAL fn=indented(loc(LCNAME))
        { Impl.Top_declaration
            { type_part_data = None;
              body_part =
                { name = op; params = [];
                  expr = at $loc(fn) (Expr_ident fn.Located.thing) } } }

%inline
package_operator:
    | SLASH_GT { Data.Operator.Package.(to_string Slash) }
    | LT_QUESTION { Data.Operator.Package.(to_string Query) }
    | PIPE_EQ { Data.Operator.Package.(to_string Keep) }
    | PIPE_DOT { Data.Operator.Package.(to_string Ignore) }

%inline
arranged_operator:
    | PIPE_GT { "|>" }
    | APPLY_L { "<|" }
    | COMPOSE_L { "<<" }
    | COMPOSE_R { ">>" }
    | CONS { "::" }

upper_possible_dotted:
    | what=UCNAME { what }
    | what=UCNAME_PATH { what }

loc(X):
    what=X { at $loc what }

module_:
    | kind=module_kind name=loc(upper_possible_dotted) EXPOSING exposing=exposing
        { [Impl.ModuleName { name; kind }; Impl.Export exposing] }

%inline
module_kind:
    | MODULE { Impl.Normal }
    | PORT_MODULE { Impl.With_ports }

import_:
    | IMPORT name=loc(upper_possible_dotted) alias=ioption(import_alias) exp=ioption(import_exposing)
        { Impl.Import { name; alias;
                        exposing = Option.value ~default:(Exposing.Explicit []) exp } }

import_alias:
    | AS name=UCNAME { name }

import_exposing:
    | EXPOSING e=exposing { e }

exposing:
    | LPAREN TWO_DOTS RPAREN { Exposing.Open }
    | LPAREN lst=separated_nonempty_list(COMMA, exposing_item) RPAREN { Exposing.Explicit lst }

exposing_item:
    | name=loc(UCNAME) { Exposing.Upper { name; privacy=Private } }
    | name=loc(LCNAME) { Exposing.Lower name }
    | LPAREN name=loc(package_operator) RPAREN { Exposing.Lower name }
    | LPAREN name=loc(binop) RPAREN { Exposing.Lower name }
    | LPAREN name=loc(arranged_operator) RPAREN { Exposing.Lower name }
    | name=loc(UCNAME) LPAREN TWO_DOTS RPAREN { Exposing.Upper { name; privacy=Public (Region.of_lexing $loc) } }


type_alias_decl:
    | TYPE ALIAS name=loc(UCNAME) params=list(loc(LCNAME)) EQUAL typedef=indented(type_expr)
        { Impl.Type_alias
            { name; params = distinct_parameters ~type_name:(Located.unwrap name) params; typedef } }


type_decl:
    | TYPE name=loc(UCNAME) params=list(loc(LCNAME)) EQUAL ctors=indented(type_constructors)
        { let params = distinct_parameters ~type_name:(Located.unwrap name) params in
          Impl.Type_dec { Typedecl.name; params = List.map Located.unwrap params; ctors } }

type_constructors:
    | first=type_constructor rest=list(type_constructor_pipe)
        { first :: rest }

type_constructor:
    | id=loc(UCNAME) data=list(type_argument)
        { { Typedecl.id; data } }

type_constructor_pipe:
    | PIPE ctor=type_constructor { ctor }


type_expr:
    | t=type_function { t }

type_function:
    | t=type_app { t }
    | first=type_app ARROW rest=arrow_chain
        { let arguments, result = rest in
          { Typedef.Impl.parameters = [];
            body = Typedef.Kind.Tkind_function
                     { Typedef.Type_function.arguments = first :: arguments; result } } }

arrow_chain:
    | t=type_app { ([], t) }
    | t=type_app ARROW rest=arrow_chain
        { let arguments, result = rest in (t :: arguments, result) }

type_app:
    | t=type_argument { t }
    | name=loc(upper_possible_dotted) parameters=nonempty_list(type_argument)
        { { Typedef.Impl.parameters; body = Typedef.Kind.Tkind_concrete name } }

type_argument:
    | t=type_atom_no_parens { { Typedef.Impl.parameters = []; body = t } }
    | t=type_in_parens { t }

type_in_parens:
    | LPAREN RPAREN { { Typedef.Impl.parameters = []; body = Typedef.Kind.Tkind_unit } }
    | LPAREN t=type_function RPAREN { t }
    | LPAREN first=type_function COMMA rest=separated_nonempty_list(COMMA, type_function) RPAREN
        { { Typedef.Impl.parameters = [];
            body = Typedef.Kind.Tkind_tuple (within_tuple_size $loc (first :: rest)) } }

type_atom_no_parens:
    | name=loc(LCNAME) { Typedef.Kind.Tkind_var name }
    | name=loc(upper_possible_dotted) { Typedef.Kind.Tkind_concrete name }
    | UNIT { Typedef.Kind.Tkind_unit }
    | LBRACE RBRACE
        { Typedef.Kind.Tkind_record { Typedef.Type_record.values = []; row_type = None } }
    | LBRACE values=type_record_fields RBRACE
        { Typedef.Kind.Tkind_record { Typedef.Type_record.values; row_type = None } }
    | LBRACE row=loc(LCNAME) PIPE values=type_record_fields RBRACE
        { Typedef.Kind.Tkind_record { Typedef.Type_record.values; row_type = Some row } }

type_record_fields:
    | fields=separated_nonempty_list(COMMA, type_record_field)
        { distinct_fields ~name:(fun row -> row.Typedef.Type_record_row.name) fields }

type_record_field:
    | name=loc(LCNAME) COLON body=type_expr
        { { Typedef.Type_record_row.name; body } }

port_decl:
    | PORT name=loc(LCNAME) COLON INDENT typedef=type_expr DEDENT
        { Impl.Port { Port_thing.name; typedef } }

value_decl_with_type:
    | annotated=loc(LCNAME) COLON INDENT type_alias=type_expr DEDENT
      defined=loc(LCNAME) params=list(pattern_atom) EQUAL written=indented(expr)
        { 
          let name = named_as ~annotated defined in
          let type_part_data = Some Declaration.{ name = annotated; type_alias } in
          let params, expr = make_parameters ~params written in
          let body_part = Declaration.{ name; expr; params } in
          Impl.Top_declaration { type_part_data; body_part }
        }
    | name=loc(LCNAME) params=list(pattern_atom) EQUAL written=indented(expr)
        { 
          let params, expr = make_parameters ~params written in
          let body_part = Declaration.{ name; expr; params } in
          Impl.Top_declaration { type_part_data=None; body_part }
        }
   
expr:    
    | e=expr_lowered_binop { e }
    | minus=MINUS e=expr %prec UMINUS
        { at $loc (Expr_unop { name = at $loc(minus) "-"; operand = e }) }
    | e=expr_app { e }
    | e=expr_binop { e }
    | BACKSLASH params=nonempty_list(pattern_atom) ARROW written=expr %prec ARROW
        { let params, body = make_parameters ~params written in
          at $loc (Expr_lambda { params; body }) }
    | IF if_exp=expr THEN then_exp=expr ELSE else_exp=expr
        { at $loc (Expr_if_then_else { if_exp; then_exp; else_exp }) }
    | CASE expr=expr OF pattern_data_items=indented(list(case_arm))
        { at $loc (Expr_pattern { expr; pattern_data_items }) }
    | LET INDENT bindings=expr_let_defs DEDENT IN e=expr
        { make_expr_let ~bindings e }

expr_lowered_binop:
    | head=expr CONS tail=expr { at $loc (Expr_cons { head; tail }) }
    | arg=expr PIPE_GT fn=expr { at $loc (Expr_apply { fn; arg }) }
    | left=expr op=SLASH_GT right=expr
        { make_expr_apply ~args:[left; right] (at $loc(op) (Expr_ident Data.Operator.Package.(to_string Slash))) }
    | left=expr op=LT_QUESTION right=expr
        { make_expr_apply ~args:[left; right] (at $loc(op) (Expr_ident Data.Operator.Package.(to_string Query))) }
    | left=expr op=PIPE_EQ right=expr
        { make_expr_apply ~args:[left; right] (at $loc(op) (Expr_ident Data.Operator.Package.(to_string Keep))) }
    | left=expr op=PIPE_DOT right=expr
        { make_expr_apply ~args:[left; right] (at $loc(op) (Expr_ident Data.Operator.Package.(to_string Ignore))) }
    | fn=expr APPLY_L arg=expr { at $loc (Expr_apply { fn; arg }) }
    | outer=expr op=COMPOSE_L inner=expr
        { make_expr_apply ~args:[outer; inner]
            (make_qualified ~region:(Region.of_lexing $loc(op)) "Basics.<<") }
    | inner=expr op=COMPOSE_R outer=expr
        { make_expr_apply ~args:[inner; outer]
            (make_qualified ~region:(Region.of_lexing $loc(op)) "Basics.>>") }

expr_let_name_bind:
    | name=loc(LCNAME) params=list(pattern_atom) EQUAL INDENT written=expr DEDENT
        { let params, body = make_parameters ~params written in
          Bind_value { bind_type = None;
                       bind_body={ name;
                                   body = make_expr_lambda ~region:(Region.of_lexing $loc) ~params body } } }
    | annotated=loc(LCNAME) COLON INDENT content=type_expr DEDENT
      defined=loc(LCNAME) params=list(pattern_atom) EQUAL INDENT written=expr DEDENT
        { let name = named_as ~annotated defined in
          let params, body = make_parameters ~params written in
          Bind_value { bind_type = Some { name = Located.unwrap annotated; content };
                       bind_body={ name;
                                   body = make_expr_lambda ~region:(Region.of_lexing $loc) ~params body } } }
    | pattern=destructuring_pattern EQUAL INDENT value=expr DEDENT
        { Bind_pattern { pattern; value } }

destructuring_pattern:
    | WILDCARD { at $loc P_anything }
    | LPAREN p=pattern RPAREN { p }
    | LPAREN p=pattern COMMA rest=separated_nonempty_list(COMMA, pattern) RPAREN
        { at $loc (P_tuple (within_tuple_size $loc (p :: rest))) }
    | LBRACE lst=separated_list(COMMA, LCNAME) RBRACE { at $loc (P_record(lst)) }

expr_let_defs: lst=nonempty_list(expr_let_name_bind) { lst }

case_arm:
    | pattern=pattern ARROW expr=indented(expr)
        {{ pattern; expr }}    

pattern:
    | head=pattern_app CONS tail=pattern { at $loc (P_cons(head, tail)) }
    | p=pattern AS name=LCNAME { at $loc (P_alias(p, name)) }
    | p=pattern_app { p }

pattern_app:
    | name=upper_possible_dotted args=nonempty_list(pattern_atom) { at $loc (P_ctor(name, args)) }
    | p=pattern_atom { p }

pattern_atom:
    | i=STRING { at $loc (P_str i) }
    | i=CHAR { at $loc (P_chr i) }
    | i=INT { at $loc (P_int i) }
    | MINUS i=INT { at $loc (P_int (-i)) }
    | NEGATE i=INT { at $loc (P_int (-i)) }
    | WILDCARD { at $loc P_anything }
    | UNIT { at $loc P_unit }
    | i=LCNAME { at $loc (P_var i) }
    | name=upper_possible_dotted { at $loc (P_ctor(name, [])) }
    | LBRACE lst=separated_list(COMMA, LCNAME) RBRACE { at $loc (P_record(lst)) }
    | LBRACKET lst=separated_list(COMMA, pattern) RBRACKET { at $loc (P_list(lst)) }
    | LPAREN p=pattern RPAREN { p }
    | LPAREN p=pattern COMMA rest=separated_nonempty_list(COMMA, pattern) RPAREN
        { at $loc (P_tuple (within_tuple_size $loc (p :: rest))) }

expr_binop:
    e1=expr name=binop e2=expr { at $loc (Expr_binop { name; operands=(e1, e2) }) }

expr_app:
    | e=expr_postfix { e }
    | fn=expr_app arg=expr_postfix { at $loc (Expr_apply { fn; arg }) }

expr_postfix:
    | minus=NEGATE e=expr_postfix
        { at $loc (Expr_unop { name = at $loc(minus) "-"; operand = e }) }
    | base=expr_applicable fields=list(loc(ACCESS)) {
        List.fold_left
          (fun acc field ->
             Located.at (Region.merge acc.Located.region field.Located.region)
               (Expr_access { expr = acc; field }))
          base fields
    }

expr_applicable:
    | LPAREN e=expr RPAREN { e }
    | LPAREN name=binop RPAREN { make_operator_value ~region:(Region.of_lexing $loc) name }
    | LPAREN PIPE_GT RPAREN { make_qualified ~region:(Region.of_lexing $loc) "Basics.|>" }
    | LPAREN CONS RPAREN { make_qualified ~region:(Region.of_lexing $loc) "List.::" }
    | LPAREN op=package_operator RPAREN { at $loc (Expr_ident op) }
    | LPAREN APPLY_L RPAREN { make_qualified ~region:(Region.of_lexing $loc) "Basics.<|" }
    | LPAREN COMPOSE_L RPAREN { make_qualified ~region:(Region.of_lexing $loc) "Basics.<<" }
    | LPAREN COMPOSE_R RPAREN { make_qualified ~region:(Region.of_lexing $loc) "Basics.>>" }
    | LPAREN first=expr COMMA rest=separated_nonempty_list(COMMA, expr) RPAREN
        { at $loc (Expr_tuple (within_tuple_size $loc (first :: rest))) }
    | e=LCNAME { at $loc (Expr_ident e) }
    | e=STRING { at $loc (Expr_string e) }
    | e=CHAR { at $loc (Expr_char e) }
    | e=SHADER { at $loc (Expr_shader e) }
    | field=loc(ACCESSOR) { at $loc (Expr_accessor field) }
    | e=INT { at $loc (Expr_int e) }
    | e=FLOAT { at $loc (Expr_float e) }
    | UNIT { at $loc Expr_unit }
    | n=UCNAME { at $loc (Expr_constr_fixed n) }
    | n=QUAL_LCNAME { make_qualified ~region:(Region.of_lexing $loc) n }
    | n=UCNAME_PATH { make_qualified ~region:(Region.of_lexing $loc) n }
    | LBRACKET e=separated_list(COMMA, expr) RBRACKET { at $loc (Expr_list e) }
    | LBRACE RBRACE { at $loc (Expr_record []) }
    | LBRACE fields=record_fields RBRACE { at $loc (Expr_record fields) }
    | LBRACE record=loc(LCNAME) PIPE fields=record_fields RBRACE
        { at $loc (Expr_record_update
            { record = Located.map (fun name -> Expr_ident name) record; fields }) }
    | LBRACE record=loc(QUAL_LCNAME) PIPE fields=record_fields RBRACE
        { at $loc (Expr_record_update
            { record = make_qualified ~region:record.Located.region record.Located.thing; fields }) }

record_fields:
    | fields=separated_nonempty_list(COMMA, record_field) { record_rows fields }

record_field:
    | name=loc(LCNAME) EQUAL value=expr { (name, value) }

%inline
binop:
    | PLUS { "+" }
    | MINUS { "-" }
    | SUBTRACT { "-" }
    | DIV { "/" }
    | IDIV { "//" }
    | POW { "^" }
    | TIMES { "*" }
    | CONCAT { "++" }
    | EQ_EQ { "==" }
    | NOT_EQ { "/=" }
    | GT { ">" }
    | LT { "<" }
    | GT_EQ { ">=" }
    | LT_EQ { "<=" }
    | AND { "&&" }
    | OR { "||" }

indented(X): INDENT x=X DEDENT { x }
