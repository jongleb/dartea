open Parser

type context =
  | Top_level
  | Header
  | Expression
  | Let
  | Binding
  | If
  | Case
  | Case_head
  | Case_arm
  | Type_alias
  | Type_decl
  | Type_annotation
  | Delimited

type scope = {
  column : int;  (** The leftmost column that still belongs to the scope. *)
  context : context;
  bracketed : bool;
}

type t = {
  scopes : scope list;
  pending : token list;
  line_start : int;
  after_line_break : bool;
  after_space : bool;
  prev_token : token option;
}

let initial =
  {
    scopes = [];
    pending = [];
    line_start = 0;
    after_line_break = false;
    after_space = false;
    prev_token = None;
  }

let current state =
  match state.scopes with
  | [] -> { column = 0; context = Top_level; bracketed = false }
  | scope :: _ -> scope

let context state = (current state).context
let column state = (current state).column
let debt scopes = List.length (List.filter (fun scope -> scope.bracketed) scopes)

let via change state =
  let scopes = change state.scopes in
  let delta = debt scopes - debt state.scopes in
  ( List.init (abs delta) (fun _ -> if delta > 0 then INDENT else DEDENT),
    { state with scopes } )

let head change = function [] -> [] | scope :: rest -> change scope :: rest

let ( let* ) (tokens, state) step =
  let more, state = step state in
  (tokens @ more, state)

let ( +> ) token (tokens, state) = (token :: tokens, state)

let mark ~column ~context state =
  { state with scopes = { column; context; bracketed = false } :: state.scopes }

let retag ~context state =
  { state with scopes = head (fun scope -> { scope with context }) state.scopes }

let push ~column ~context state =
  via (List.cons { column; context; bracketed = true }) state

let bracket state = via (head (fun scope -> { scope with bracketed = true })) state
let pop state = via (function [] -> [] | _ :: rest -> rest) state

let rec innermost wanted scopes =
  match scopes with
  | scope :: _ when scope.context = wanted -> scopes
  | _ :: rest -> innermost wanted rest
  | [] -> []

let close_until wanted token state =
  let* state = via (innermost wanted) state in
  ([ token ], state)

let close_through wanted token state =
  let* state = via (innermost wanted) state in
  let* state = pop state in
  ([ token ], state)

let rec layout state ~indent =
  if indent >= column state then ([], state)
  else
    let* state = pop state in
    layout state ~indent

let token_column state lexbuf =
  lexbuf.Lexing.lex_start_p.Lexing.pos_cnum - state.line_start

let begin_line state line_start =
  { state with line_start; after_line_break = true; after_space = true }

let ends_an_expression = function
  | LCNAME _ | UCNAME _ | UCNAME_PATH _ | QUAL_LCNAME _ | ACCESS _ | INT _
  | FLOAT _ | STRING _ | CHAR _ | SHADER _ | RPAREN | RBRACE | RBRACKET | UNIT ->
      true
  | _ -> false

let field_of_its_own state =
  state.after_space
  ||
  match state.prev_token with
  | Some token -> not (ends_an_expression token)
  | None -> true

let misplace lexbuf =
  Lexer.reject lexbuf (Reporting.Syntax_error.Unexpected_input { found = Lexing.lexeme lexbuf })

let offside state lexbuf token =
  let indent = token_column state lexbuf in
  let inside_brackets = List.exists (fun scope -> scope.context = Delimited) state.scopes in
  let layout () =
    let unfinished scope =
      (scope.context = Binding || scope.context = Case_arm)
      && (not scope.bracketed) && scope.column > indent
    in
    if List.exists unfinished state.scopes then misplace lexbuf else layout state ~indent
  in
  match token with
  | EOF -> ([], state)
  | IN when indent > 0 -> ([], state)
  | LCNAME _ | TYPE | PORT | MODULE | PORT_MODULE | IMPORT | INFIX when not inside_brackets ->
      layout ()
  | _ when indent = 0 -> misplace lexbuf
  | _ -> layout ()

let begin_block state lexbuf =
  let first = token_column state lexbuf in
  let* state =
    via (head (fun scope -> { scope with column = max scope.column first; bracketed = true })) state
  in
  layout state ~indent:first

let begin_clause state lexbuf =
  let column = token_column state lexbuf in
  match context state with
  | Top_level when column > 0 -> misplace lexbuf
  | Top_level | Let -> mark ~column:(column + 1) ~context:Binding state
  | Case -> mark ~column:(column + 1) ~context:Case_arm state
  | Header | Expression | Binding | If | Case_head | Case_arm | Type_alias | Type_decl
  | Type_annotation | Delimited ->
      state

let begin_declaration state lexbuf ~context token =
  if token_column state lexbuf > 0 then misplace lexbuf
  else ([ token ], mark ~column:1 ~context state)

let handle state lexbuf token =
  match token with
  | EQUAL -> begin
      match context state with
      | Binding | Type_alias | Type_decl -> EQUAL +> bracket state
      | Top_level | Header | Expression | Let | If | Case | Case_head | Case_arm
      | Type_annotation | Delimited ->
          ([ EQUAL ], state)
    end
  | COLON -> begin
      match context state with
      | Binding -> COLON +> bracket (retag ~context:Type_annotation state)
      | Top_level | Header | Expression | Let | If | Case | Case_head | Case_arm | Type_alias
      | Type_decl | Type_annotation | Delimited ->
          ([ COLON ], state)
    end
  | CASE -> ([ CASE ], mark ~column:(column state) ~context:Case_head state)
  | LET -> ([ LET ], mark ~column:(token_column state lexbuf + 1) ~context:Let state)
  | OF ->
      let* state = close_through Case_head OF state in
      ([], mark ~column:(column state) ~context:Case state)
  | ARROW when context state = Case_arm && not (current state).bracketed ->
      ARROW +> bracket state
  | IF -> ([ IF ], mark ~column:(column state) ~context:If state)
  | THEN -> close_until If THEN state
  | ELSE -> close_through If ELSE state
  | COMMA -> close_until Delimited COMMA state
  | MODULE | PORT_MODULE | IMPORT -> begin_declaration state lexbuf ~context:Header token
  | TYPE -> begin_declaration state lexbuf ~context:Type_decl token
  | PORT | INFIX -> begin_declaration state lexbuf ~context:Binding token
  | ALIAS -> ([ ALIAS ], retag ~context:Type_alias state)
  | LPAREN | LBRACKET | LBRACE ->
      let state = begin_clause state lexbuf in
      ([ token ], mark ~column:(column state) ~context:Delimited state)
  | RPAREN | RBRACKET | RBRACE -> close_through Delimited token state
  | IN -> close_through Let IN state
  | EOF ->
      let* state = via (fun _ -> []) state in
      ([ EOF ], state)
  | LCNAME _ when context state = Header -> misplace lexbuf
  | token -> ([ token ], begin_clause state lexbuf)

let in_place state lexbuf token =
  match (token, state.prev_token) with
  | ACCESS field, _ when field_of_its_own state -> ACCESSOR field
  | ALIAS, Some TYPE -> ALIAS
  | ALIAS, _ -> LCNAME "alias"
  | INFIX, _ when token_column state lexbuf > 0 -> LCNAME "infix"
  | _ -> token

let rec next_token state lexbuf =
  match state.pending with
  | token :: rest -> (token, { state with pending = rest; prev_token = Some token })
  | [] ->
      let pending, state =
        match Lexer.token lexbuf with
        | Lexer.Skip -> ([], { state with after_space = true })
        | Lexer.Line_start line_start -> ([], begin_line state line_start)
        | Lexer.Token written ->
            let token = in_place state lexbuf written in
            let settled = { state with after_space = false; after_line_break = false } in
            let* state =
              match state.prev_token with
              | Some (LET | OF) -> begin_block settled lexbuf
              | Some _ | None when state.after_line_break -> offside settled lexbuf token
              | Some _ | None -> ([], settled)
            in
            handle state lexbuf token
      in
      next_token { state with pending } lexbuf
