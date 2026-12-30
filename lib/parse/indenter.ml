open Parser

type context =
  | Top_level
  | Header
  | Import
  | Let
  | Binding
  | Port
  | If
  | Case
  | Case_head
  | Case_arm
  | Type_alias
  | Type_decl
  | Type_annotation
  | Delimited
[@@deriving equal]

(** An [Opened] block owes a [DEDENT]. *)
type block = Unopened | Opened [@@deriving equal]

(** Where a token or a documentation comment stands. *)
type place = {
  column : int;  (** Counted from the start of the line. *)
  region : Data.Region.t;
  found : string;  (** The text as written. *)
}

type scope = {
  column : int;  (** The leftmost column that still belongs to the scope. *)
  context : context;
  block : block;
  start : Data.Region.t;  (** The token that opened the scope. *)
}

type next = Anything | Declaration  (** What a documentation comment stands before. *)

type t = {
  scopes : scope list;
  pending : token list;
  line_start : int;
  after_line_break : bool;
  after_space : bool;
  prev_token : token option;
  next : next;
}

let initial =
  {
    scopes = [];
    pending = [];
    line_start = 0;
    after_line_break = false;
    after_space = false;
    prev_token = None;
    next = Anything;
  }

let context state = List.nth_opt state.scopes 0 |> Option.fold ~none:Top_level ~some:(fun scope -> scope.context)
let column state = List.nth_opt state.scopes 0 |> Option.fold ~none:0 ~some:(fun scope -> scope.column)
let block state = List.nth_opt state.scopes 0 |> Option.fold ~none:Unopened ~some:(fun scope -> scope.block)
let debt scopes = List.length (List.filter (fun scope -> equal_block scope.block Opened) scopes)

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

let mark place ~column ~context state =
  { state with scopes = { column; context; block = Unopened; start = place.region } :: state.scopes }

let retag ~context state =
  { state with scopes = head (fun scope -> { scope with context }) state.scopes }

let open_block state = via (head (fun scope -> { scope with block = Opened })) state
let innermost wanted scopes = List.drop_while (fun scope -> not (equal_context scope.context wanted)) scopes

let close_until wanted token state =
  let* state = via (innermost wanted) state in
  ([ token ], state)

let close_through wanted token state =
  let* state = via (fun scopes -> List.drop 1 (innermost wanted scopes)) state in
  ([ token ], state)

let rec layout state ~indent =
  if indent >= column state then ([], state)
  else
    let* state = via (List.drop 1) state in
    layout state ~indent

let layout_line state ~indent =
  let unfinished scope : Reporting.Syntax_error.unfinished option =
    match (scope.block, scope.context) with
    | _ when scope.column <= indent -> None
    | Unopened, Binding -> Some Definition
    | Unopened, Case_arm -> Some Branch
    | Unopened, Type_decl -> Some Custom_type
    | Unopened, Type_alias -> Some Type_alias
    | Unopened, Port -> Some Port
    | Unopened, (Top_level | Header | Import | Let | If | Case | Case_head | Type_annotation | Delimited) | Opened, _ -> None
  in
  let refuse scope =
    Option.iter
      (fun what -> Reporting.Error.raise_syntax ~region:scope.start (Unfinished { what }))
      (unfinished scope)
  in
  List.iter refuse state.scopes;
  layout state ~indent

let inside_brackets state = List.exists (fun scope -> equal_context scope.context Delimited) state.scopes

let begin_line state line_start =
  { state with line_start; after_line_break = true; after_space = true }

let ends_an_expression = function
  | LCNAME _ | UCNAME _ | UCNAME_PATH _ | QUAL_LCNAME _ | ACCESS _ | INT _
  | FLOAT _ | STRING _ | CHAR _ | SHADER _ | RPAREN | RBRACE | RBRACKET | UNIT ->
      true
  | _ -> false

let field_of_its_own state =
  state.after_space
  || Option.fold ~none:true ~some:(fun token -> not (ends_an_expression token)) state.prev_token

let misplace place =
  Reporting.Error.raise_syntax ~region:place.region (Unexpected_input { found = place.found })

let opens = function
  | MODULE | PORT_MODULE -> Some Header
  | IMPORT -> Some Import
  | TYPE -> Some Type_decl
  | PORT -> Some Port
  | INFIX -> Some Binding
  | _ -> None

let offside state (place : place) token =
  let indent = place.column in
  let line = layout_line state ~indent in
  let after_case (tokens, after) =
    let closed = List.take (List.length state.scopes - List.length after.scopes) state.scopes in
    match context after with
    | Top_level | Let | Case -> (tokens, after)
    | _ when List.exists (fun scope -> equal_context scope.context Case) closed -> misplace place
    | _ -> (tokens, after)
  in
  match token with
  | EOF -> line
  | IN when indent > 0 ->
      let around = { state with scopes = List.drop 1 (innermost Let state.scopes) } in
      if indent < column around then misplace place else ([], state)
  | THEN | ELSE | OF | COMMA | RPAREN | RBRACKET | RBRACE when indent > 0 -> line
  | _ when indent > 0 -> after_case line
  | _ when inside_brackets state -> misplace place
  | LCNAME _ -> line
  | _ when Option.is_some (opens token) -> line
  | _ -> misplace place

let remark state (place : place) =
  let refuse () = misplace place in
  match (state.next, context state) with
  | Declaration, _ | Anything, Type_annotation -> refuse ()
  | Anything, _ when place.column > 0 || inside_brackets state -> refuse ()
  | Anything, context ->
      let* state = layout_line state ~indent:0 in
      ([], { state with next = (if equal_context context Header then Anything else Declaration) })

let meet_declaration state place token =
  match (state.next, token) with
  | Anything, _ | Declaration, (LCNAME _ | TYPE | PORT) -> { state with next = Anything }
  | Declaration, _ -> misplace place

let begin_block state (place : place) =
  let first = place.column in
  let* state =
    via (head (fun scope -> { scope with column = max scope.column first; block = Opened })) state
  in
  layout state ~indent:first

let begin_clause state (place : place) =
  let column = place.column in
  match context state with
  | Top_level when column > 0 -> misplace place
  | Top_level | Let -> mark place ~column:(column + 1) ~context:Binding state
  | Case -> mark place ~column:(column + 1) ~context:Case_arm state
  | Header | Import | Binding | Port | If | Case_head | Case_arm | Type_alias | Type_decl
  | Type_annotation | Delimited ->
      state

let handle state (place : place) token =
  match (token, context state) with
  | EQUAL, (Binding | Type_alias | Type_decl) | COLON, Port -> token +> open_block state
  | COLON, Binding -> COLON +> open_block (retag ~context:Type_annotation state)
  | (EQUAL | COLON), _ -> ([ token ], state)
  | ARROW, Case_arm when equal_block (block state) Unopened -> ARROW +> open_block state
  | CASE, _ -> ([ CASE ], mark place ~column:(column state) ~context:Case_head state)
  | OF, _ ->
      let* state = close_through Case_head OF state in
      ([], mark place ~column:(column state) ~context:Case state)
  | LET, _ -> ([ LET ], mark place ~column:(place.column + 1) ~context:Let state)
  | IN, _ -> close_through Let IN state
  | IF, _ -> ([ IF ], mark place ~column:(column state) ~context:If state)
  | THEN, _ -> close_until If THEN state
  | ELSE, _ -> close_through If ELSE state
  | (LPAREN | LBRACKET | LBRACE), _ ->
      let state = begin_clause state place in
      ([ token ], mark place ~column:(column state) ~context:Delimited state)
  | COMMA, _ -> close_until Delimited COMMA state
  | (RPAREN | RBRACKET | RBRACE), _ -> close_through Delimited token state
  | ALIAS, _ -> ([ ALIAS ], retag ~context:Type_alias state)
  | EOF, _ -> close_until Top_level EOF state
  | LCNAME _, (Header | Import) -> misplace place
  | _ ->
      Option.fold (opens token)
        ~none:([ token ], begin_clause state place)
        ~some:(fun context ->
          if place.column > 0 then misplace place
          else ([ token ], mark place ~column:1 ~context state))

let in_place state (place : place) token =
  match (token, state.prev_token) with
  | ACCESS field, _ when field_of_its_own state -> ACCESSOR field
  | ALIAS, Some TYPE -> ALIAS
  | ALIAS, _ -> LCNAME "alias"
  | INFIX, _ when place.column > 0 -> LCNAME "infix"
  | _ -> token

let accept state place written =
  let token = in_place state place written in
  let settled = { (meet_declaration state place token) with after_space = false; after_line_break = false } in
  let* state =
    match (context settled, block settled) with
    | (Let | Case), Unopened -> begin_block settled place
    | _ when state.after_line_break -> offside settled place token
    | _ -> ([], settled)
  in
  handle state place token

let rec next_token state lexbuf =
  match state.pending with
  | token :: rest -> (token, { state with pending = rest; prev_token = Some token })
  | [] ->
      let place ~start ~found =
        {
          column = start.Lexing.pos_cnum - state.line_start;
          region = Data.Region.of_lexing (start, lexbuf.Lexing.lex_curr_p);
          found;
        }
      in
      let rec read state (raw : Lexer.raw) =
        match raw with
        | Lexer.Skip -> ([], { state with after_space = true })
        | Lexer.Remark { start; after } ->
            let* state = remark state (place ~start ~found:"{-|") in
            read state after
        | Lexer.Line_start line_start -> ([], begin_line state line_start)
        | Lexer.Token written ->
            accept state (place ~start:lexbuf.lex_start_p ~found:(Lexing.lexeme lexbuf)) written
      in
      let pending, state = read state (Lexer.token lexbuf) in
      next_token { state with pending } lexbuf
