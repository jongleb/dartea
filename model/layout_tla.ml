[@@@tla.trust_startup]
[@@@tla.opaque: Reporting.Type_error.t]

open Parse

type word = Let | In | Equal | Name | Case | Of | Arrow | Open | Close | Type | If | Then | Else | Comma | Import | Alias | Colon | Port

type written = { word : word; column : int }

type progress =
  | Reading of { cursor : int; last : written option }
  | Refused
  | Finished

type t = { layout : Indenter.t; blocks : int; progress : progress }

let width = 3
let depth = 3
let init = { layout = Indenter.initial; blocks = 0; progress = Reading { cursor = 0; last = None } }

let token word : Parser.token =
  match word with
  | Let -> LET
  | In -> IN
  | Equal -> EQUAL
  | Name -> LCNAME "x"
  | Case -> CASE
  | Of -> OF
  | Arrow -> ARROW
  | Open -> LPAREN
  | Close -> RPAREN
  | Type -> TYPE
  | If -> IF
  | Then -> THEN
  | Else -> ELSE
  | Comma -> COMMA
  | Import -> IMPORT
  | Alias -> ALIAS
  | Colon -> COLON
  | Port -> PORT

let count blocks (token : Parser.token) =
  match token with INDENT -> blocks + 1 | DEDENT -> blocks - 1 | _ -> blocks

let[@tla.ignore] read state layout column token progress =
  let place : Indenter.place = { column; region = Data.Region.nowhere; found = "" } in
  match Indenter.accept layout place token with
  | tokens, layout -> { layout; blocks = List.fold_left count state.blocks tokens; progress }
  | exception Reporting.Error.Found _ -> { init with progress = Refused }

let head_of_a_clause (scope : Indenter.scope) =
  match (scope.block, scope.context) with
  | Unopened, (Binding | Case_arm | Type_decl | Type_alias | Port) -> true
  | _ -> false

let parses (layout : Indenter.t) word =
  match word with
  | Let | Case | If -> not (List.exists head_of_a_clause layout.scopes)
  | In | Equal | Name | Of | Arrow | Open | Close | Type | Then | Else | Comma | Import | Alias | Colon | Port -> true

let[@tla.ignore] write state layout column word =
  if column > width || List.length layout.Indenter.scopes >= depth || not (parses layout word) then state
  else
    read state layout column (token word)
      (Reading { cursor = column + 1; last = Some { word; column } })

let same_line state (word : word) =
  match state.progress with
  | Reading { cursor; last = Some _ } -> write state state.layout cursor word
  | Reading { last = None; _ } | Refused | Finished -> state

let new_line state column (word : word) =
  match state.progress with
  | Reading _ -> write state (Indenter.begin_line state.layout 0) column word
  | Refused | Finished -> state
[@@tla.domain ("column", [ 0; 1; 2; 3 ])]

let comment state column =
  match state.progress with
  | Reading { last; _ } -> (
      let place : Indenter.place = { column; region = Data.Region.nowhere; found = "" } in
      match Indenter.remark (Indenter.begin_line state.layout 0) place with
      | tokens, layout ->
          { layout; blocks = List.fold_left count state.blocks tokens; progress = Reading { cursor = 0; last } }
      | exception Reporting.Error.Found _ -> { init with progress = Refused })
  | Refused | Finished -> state
[@@tla.domain ("column", [ 0; 1 ])]

let finish state =
  match state.progress with
  | Reading _ -> read state (Indenter.begin_line state.layout 0) 0 EOF Finished
  | Refused | Finished -> state

let[@tla.invariant] blocks_balance state = state.blocks = Indenter.debt state.layout.scopes

let[@tla.invariant] all_closed_at_the_end state =
  match state.progress with Finished -> state.blocks = 0 | Reading _ | Refused -> true

let[@tla.invariant] in_stays_inside state =
  match state.progress with
  | Reading { last = Some { word = In; column }; _ } -> column >= Indenter.column state.layout
  | Reading _ | Refused | Finished -> true

let[@tla.step] unfinished_is_refused before after =
  match after.progress with
  | Reading { last = Some { column; _ }; _ } ->
      not
        (List.exists
           (fun (scope : Indenter.scope) -> head_of_a_clause scope && scope.column > column)
           before.layout.scopes)
  | Reading { last = None; _ } | Refused | Finished -> true
