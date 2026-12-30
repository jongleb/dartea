type style = {
  width : int;
  body_on_new_line : bool;
  arm_body_on_new_line : bool;
  comma_first : bool;
  if_on_new_lines : bool;
  signature_across_lines : bool;
  let_in_on_new_line : bool;
  let_bindings_on_new_line : bool;
  data_across_lines : bool;
}

type expr =
  | Int of int
  | Var of string
  | Unit
  | Text of string
  | Access of string * string list
  | App of string * expr list
  | Binop of string * expr * expr
  | Lambda of string list * expr
  | If of expr * expr * expr
  | Let of string * expr * expr
  | Record of (string * expr) list
  | Items of expr list
  | Case of string * (string * expr) list
  | Block_let of (string * expr) list * expr

type declaration =
  | Value of { name : string; signature : int option; body : expr }
  | Data of { name : string; constructors : string list }
  | Alias of { name : string; fields : (string * string) list }

type program = {
  header : (string * string list) option;
  imports : (string * string list) list;
  declarations : declaration list;
}

let rec inline = function
  | Int n -> string_of_int n
  | Var name -> name
  | Unit -> "()"
  | Text text -> "\"" ^ text ^ "\""
  | Access (root, fields) -> String.concat "." (root :: fields)
  | App (name, arguments) -> String.concat " " (name :: List.map atom arguments)
  | Binop (operator, left, right) ->
      Printf.sprintf "%s %s %s" (atom left) operator (atom right)
  | Lambda (parameters, body) ->
      Printf.sprintf "\\%s -> %s" (String.concat " " parameters) (inline body)
  | If (condition, yes, no) ->
      Printf.sprintf "if %s then %s else %s" (inline condition) (inline yes)
        (inline no)
  | Let (name, bound, body) ->
      Printf.sprintf "let %s = %s in %s" name (inline bound) (inline body)
  | Record fields ->
      "{ "
      ^ String.concat ", " (List.map (fun (k, v) -> k ^ " = " ^ inline v) fields)
      ^ " }"
  | Items items -> "[" ^ String.concat ", " (List.map inline items) ^ "]"
  | Case _ | Block_let _ -> invalid_arg "inline: block expression"

and atom expr =
  match expr with
  | Int _ | Var _ | Unit | Text _ | Access _ | Record _ | Items _ -> inline expr
  | _ -> "(" ^ inline expr ^ ")"

let pad width = String.make width ' '

let continue_first prefix = function
  | [] -> []
  | first :: rest -> (prefix ^ String.trim first) :: rest

let rec block expr ~indent ~style =
  match expr with
  | (Record _ | Items _) when style.comma_first -> comma_first expr ~indent
  | If (condition, yes, no) when style.if_on_new_lines ->
      [
        pad indent ^ "if " ^ inline condition;
        pad indent ^ "then " ^ inline yes;
        pad indent ^ "else " ^ inline no;
      ]
  | Case (scrutinee, arms) ->
      let arm_indent = indent + style.width in
      (pad indent ^ "case " ^ scrutinee ^ " of")
      :: List.concat_map
           (fun (pattern, body) ->
             match (body, style.arm_body_on_new_line) with
             | (Case _ | Block_let _), _ | _, true ->
                 (pad arm_indent ^ pattern ^ " ->")
                 :: block body ~indent:(arm_indent + style.width) ~style
             | _, false -> [ pad arm_indent ^ pattern ^ " -> " ^ inline body ])
           arms
  | Block_let (bindings, body) -> block_let bindings body ~indent ~style
  | expr -> [ pad indent ^ inline expr ]

and block_let bindings body ~indent ~style =
  let binding_line (name, bound) = name ^ " = " ^ inline bound in
  let body_lines = block body ~indent ~style in
  let then_body prefix =
    match body with
    | Block_let _ -> prefix :: body_lines
    | _ -> continue_first (prefix ^ " ") body_lines
  in
  let tail = then_body (pad indent ^ "in") in
  match bindings with
  | [ binding ] when (not style.let_bindings_on_new_line) && not style.let_in_on_new_line
    ->
      then_body (pad indent ^ "let " ^ binding_line binding ^ " in")
  | [ binding ] when not style.let_bindings_on_new_line ->
      (pad indent ^ "let " ^ binding_line binding) :: tail
  | bindings ->
      ((pad indent ^ "let")
      :: List.map
           (fun binding -> pad (indent + style.width) ^ binding_line binding)
           bindings)
      @ tail

and comma_first expr ~indent =
  match expr with
  | Record fields ->
      layered ~opening:"{" ~closing:"}"
        (List.map (fun (k, v) -> k ^ " = " ^ inline v) fields)
        ~indent
  | Items items -> layered ~opening:"[" ~closing:"]" (List.map inline items) ~indent
  | _ -> invalid_arg "comma_first"

and layered ~opening ~closing items ~indent =
  match items with
  | [] -> [ pad indent ^ opening ^ closing ]
  | first :: rest ->
      ((pad indent ^ opening ^ " " ^ first)
       :: List.map (fun item -> pad indent ^ ", " ^ item) rest)
      @ [ pad indent ^ closing ]

let render_value ~name ~signature ~body ~style =
  let signature_lines =
    match signature with
    | None -> []
    | Some arrows ->
        let segments = List.init arrows (fun _ -> "-> Int") in
        if style.signature_across_lines then
          (name ^ ": Int")
          :: List.map (fun segment -> pad style.width ^ segment) segments
        else [ String.concat " " ((name ^ ": Int") :: segments) ]
  in
  let body_lines =
    match (body, style.body_on_new_line) with
    | (Case _ | Block_let _ | Record _ | Items _ | If _), _ | _, true ->
        (name ^ " =") :: block body ~indent:style.width ~style
    | body, false -> [ name ^ " = " ^ inline body ]
  in
  signature_lines @ body_lines

let render_declaration declaration ~style =
  match declaration with
  | Value { name; signature; body } -> render_value ~name ~signature ~body ~style
  | Data { name; constructors } ->
      if style.data_across_lines then
        (("type " ^ name)
        :: List.mapi
             (fun index constructor ->
               pad style.width
               ^ (if index = 0 then "= " else "| ")
               ^ constructor)
             constructors)
      else [ "type " ^ name ^ " = " ^ String.concat " | " constructors ]
  | Alias { name; fields } ->
      let rendered = List.map (fun (field, kind) -> field ^ ": " ^ kind) fields in
      if style.data_across_lines then
        ("type alias " ^ name ^ " =")
        :: layered ~opening:"{" ~closing:"}" rendered ~indent:style.width
      else [ "type alias " ^ name ^ " = { " ^ String.concat ", " rendered ^ " }" ]

let render program ~style =
  let header =
    match program.header with
    | None -> []
    | Some (name, exposed) ->
        [ "module " ^ name ^ " exposing (" ^ String.concat ", " exposed ^ ")" ]
  in
  let imports =
    List.map
      (fun (name, exposed) ->
        "import " ^ name ^ " exposing (" ^ String.concat ", " exposed ^ ")")
      program.imports
  in
  let declarations =
    List.map
      (fun declaration ->
        String.concat "\n" (render_declaration declaration ~style))
      program.declarations
  in
  "\n" ^ String.concat "\n\n" (header @ imports @ declarations) ^ "\n"

let brackets stream =
  List.filter
    (fun t -> t = Parse.Parser.INDENT || t = Parse.Parser.DEDENT)
    stream

let without_brackets stream =
  List.filter
    (fun t -> t <> Parse.Parser.INDENT && t <> Parse.Parser.DEDENT)
    stream

let balance stream =
  List.fold_left
    (fun (depth, lowest) token ->
      match token with
      | Parse.Parser.INDENT -> (depth + 1, lowest)
      | Parse.Parser.DEDENT -> (depth - 1, min lowest (depth - 1))
      | _ -> (depth, lowest))
    (0, 0) stream

open QCheck2

let name_gen = Gen.oneof_list [ "a"; "b"; "x"; "y"; "value"; "item" ]
let ctor_gen = Gen.oneof_list [ "A"; "B"; "Just"; "Nothing" ]
let type_name_gen = Gen.oneof_list [ "Color"; "User"; "Shape"; "Main" ]
let op_gen =
  Gen.oneof_list
    [ "+"; "-"; "*"; "//"; "^"; "=="; "&&"; "|>"; "<|"; "<<"; ">>"; "++"; "::" ]

let fields_gen value_gen =
  Gen.map
    (List.sort_uniq (fun (one, _) (other, _) -> String.compare one other))
    (Gen.list_size (Gen.int_range 1 3) (Gen.pair name_gen value_gen))

let rec simple_gen depth =
  let leaf =
    Gen.oneof
      [
        Gen.map (fun n -> Int n) (Gen.int_range 0 99);
        Gen.map (fun name -> Var name) name_gen;
        Gen.return Unit;
        Gen.map (fun text -> Text text) (Gen.oneof_list [ "hi"; "hello world" ]);
        Gen.map2 (fun root field -> Access (root, [ field ])) name_gen name_gen;
      ]
  in
  if depth <= 0 then leaf
  else
    let smaller = simple_gen (depth - 1) in
    Gen.oneof_weighted
      [
        (4, leaf);
        (2, Gen.map2 (fun name arguments -> App (name, arguments)) name_gen
              (Gen.list_size (Gen.int_range 1 3) smaller));
        (2, Gen.map3 (fun operator left right -> Binop (operator, left, right))
              op_gen smaller smaller);
        (1, Gen.map2 (fun parameters body -> Lambda (parameters, body))
              (Gen.list_size (Gen.int_range 1 2) name_gen) smaller);
        (1, Gen.map3 (fun condition yes no -> If (condition, yes, no)) smaller
              smaller smaller);
        (1, Gen.map3 (fun name bound body -> Let (name, bound, body)) name_gen
              smaller smaller);
        (1, Gen.map (fun fields -> Record fields) (fields_gen smaller));
        (1, Gen.map (fun items -> Items items)
              (Gen.list_size (Gen.int_range 1 3) smaller));
      ]

let pattern_gen =
  Gen.oneof
    [
      ctor_gen;
      Gen.return "_";
      name_gen;
      Gen.map2 (fun head tail -> head ^ " :: " ^ tail) name_gen name_gen;
      Gen.map2 (fun a b -> Printf.sprintf "[%s, %s]" a b) name_gen name_gen;
      Gen.map2 (fun a b -> Printf.sprintf "{%s, %s}" a b) name_gen name_gen;
      Gen.map2 (fun ctor argument -> ctor ^ " " ^ argument) ctor_gen name_gen;
    ]

let rec block_gen depth =
  if depth <= 0 then simple_gen 2
  else
    let smaller = block_gen (depth - 1) in
    Gen.oneof_weighted
      [
        (3, simple_gen 2);
        (3, Gen.map2 (fun scrutinee arms -> Case (scrutinee, arms)) name_gen
              (Gen.list_size (Gen.int_range 1 3) (Gen.pair pattern_gen smaller)));
        (2, Gen.map2 (fun bindings body -> Block_let (bindings, body))
              (Gen.list_size (Gen.int_range 1 3) (Gen.pair name_gen (simple_gen 2)))
              smaller);
      ]

let value_gen =
  Gen.map3
    (fun name signature body -> Value { name; signature; body })
    name_gen
    (Gen.option (Gen.int_range 0 2))
    (block_gen 2)

let data_gen =
  Gen.map2
    (fun name constructors -> Data { name; constructors })
    type_name_gen
    (Gen.list_size (Gen.int_range 1 3) ctor_gen)

let alias_gen =
  Gen.map2
    (fun name fields -> Alias { name; fields })
    type_name_gen
    (fields_gen (Gen.oneof_list [ "Int"; "String"; "Bool" ]))

let declaration_gen =
  Gen.oneof_weighted [ (5, value_gen); (2, data_gen); (2, alias_gen) ]

let exposing_gen = Gen.list_size (Gen.int_range 1 3) name_gen

let program_gen =
  let open Gen in
  let* header =
    option (pair type_name_gen exposing_gen)
  in
  let* imports =
    list_size (int_range 0 2) (pair type_name_gen exposing_gen)
  in
  let+ declarations = list_size (int_range 1 3) declaration_gen in
  { header; imports; declarations }

let style_gen =
  let open Gen in
  let* width = int_range 1 4 in
  let* body_on_new_line = bool in
  let* arm_body_on_new_line = bool in
  let* comma_first = bool in
  let* if_on_new_lines = bool in
  let* signature_across_lines = bool in
  let* let_in_on_new_line = bool in
  let* let_bindings_on_new_line = bool in
  let+ data_across_lines = bool in
  {
    width;
    body_on_new_line;
    arm_body_on_new_line;
    comma_first;
    if_on_new_lines;
    signature_across_lines;
    let_in_on_new_line;
    let_bindings_on_new_line;
    data_across_lines;
  }


let source_gen = Gen.map2 (fun program style -> render program ~style) program_gen style_gen
let print_source source = source

let law_parses =
  Test.make ~count:2000 ~name:"generated programs parse" ~print:print_source
    source_gen
    (fun source -> Result.is_ok (Parse.Main.parse ~file:"Main.elm" source))

let law_balanced =
  Test.make ~count:2000 ~name:"layout emits a balanced bracket word"
    ~print:print_source source_gen
    (fun source -> balance (Utils.layout_stream source) = (0, 0))

let law_blank_lines =
  Test.make ~count:2000 ~name:"blank lines do not change the layout"
    ~print:(fun (source, _, _) -> source)
    (Gen.triple source_gen Gen.nat_small (Gen.int_range 0 5))
    (fun (source, position, blank_width) ->
      let lines = String.split_on_char '\n' source in
      let index = position mod max 1 (List.length lines - 1) in
      let blank = String.make blank_width ' ' in
      let spliced =
        String.concat "\n"
          (List.concat
             (List.mapi
                (fun i line -> if i = index then [ blank; line ] else [ line ])
                lines))
      in
      Utils.layout_stream spliced = Utils.layout_stream source)

let law_comment_lines_ignored =
  Test.make ~count:2000 ~name:"a comment line does not change the layout"
    ~print:(fun (source, _, _) -> source)
    (Gen.triple source_gen Gen.nat_small (Gen.int_range 0 12))
    (fun (source, position, indent) ->
      let lines = String.split_on_char '\n' source in
      let index = position mod max 1 (List.length lines - 1) in
      let remark = String.make indent ' ' ^ "-- remark" in
      let spliced =
        String.concat "\n"
          (List.concat
             (List.mapi
                (fun i line -> if i = index then [ remark; line ] else [ line ])
                lines))
      in
      Utils.layout_stream spliced = Utils.layout_stream source)

let law_block_comments_ignored =
  Test.make ~count:2000 ~name:"a block comment does not change the layout"
    ~print:(fun (source, _, _) -> source)
    (Gen.triple source_gen Gen.nat_small (Gen.int_range 0 12))
    (fun (source, position, indent) ->
      let lines = String.split_on_char '\n' source in
      let index = position mod max 1 (List.length lines - 1) in
      let pad = String.make indent ' ' in
      let remark = pad ^ "{- a {- nested -} remark\n" ^ pad ^ "-}" in
      let spliced =
        String.concat "\n"
          (List.concat
             (List.mapi
                (fun i line -> if i = index then [ remark; line ] else [ line ])
                lines))
      in
      Utils.layout_stream spliced = Utils.layout_stream source)

let law_style_irrelevant =
  Test.make ~count:2000 ~name:"whitespace style does not change the token stream"
    ~print:(fun (program, left, right) ->
      let right = { right with let_bindings_on_new_line = left.let_bindings_on_new_line } in
      render program ~style:left ^ "\n----\n" ^ render program ~style:right)
    (Gen.triple program_gen style_gen style_gen)
    (fun (program, left, right) ->
      let right =
        { right with let_bindings_on_new_line = left.let_bindings_on_new_line }
      in
      Utils.layout_stream (render program ~style:left)
      = Utils.layout_stream (render program ~style:right))

let law_only_inserts_brackets =
  Test.make ~count:2000 ~name:"layout only inserts brackets"
    ~print:(fun (program, left, right) ->
      render program ~style:left ^ "\n----\n" ^ render program ~style:right)
    (Gen.triple program_gen style_gen style_gen)
    (fun (program, left, right) ->
      let stream style = Utils.layout_stream (render program ~style) in
      without_brackets (stream left) = without_brackets (stream right)
      && brackets (stream left) <> [])

let law_layout_idempotent =
  Test.make ~count:2000 ~name:"a repeated line break emits nothing"
    ~print:(fun (source, _) -> source)
    (Gen.pair source_gen (Gen.int_range 0 8))
    (fun (source, indent) ->
      let lexbuf = Lexing.from_string source in
      let rec go state =
        let _, settled = Parse.Indenter.layout state ~indent in
        fst (Parse.Indenter.layout settled ~indent) = []
        &&
        match Parse.Indenter.next_token state lexbuf with
        | Parse.Parser.EOF, _ -> true
        | _, state -> go state
      in
      go Parse.Indenter.initial)

let shift_indented_lines source ~by =
  String.concat "\n"
    (List.map
       (fun line ->
         if String.length line > 0 && line.[0] = ' ' then String.make by ' ' ^ line
         else line)
       (String.split_on_char '\n' source))

let law_uniform_shift =
  Test.make ~count:2000 ~name:"shifting every indented line keeps the stream"
    ~print:(fun (source, _) -> source)
    (Gen.pair source_gen (Gen.int_range 1 4))
    (fun (source, by) ->
      Utils.layout_stream (shift_indented_lines source ~by) = Utils.layout_stream source)

let raw_tokens input =
  let lexbuf = Lexing.from_string input in
  let rec go acc =
    match Parse.Lexer.token lexbuf with
    | Parse.Lexer.Token Parse.Parser.EOF -> List.rev acc
    | Parse.Lexer.Token token -> go (token :: acc)
    | _ -> go acc
  in
  go []

let bracket_depth tokens =
  List.fold_left
    (fun depth token ->
      match token with
      | Parse.Parser.INDENT -> depth + 1
      | Parse.Parser.DEDENT -> depth - 1
      | _ -> depth)
    0 tokens

let law_erases_to_raw_tokens =
  Test.make ~count:2000 ~name:"erasing brackets gives back the raw token stream"
    ~print:print_source source_gen
    (fun source -> without_brackets (Utils.layout_stream source) = raw_tokens source)

let law_emission_is_debt_change =
  Test.make ~count:2000 ~name:"emitted depth plus queued depth equals scope debt"
    ~print:print_source source_gen
    (fun source ->
      let lexbuf = Lexing.from_string source in
      let rec go state emitted =
        let open Parse.Indenter in
        emitted + bracket_depth state.pending = debt state.scopes
        &&
        match next_token state lexbuf with
        | Parse.Parser.EOF, state ->
            emitted = 0 && debt state.scopes = 0 && state.pending = []
        | token, state -> go state (emitted + bracket_depth [ token ])
      in
      go Parse.Indenter.initial 0)

let law_a_line_keeps_what_it_is_inside =
  Test.make ~count:2000 ~name:"a line closes the scopes that start to its right and no others"
    ~print:(fun (source, _) -> source)
    (Gen.pair source_gen (Gen.int_range 0 20))
    (fun (source, indent) ->
      let lexbuf = Lexing.from_string source in
      let rec go state =
        let _, settled = Parse.Indenter.layout state ~indent in
        let kept = List.length settled.scopes in
        let closed = List.filteri (fun index _ -> index < List.length state.scopes - kept) state.scopes in
        Parse.Indenter.column settled <= indent
        && List.for_all (fun (scope : Parse.Indenter.scope) -> scope.column > indent)
             (List.filteri (fun index _ -> index = List.length closed - 1) closed)
        &&
        match Parse.Indenter.next_token state lexbuf with
        | Parse.Parser.EOF, _ -> true
        | _, state -> go state
      in
      go Parse.Indenter.initial)

let run_with_snapshots source =
  let lexbuf = Lexing.from_string source in
  let rec go state acc =
    match Parse.Indenter.next_token state lexbuf with
    | Parse.Parser.EOF, _ -> List.rev acc
    | token, state -> go state ((token, state, lexbuf.Lexing.lex_curr_pos) :: acc)
  in
  go Parse.Indenter.initial []

let resume state source =
  let lexbuf = Lexing.from_string source in
  let rec go state acc =
    match Parse.Indenter.next_token state lexbuf with
    | Parse.Parser.EOF, _ -> List.rev acc
    | token, state -> go state (token :: acc)
  in
  go state []

let law_state_is_a_resumption_point =
  Test.make ~count:2000
    ~name:"lexing can restart from a saved state at a line break"
    ~print:(fun (source, _) -> source)
    (Gen.pair source_gen Gen.nat_small)
    (fun (source, choice) ->
      let steps = run_with_snapshots source in
      let breaks =
        List.filteri
          (fun index _ ->
            let _, _, position = List.nth steps index in
            position < String.length source && source.[position] = '\n')
          (List.mapi (fun index step -> (index, step)) steps)
      in
      match breaks with
      | [] -> true
      | breaks ->
          let index, (_, state, position) =
            List.nth breaks (choice mod List.length breaks)
          in
          let expected =
            List.filteri (fun position_in_run _ -> position_in_run > index) steps
            |> List.map (fun (token, _, _) -> token)
          in
          let rest = String.sub source position (String.length source - position) in
          resume state rest = expected)

(** A number written over many lines, with every [in] and [+] at a column of its own. *)
type nest =
  | Sum of int  (** The literal and every name in scope. *)
  | Bound of { bound : nest; body : nest; shift : int }  (** [shift] is how far [in] stands from the block around. *)
  | Branch of nest
  | Plus of { inner : nest; shift : int }  (** One more, on the line below. *)
  | Bracketed of nest

type placed = Fits of string list | Misplaced of { lines : string list; first : int }

let nest_gen =
  let rec gen depth =
    let leaf = Gen.map (fun number -> Sum number) (Gen.int_range 0 99) in
    if depth <= 0 then leaf
    else
      let smaller = gen (depth - 1) in
      let shift_gen = Gen.oneof_weighted [ (6, Gen.int_range 1 6); (1, Gen.int_range (-3) 0) ] in
      Gen.oneof_weighted
        [
          (1, leaf);
          (4, Gen.map3 (fun bound body shift -> Bound { bound; body; shift }) smaller smaller shift_gen);
          (2, Gen.map (fun inner -> Branch inner) smaller);
          (2, Gen.map2 (fun inner shift -> Plus { inner; shift }) smaller (Gen.int_range (-1) 24));
          (1, Gen.map (fun inner -> Bracketed inner) smaller);
        ]
  in
  gen 4

let placed nest =
  let rec floor nest ~around =
    match nest with
    | Sum _ | Bracketed _ -> around
    | Bound { body; _ } -> floor body ~around
    | Branch inner -> floor inner ~around:(around + 8)
    | Plus { inner; _ } -> floor inner ~around
  in
  let rec lines nest ~around ~names =
    let at = around + 4 in
    let line text = (pad at ^ text, `Fits) in
    match nest with
    | Sum number -> [ line (String.concat " + " (string_of_int number :: names)) ]
    | Bound { bound; body; shift } ->
        let name = "v" ^ string_of_int (List.length names + around) in
        let column = Int.max 1 (around + shift) in
        let fit = if column > around then `Fits else `Misplaced in
        [ line "let"; (pad (at + 4) ^ name ^ " =", `Fits) ]
        @ lines bound ~around:(at + 4) ~names
        @ [ (pad column ^ "in", fit) ]
        @ lines body ~around ~names:(name :: names)
    | Branch inner ->
        [ line "case 0 of"; (pad (at + 4) ^ "_ ->", `Fits) ] @ lines inner ~around:(at + 4) ~names
    | Plus { inner; shift } ->
        let column = Int.max 1 (around + shift) in
        let fit = if column > floor inner ~around then `Fits else `Misplaced in
        lines inner ~around ~names @ [ (pad column ^ "+ 1", fit) ]
    | Bracketed inner -> (line "(" :: lines inner ~around ~names) @ [ line ")" ]
  in
  let written = lines nest ~around:0 ~names:[] in
  let lines = List.map fst written in
  List.find_index (function _, `Misplaced -> true | _, `Fits -> false) written
  |> Option.fold ~none:(Fits lines) ~some:(fun first -> Misplaced { lines; first })

let nest_source nest =
  let (Fits lines | Misplaced { lines; _ }) = placed nest in
  String.concat "\n" ([ "module Answers exposing (answers)"; ""; ""; "number ="] @ lines
    @ [ ""; ""; "answers : Int -> String"; "answers _ ="; "    String.fromInt number"; "" ])

let nest_value nest =
  let rec value nest ~scope =
    match nest with
    | Sum number -> List.fold_left ( + ) number scope
    | Bound { bound; body; _ } -> value body ~scope:(value bound ~scope :: scope)
    | Branch inner | Bracketed inner -> value inner ~scope
    | Plus { inner; _ } -> value inner ~scope + 1
  in
  value nest ~scope:[]

let law_nests_keep_their_lines =
  Test.make ~count:2000 ~name:"the first in or + that leaves its place is where parsing stops"
    ~print:nest_source nest_gen
    (fun nest ->
      match (placed nest, Parse.Main.parse ~file:"Answers.elm" (nest_source nest)) with
      | Fits _, Ok _ -> true
      | Misplaced { first; _ }, Error error -> Int.equal (first + 5) error.region.start.line
      | Fits _, Error error -> Test.fail_report (Reporting.Error.show error)
      | Misplaced _, Ok _ -> Test.fail_report "it parsed")

let law_nests_answer ~name by =
  Test.make ~count:(Sample.setting "DARTEA_LAYOUT_LAWS" ~default:20) ~name ~print:nest_source nest_gen (fun nest ->
      match (placed nest, (by [ ("Answers.elm", nest_source nest) ] : Dartea_test_elm_laws.verdict)) with
      | Misplaced _, Refused _ -> true
      | Misplaced _, (Printed _ | Set_apart) -> Test.fail_report "it was not refused"
      | Fits _, verdict -> Dartea_test_elm_laws.prints (string_of_int (nest_value nest)) verdict)

type kind = Custom | Alias | Outward | Number | Identity | Absent [@@deriving enumerate]

(** The words of one declaration. *)
type words = {
  before : string list;  (** Up to the sign that opens the body. *)
  needed : string list;  (** From that sign to the first place where the declaration may end. *)
  rest : string list;
}

(** What is wrong with a declaration. *)
type flaw =
  | Cut of int  (** Only so many words are written. *)
  | Fallen of int  (** The word at this place starts a line at the left edge. *)

type written = { kind : kind; margins : int option list;  (** The new line before each word but the first. *) flaw : flaw option }

let words_of kind ~at =
  let name word = Printf.sprintf "%s%d" word at in
  let parameter = name "p" in
  match kind with
  | Custom -> { before = [ "type"; name "T"; parameter ]; needed = [ "="; name "A" ]; rest = [ parameter; "|"; name "B"; "Int" ] }
  | Alias -> { before = [ "type"; "alias"; name "T"; parameter ]; needed = [ "="; "List" ]; rest = [ parameter ] }
  | Outward -> { before = [ "port"; name "send" ]; needed = [ ":"; "Int" ]; rest = [ "->"; "Cmd"; "msg" ] }
  | Number -> { before = [ name "value"; parameter ]; needed = [ "="; parameter ]; rest = [ "+"; "1" ] }
  | Identity -> { before = [ name "value"; parameter ]; needed = [ "="; parameter ]; rest = [] }
  | Absent -> { before = [ name "value" ]; needed = [ "="; "Nothing" ]; rest = [] }

let written_gen =
  let open Gen in
  let* kind = oneof_list all_of_kind in
  let { before; needed; rest } = words_of kind ~at:0 in
  let needed = List.length (before @ needed) in
  let count = needed + List.length rest in
  let* margins = list_size (return (count - 1)) (option ~ratio:0.4 (int_range 1 9)) in
  let+ flaw =
    oneof_weighted
      [
        (8, return None);
        (1, map (fun place -> Some (Cut place)) (int_range 1 (needed - 1)));
        (1, map (fun place -> Some (Fallen place)) (int_range 1 (count - 1)));
      ]
  in
  { kind; margins; flaw }

let written_lines ~at { kind; margins; flaw } =
  let { before; needed; rest } = words_of kind ~at in
  let shown place margin word =
    match (flaw, margin) with
    | Some (Fallen fallen), _ when Int.equal fallen place -> "\n" ^ word
    | _, Some margin -> "\n" ^ pad margin ^ word
    | _, None -> " " ^ word
  in
  let shown = List.mapi (fun place (margin, word) -> if Int.equal place 0 then word else shown place margin word)
      (List.combine (None :: margins) (before @ needed @ rest))
  in
  let kept = match flaw with Some (Cut count) -> List.take count shown | Some (Fallen _) | None -> shown in
  String.split_on_char '\n' (String.concat "" kept)

let written_source parts =
  let outward { kind; _ } = match kind with Outward -> true | Custom | Alias | Number | Identity | Absent -> false in
  let head = if List.exists outward parts then "port module" else "module" in
  String.concat "\n"
    ([ head ^ " Answers exposing (answers)"; "" ]
    @ List.concat (List.mapi (fun at part -> written_lines ~at part) parts)
    @ [ "answers : Int -> String"; "answers _ ="; "    \"done\""; "" ])

(** Where the first flaw of the declarations shows. *)
type blame =
  | Starts_at of int  (** The declaration that starts at this line never got a body. *)
  | After of int  (** Some line below the start of the declaration. *)

let blame parts =
  let rec first line = function
    | [] -> None
    | (at, ({ kind; flaw; _ } as part)) :: rest ->
        let { before; _ } = words_of kind ~at in
        let blame flaw =
          let bare = match flaw with Cut kept | Fallen kept -> kept <= List.length before in
          if bare then Starts_at line else After line
        in
        Option.fold flaw
          ~none:(fun () -> first (line + List.length (written_lines ~at part)) rest)
          ~some:(fun flaw () -> Some (blame flaw))
          ()
  in
  first 3 (List.mapi (fun at part -> (at, part)) parts)

let parts_gen = Gen.list_size (Gen.int_range 1 5) written_gen

let law_declaration_ends_where_it_may =
  Test.make ~count:2000 ~name:"a declaration without its body never takes the next one" ~print:written_source parts_gen
    (fun parts ->
      match (blame parts, Parse.Main.parse ~file:"Answers.elm" (written_source parts)) with
      | None, Ok _ -> true
      | Some (Starts_at line), Error error -> Int.equal line error.region.start.line
      | Some (After line), Error error -> error.region.start.line >= line
      | None, Error error -> Test.fail_report (Reporting.Error.show error)
      | Some _, Ok _ -> Test.fail_report "it parsed")

let law_declarations_compile ~name by =
  Test.make ~count:(Sample.setting "DARTEA_LAYOUT_LAWS" ~default:20) ~name ~print:written_source parts_gen (fun parts ->
      match (blame parts, (by [ ("Answers.elm", written_source parts) ] : Dartea_test_elm_laws.verdict)) with
      | Some _, Refused _ -> true
      | Some _, (Printed _ | Set_apart) -> Test.fail_report "it was not refused"
      | None, verdict -> Dartea_test_elm_laws.prints "done" verdict)

let suite =
  QCheck_ounit.to_ounit2_test_list
    [
      law_parses;
      law_balanced;
      law_blank_lines;
      law_comment_lines_ignored;
      law_block_comments_ignored;
      law_style_irrelevant;
      law_only_inserts_brackets;
      law_layout_idempotent;
      law_uniform_shift;
      law_erases_to_raw_tokens;
      law_emission_is_debt_change;
      law_a_line_keeps_what_it_is_inside;
      law_state_is_a_resumption_point;
      law_nests_keep_their_lines;
      law_declaration_ends_where_it_may;
    ]
  @ Sample.seeded
      (law_nests_answer ~name:"nested lets and cases answer wherever their in and + may stand" Dartea_test_elm_laws.by_dartea
      :: law_declarations_compile ~name:"declarations compile when each is whole" Dartea_test_elm_laws.by_dartea
      :: Dartea_test_elm_laws.in_elm (fun by ->
             [
               law_nests_answer ~name:"Elm refuses the same places for in and +" by;
               law_declarations_compile ~name:"Elm refuses the same declarations" by;
             ]))
