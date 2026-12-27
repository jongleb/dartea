open QCheck2

type typ =
  | Int
  | Bool
  | Text
  | Shape
  | Point
  | List of typ
  | Maybe of typ
  | Pair of typ * typ

type field = X | Y
type order = Less | Greater | At_most | At_least
type arithmetic = Plus | Minus | Times

type pattern =
  | Anything
  | Name of string
  | Number_is of int
  | Truth_is of bool
  | Text_is of string
  | Tuple_of of pattern * pattern
  | Nothing_there
  | Just_of of pattern
  | Empty
  | Cons_of of pattern * pattern
  | Made_by of string * pattern list
  | Alias of pattern * string

type expr =
  | Number of int
  | Truth of bool
  | Word of string
  | Variable of string
  | Arithmetic of arithmetic * expr * expr
  | Append of expr * expr
  | Order of order * expr * expr
  | Same of expr * expr
  | Both of expr * expr
  | Either of expr * expr
  | Not of expr
  | If of expr * expr * expr
  | Let of string * expr * expr
  | Local of { name : string; parameters : string list; body : expr; rest : expr }
  | Case of expr * (pattern * expr) list
  | Items of expr list
  | Cons of expr * expr
  | Nothing
  | Just of expr
  | Tuple of expr * expr
  | Made of string * expr list
  | At of expr * expr
  | Field of expr * field
  | Update of string * field * expr
  | Call of string * expr list
  | Immediate of string list * expr * expr list
  | Map of string * expr * expr
  | Map_partial of string * expr list * expr
  | Filter of string * expr * expr
  | Fold of { item : string; total : string; body : expr; start : expr; items : expr }
  | Loop of { name : string; count : string; total : string; body : expr; times : int; start : expr }

type func = { name : string; parameters : (string * typ) list; result : typ; body : expr }
type program = { functions : func list; answers : (typ * expr) list }

type value =
  | V_int of float
  | V_bool of bool
  | V_text of string
  | V_list of value list
  | V_maybe of value option
  | V_pair of value * value
  | V_shape of string * value list
  | V_point of value * value

let shapes = [ ("Dot", []); ("Circle", [ Int ]); ("Box", [ Int; Text ]); ("Wrap", [ Maybe Int ]) ]

let rec gen_typ depth =
  let base = Gen.oneof_list [ Int; Int; Bool; Text; Shape; Point ] in
  if depth <= 0 then base
  else
    Gen.oneof_weighted
      [
        (4, base);
        (1, Gen.map (fun item -> List item) (gen_typ (depth - 1)));
        (1, Gen.map (fun item -> Maybe item) (gen_typ (depth - 1)));
        (1, Gen.map2 (fun one other -> Pair (one, other)) (gen_typ (depth - 1)) (gen_typ (depth - 1)));
      ]

let rec gen_comparable depth =
  let base = Gen.oneof_list [ Int; Text ] in
  if depth <= 0 then base
  else
    Gen.oneof
      [
        base;
        Gen.map (fun item -> List item) (gen_comparable (depth - 1));
        Gen.map2
          (fun one other -> Pair (one, other))
          (gen_comparable (depth - 1))
          (gen_comparable (depth - 1));
      ]

let gen_word =
  Gen.map (String.concat "")
    (Gen.list_size (Gen.int_range 0 2)
       (Gen.oneof_list [ "a"; "b"; "c"; "\""; "\\"; "\n"; "\t"; "'"; "`"; "${"; "//"; "é"; "😀" ]))

let elm_word word =
  let escaped letter =
    match letter with
    | '"' -> "\\\""
    | '\\' -> "\\\\"
    | '\n' -> "\\n"
    | '\t' -> "\\t"
    | _ -> String.make 1 letter
  in
  "\"" ^ String.concat "" (List.map escaped (List.of_seq (String.to_seq word))) ^ "\""

let gen_small = Gen.int_range 0 4
let taken = "_"
let fresh scope = Printf.sprintf "v%d" (List.length scope)

let rec gen_irrefutable scope typ =
  let named = Gen.return (Name (fresh scope), (fresh scope, typ) :: scope) in
  match typ with
  | Pair (one, other) ->
      Gen.oneof
        [
          named;
          Gen.bind (gen_irrefutable scope one) (fun (first, scope) ->
              Gen.map
                (fun (second, scope) -> (Tuple_of (first, second), scope))
                (gen_irrefutable scope other));
        ]
  | Int | Bool | Text | Shape | Point | List _ | Maybe _ ->
      Gen.oneof [ named; Gen.return (Anything, scope) ]

let gen_arguments gen_one scope typs =
  List.fold_left
    (fun built typ ->
      Gen.bind built (fun (patterns, scope) ->
          Gen.map (fun (pattern, scope) -> (patterns @ [ pattern ], scope)) (gen_one scope typ)))
    (Gen.return ([], scope))
    typs

let rec gen_probe scope typ =
  let pattern =
    match typ with
    | Int -> Gen.map (fun number -> (Number_is number, scope)) gen_small
    | Bool -> Gen.map (fun truth -> (Truth_is truth, scope)) Gen.bool
    | Text -> Gen.map (fun word -> (Text_is word, scope)) gen_word
    | Shape ->
        Gen.bind (Gen.oneof_list shapes) (fun (name, typs) ->
            Gen.map
              (fun (patterns, scope) -> (Made_by (name, patterns), scope))
              (gen_arguments
                 (fun scope typ -> Gen.oneof [ gen_probe scope typ; gen_irrefutable scope typ ])
                 scope typs))
    | Point -> gen_irrefutable scope typ
    | Maybe item ->
        Gen.oneof
          [
            Gen.return (Nothing_there, scope);
            Gen.map (fun (inside, scope) -> (Just_of inside, scope)) (gen_probe scope item);
          ]
    | List item ->
        Gen.oneof
          [
            Gen.return (Empty, scope);
            Gen.bind (gen_probe scope item) (fun (head, scope) ->
                Gen.map
                  (fun (tail, scope) -> (Cons_of (head, tail), scope))
                  (Gen.oneof [ gen_probe scope typ; gen_irrefutable scope typ ]));
          ]
    | Pair (one, other) ->
        Gen.bind (gen_probe scope one) (fun (first, scope) ->
            Gen.map
              (fun (second, scope) -> (Tuple_of (first, second), scope))
              (gen_probe scope other))
  in
  Gen.oneof_weighted
    [
      (4, pattern);
      ( 1,
        Gen.map
          (fun (pattern, scope) ->
            match pattern with
            | Anything | Name _ | Alias _ -> (pattern, scope)
            | Number_is _ | Truth_is _ | Text_is _ | Tuple_of _ | Nothing_there | Just_of _
            | Empty | Cons_of _ | Made_by _ ->
                (Alias (pattern, fresh scope), (fresh scope, typ) :: scope))
          pattern );
    ]

let rec refutable pattern =
  match pattern with
  | Anything | Name _ -> false
  | Tuple_of (one, other) -> refutable one || refutable other
  | Alias (inside, _) -> refutable inside
  | Number_is _ | Truth_is _ | Text_is _ | Nothing_there | Just_of _ | Empty | Cons_of _
  | Made_by _ ->
      true

let rec gen_expr ~functions scope typ size : expr Gen.t =
  let self scope typ size = Gen.delay (fun () -> gen_expr ~functions scope typ size) in
  let half = size / 2 in
  let variables =
    List.filter_map
      (fun (name, found) ->
        if found = typ && not (String.equal name taken) then Some (Gen.return (Variable name)) else None)
      scope
  in
  let literal =
    match typ with
    | Int -> Gen.map (fun number -> Number number) gen_small
    | Bool -> Gen.map (fun truth -> Truth truth) Gen.bool
    | Text -> Gen.map (fun word -> Word word) gen_word
    | Shape ->
        Gen.bind (Gen.oneof_list shapes) (fun (name, typs) ->
            Gen.map
              (fun arguments -> Made (name, arguments))
              (Gen.flatten_list (List.map (fun typ -> self scope typ half) typs)))
    | Point -> Gen.map2 (fun x y -> At (x, y)) (self scope Int half) (self scope Int half)
    | List item ->
        Gen.map (fun items -> Items items)
          (Gen.list_size (Gen.int_range 0 3) (self scope item (size / 3)))
    | Maybe item ->
        Gen.oneof [ Gen.return Nothing; Gen.map (fun inside -> Just inside) (self scope item half) ]
    | Pair (one, other) ->
        Gen.map2 (fun one other -> Tuple (one, other)) (self scope one half) (self scope other half)
  in
  let leaf = Gen.oneof (literal :: (variables @ variables)) in
  if size <= 0 then leaf
  else
    let under names = List.fold_left (fun scope (name, typ) -> (name, typ) :: scope) scope names in
    let one = fresh scope in
    let two = fresh ((one, Int) :: scope) in
    let own =
      match typ with
      | Int ->
          [
            Gen.map3
              (fun operator left right -> Arithmetic (operator, left, right))
              (Gen.oneof_list [ Plus; Minus; Times ])
              (self scope Int half) (self scope Int half);
            Gen.map2
              (fun point field -> Field (point, field))
              (self scope Point half) (Gen.oneof_list [ X; Y ]);
          ]
      | Bool ->
          [
            Gen.bind (gen_comparable 1) (fun typ ->
                Gen.map3
                  (fun order left right -> Order (order, left, right))
                  (Gen.oneof_list [ Less; Greater; At_most; At_least ])
                  (self scope typ half) (self scope typ half));
            Gen.bind (gen_typ 1) (fun typ ->
                Gen.map2 (fun left right -> Same (left, right)) (self scope typ half) (self scope typ half));
            Gen.map2 (fun left right -> Both (left, right)) (self scope Bool half) (self scope Bool half);
            Gen.map2 (fun left right -> Either (left, right)) (self scope Bool half) (self scope Bool half);
            Gen.map (fun inside -> Not inside) (self scope Bool half);
          ]
      | Text -> [ Gen.map2 (fun left right -> Append (left, right)) (self scope Text half) (self scope Text half) ]
      | List item ->
          [
            Gen.map2 (fun head tail -> Cons (head, tail)) (self scope item half) (self scope typ half);
            Gen.map2 (fun left right -> Append (left, right)) (self scope typ half) (self scope typ half);
            Gen.bind (gen_typ 1) (fun from ->
                Gen.map2
                  (fun body items -> Map (one, body, items))
                  (self (under [ (one, from) ]) item half)
                  (self scope (List from) half));
            Gen.map2
              (fun body items -> Filter (one, body, items))
              (self (under [ (one, item) ]) Bool half)
              (self scope typ half);
          ]
          @ List.filter_map
              (fun { name; parameters; result; body = _ } ->
                match List.rev parameters with
                | (_, last) :: earlier when result = item ->
                    Some
                      (Gen.map2
                         (fun arguments items -> Map_partial (name, arguments, items))
                         (Gen.flatten_list
                            (List.map (fun (_, typ) -> self scope typ (size / 3)) (List.rev earlier)))
                         (self scope (List last) half))
                | _ :: _ | [] -> None)
              functions
      | Point ->
          List.filter_map
            (fun (name, found) ->
              if found = Point && not (String.equal name taken) then
                Some
                  (Gen.map2
                     (fun field value -> Update (name, field, value))
                     (Gen.oneof_list [ X; Y ]) (self scope Int half))
              else None)
            scope
      | Shape | Maybe _ | Pair _ -> []
    in
    let calls =
      List.filter_map
        (fun { name; parameters; result; body = _ } ->
          if result = typ then
            Some
              (Gen.map
                 (fun arguments -> Call (name, arguments))
                 (Gen.flatten_list (List.map (fun (_, typ) -> self scope typ half) parameters)))
          else None)
        functions
    in
    let branches scrutinee =
      let branch (pattern, scope) = Gen.map (fun body -> (pattern, body)) (self scope typ half) in
      let whole = Gen.bind (gen_irrefutable scope scrutinee) branch in
      let probe =
        Gen.bind (gen_probe scope scrutinee) (fun (pattern, inner) ->
            if refutable pattern then
              Gen.map2 (fun first rest -> [ first; rest ])
                (branch (pattern, inner))
                (Gen.map (fun body -> (Anything, body)) (self scope typ half))
            else Gen.map (fun only -> [ only ]) (branch (pattern, inner)))
      in
      let made name typs =
        Gen.bind
          (gen_arguments gen_irrefutable scope typs)
          (fun (patterns, inner) -> branch (Made_by (name, patterns), inner))
      in
      let split =
        match scrutinee with
        | Bool -> Gen.flatten_list [ branch (Truth_is true, scope); branch (Truth_is false, scope) ]
        | Shape -> Gen.flatten_list (List.map (fun (name, typs) -> made name typs) shapes)
        | Maybe item ->
            Gen.flatten_list
              [
                Gen.bind (gen_irrefutable scope item) (fun (inside, inner) ->
                    branch (Just_of inside, inner));
                branch (Nothing_there, scope);
              ]
        | List item ->
            Gen.flatten_list
              [
                branch (Empty, scope);
                Gen.bind (gen_irrefutable scope item) (fun (head, inner) ->
                    Gen.bind (gen_irrefutable inner scrutinee) (fun (tail, inner) ->
                        branch (Cons_of (head, tail), inner)));
              ]
        | Int | Text | Point | Pair _ -> Gen.map (fun only -> [ only ]) whole
      in
      Gen.oneof [ probe; split ]
    in
    let shared =
      [
        Gen.map3
          (fun test yes no -> If (test, yes, no))
          (self scope Bool half) (self scope typ half) (self scope typ half);
        Gen.bind (gen_typ 1) (fun bound ->
            Gen.map2
              (fun value rest -> Let (one, value, rest))
              (self (under [ (taken, bound) ]) bound half)
              (self (under [ (one, bound) ]) typ half));
        Gen.bind (gen_typ 1) (fun scrutinee ->
            Gen.map2 (fun value branches -> Case (value, branches)) (self scope scrutinee half)
              (branches scrutinee));
        Gen.bind (gen_typ 1) (fun parameter ->
            Gen.map2
              (fun body arguments -> Immediate ([ one; two ], body, arguments))
              (self (under [ (one, parameter); (two, Int) ]) typ half)
              (Gen.flatten_list [ self scope parameter half; self scope Int half ]));
        Gen.bind (Gen.pair (gen_typ 1) (gen_typ 0)) (fun (parameter, result) ->
            let name = "f" ^ one in
            let local = { name; parameters = [ (one, parameter); (two, Int) ]; result; body = Nothing } in
            Gen.map2
              (fun body rest -> Local { name; parameters = [ one; two ]; body; rest })
              (self (under [ (one, parameter); (two, Int) ]) result half)
              (Gen.delay (fun () ->
                   gen_expr ~functions:(local :: functions) (under [ (one ^ "_", Bool) ]) typ half)
              |> Gen.map (fun rest -> Let (one ^ "_", Truth true, rest))));
        Gen.bind (gen_typ 0) (fun item ->
            Gen.map3
              (fun body start items -> Fold { item = one; total = two; body; start; items })
              (self (under [ (one, item); (two, typ) ]) typ half)
              (self scope typ half)
              (self scope (List item) half));
        Gen.map3
          (fun body times start ->
            Loop { name = "go" ^ one; count = one; total = two; body; times; start })
          (self (under [ (one, Int); (two, typ) ]) typ half)
          gen_small
          (self (under [ (taken, typ) ]) typ half);
      ]
    in
    Gen.oneof_weighted
      ((2, leaf) :: List.map (fun gen -> (2, gen)) (own @ calls) @ List.map (fun gen -> (1, gen)) shared)

let gen_program =
  let gen_function functions index =
    Gen.bind
      (Gen.pair (Gen.list_size (Gen.int_range 1 3) (gen_typ 1)) (gen_typ 1))
      (fun (typs, result) ->
        let parameters = List.mapi (fun at typ -> (Printf.sprintf "v%d" at, typ)) typs in
        Gen.map
          (fun body -> { name = Printf.sprintf "f%d" index; parameters; result; body })
          (gen_expr ~functions (List.rev parameters) result 30))
  in
  Gen.bind
    (List.fold_left
       (fun built index ->
         Gen.bind built (fun functions ->
             Gen.map (fun made -> made :: functions) (gen_function functions index)))
       (Gen.return []) [ 0; 1; 2; 3 ])
    (fun functions ->
      Gen.map
        (fun answers -> { functions = List.rev functions; answers })
        (Gen.list_size (Gen.int_range 1 6)
           (Gen.bind (gen_typ 2) (fun typ ->
                Gen.map (fun expr -> (typ, expr)) (gen_expr ~functions [ ("model", Int) ] typ 45)))))

let rec elm_typ typ =
  match typ with
  | Int -> "Int"
  | Bool -> "Bool"
  | Text -> "String"
  | Shape -> "Shape"
  | Point -> "Point"
  | List item -> Printf.sprintf "(List %s)" (elm_typ item)
  | Maybe item -> Printf.sprintf "(Maybe %s)" (elm_typ item)
  | Pair (one, other) -> Printf.sprintf "( %s, %s )" (elm_typ one) (elm_typ other)

let elm_field field = match field with X -> "x" | Y -> "y"

let rec elm_pattern pattern =
  match pattern with
  | Anything -> "_"
  | Name name -> name
  | Number_is number -> string_of_int number
  | Truth_is truth -> if truth then "True" else "False"
  | Text_is word -> elm_word word
  | Tuple_of (one, other) -> Printf.sprintf "( %s, %s )" (elm_pattern one) (elm_pattern other)
  | Nothing_there -> "Nothing"
  | Just_of inside -> Printf.sprintf "(Just %s)" (elm_pattern inside)
  | Empty -> "[]"
  | Cons_of (head, tail) -> Printf.sprintf "(%s :: %s)" (elm_pattern head) (elm_pattern tail)
  | Made_by (name, arguments) ->
      Printf.sprintf "(%s)" (String.concat " " (name :: List.map elm_pattern arguments))
  | Alias (inside, name) -> Printf.sprintf "(%s as %s)" (elm_pattern inside) name

let rec elm indent expr =
  let self = elm (indent + 4) in
  let line = "\n" ^ String.make (indent + 4) ' ' in
  let short = "\n" ^ String.make (indent + 2) ' ' in
  let all exprs = String.concat " " (List.map self exprs) in
  match expr with
  | Number number -> string_of_int number
  | Truth truth -> if truth then "True" else "False"
  | Word word -> elm_word word
  | Variable name -> name
  | Arithmetic (Plus, one, other) -> Printf.sprintf "(%s + %s)" (self one) (self other)
  | Arithmetic (Minus, one, other) -> Printf.sprintf "(%s - %s)" (self one) (self other)
  | Arithmetic (Times, one, other) -> Printf.sprintf "(modBy 997 (%s * %s))" (self one) (self other)
  | Append (one, other) -> Printf.sprintf "(%s ++ %s)" (self one) (self other)
  | Order (order, one, other) ->
      let sign = match order with Less -> "<" | Greater -> ">" | At_most -> "<=" | At_least -> ">=" in
      Printf.sprintf "(%s %s %s)" (self one) sign (self other)
  | Same (one, other) -> Printf.sprintf "(%s == %s)" (self one) (self other)
  | Both (one, other) -> Printf.sprintf "(%s && %s)" (self one) (self other)
  | Either (one, other) -> Printf.sprintf "(%s || %s)" (self one) (self other)
  | Not inside -> Printf.sprintf "(not %s)" (self inside)
  | If (test, yes, no) -> Printf.sprintf "(if %s then %s else %s)" (self test) (self yes) (self no)
  | Let (name, value, rest) ->
      Printf.sprintf "(%slet%s%s = %s%sin%s%s)" short line name (self value) short short (self rest)
  | Local { name; parameters; body; rest } ->
      Printf.sprintf "(%slet%s%s = %s%sin%s%s)" short line
        (String.concat " " (name :: parameters))
        (self body) short short (self rest)
  | Case (value, branches) ->
      Printf.sprintf "(case %s of%s)" (self value)
        (String.concat ""
           (List.map
              (fun (pattern, body) -> line ^ elm_pattern pattern ^ " -> " ^ self body)
              branches))
  | Items items -> Printf.sprintf "[ %s ]" (String.concat ", " (List.map self items))
  | Cons (head, tail) -> Printf.sprintf "(%s :: %s)" (self head) (self tail)
  | Nothing -> "Nothing"
  | Just inside -> Printf.sprintf "(Just %s)" (self inside)
  | Tuple (one, other) -> Printf.sprintf "( %s, %s )" (self one) (self other)
  | Made (name, []) -> name
  | Made (name, arguments) | Call (name, arguments) -> Printf.sprintf "(%s %s)" name (all arguments)
  | At (x, y) -> Printf.sprintf "{ x = %s, y = %s }" (self x) (self y)
  | Field (point, field) -> Printf.sprintf "(%s).%s" (self point) (elm_field field)
  | Update (name, field, value) ->
      Printf.sprintf "{ %s | %s = %s }" name (elm_field field) (self value)
  | Immediate (parameters, body, arguments) ->
      Printf.sprintf "((\\%s -> %s) %s)" (String.concat " " parameters) (self body) (all arguments)
  | Map (name, body, items) -> Printf.sprintf "(List.map (\\%s -> %s) %s)" name (self body) (self items)
  | Map_partial (name, arguments, items) ->
      Printf.sprintf "(List.map (%s) %s)" (String.concat " " (name :: List.map self arguments)) (self items)
  | Filter (name, body, items) ->
      Printf.sprintf "(List.filter (\\%s -> %s) %s)" name (self body) (self items)
  | Fold { item; total; body; start; items } ->
      Printf.sprintf "(List.foldl (\\%s %s -> %s) %s %s)" item total (self body) (self start) (self items)
  | Loop { name; count; total; body; times; start } ->
      Printf.sprintf
        "(%slet%s%s %s %s = if %s <= 0 then %s else %s (%s - 1) %s%sin%s%s %d %s)"
        short line name count total count total name count (self body) short short name times (self start)

let rec elm_shown depth typ value =
  let held = Printf.sprintf "s%d" depth in
  let inside typ = elm_shown (depth + 1) typ in
  match typ with
  | Int -> Printf.sprintf "String.fromInt %s" value
  | Bool -> Printf.sprintf "(if %s then \"T\" else \"F\")" value
  | Text -> Printf.sprintf "(\"<\" ++ %s ++ \">\")" value
  | Shape -> Printf.sprintf "showShape %s" value
  | Point -> Printf.sprintf "showPoint %s" value
  | List item ->
      Printf.sprintf "(\"[\" ++ String.join \",\" (List.map (\\%s -> %s) %s) ++ \"]\")" held
        (inside item held) value
  | Maybe item ->
      Printf.sprintf "Maybe.withDefault \"-\" (Maybe.map (\\%s -> \"+\" ++ %s) %s)" held
        (inside item held) value
  | Pair (one, other) ->
      Printf.sprintf "((\\%s -> \"(\" ++ %s ++ \";\" ++ %s ++ \")\") %s)" held
        (inside one (Printf.sprintf "(Tuple.first %s)" held))
        (inside other (Printf.sprintf "(Tuple.second %s)" held))
        value

type layout = One_module | Three_modules | Without_annotations

let shapes_source =
  {|type Shape
    = Dot
    | Circle Int
    | Box Int String
    | Wrap (Maybe Int)


type alias Point =
    { x : Int, y : Int }


showShape : Shape -> String
showShape shape =
    case shape of
        Dot ->
            "dot"

        Circle size ->
            "circle" ++ String.fromInt size

        Box size name ->
            "box" ++ String.fromInt size ++ name

        Wrap (Just size) ->
            "wrap" ++ String.fromInt size

        Wrap Nothing ->
            "bare"


showPoint : Point -> String
showPoint point =
    String.fromInt point.x ++ "@" ++ String.fromInt point.y
|}

let functions_source layout functions =
  String.concat "\n\n"
    (List.map
       (fun { name; parameters; result; body } ->
         let annotation =
           match layout with
           | Without_annotations -> ""
           | One_module | Three_modules ->
               Printf.sprintf "%s : %s\n" name
                 (String.concat " -> "
                    (List.map (fun (_, typ) -> elm_typ typ) parameters @ [ elm_typ result ]))
         in
         Printf.sprintf "%s%s =\n    %s\n" annotation
           (String.concat " " (name :: List.map fst parameters))
           (elm 4 body))
       functions)

let sources layout { functions; answers } =
  let main ~imports ~above =
    Printf.sprintf
      {|module Main exposing (main)

import Browser
import Html exposing (Html, button, div, p, text)
import Html.Events exposing (onClick)
%s

%s

view : Int -> Html ()
view model =
    div []
        [ button [ onClick () ] []
%s
        ]


main : Program () Int ()
main =
    Browser.sandbox { init = 0, update = \_ model -> model + 1, view = view }
|}
      imports above
      (String.concat "\n"
         (List.map
            (fun (typ, answer) ->
              Printf.sprintf "        , p [] [ text (%s) ]" (elm_shown 0 typ (elm 12 answer)))
            answers))
  in
  match layout with
  | One_module | Without_annotations ->
      [ ("Main.elm", main ~imports:"" ~above:(shapes_source ^ "\n\n" ^ functions_source layout functions)) ]
  | Three_modules ->
      let far, near = List.partition (fun { name; _ } -> name = "f0" || name = "f1") functions in
      [
        ("Shapes.elm", "module Shapes exposing (..)\n\n\n" ^ shapes_source);
        ( "Far.elm",
          "module Far exposing (..)\n\nimport Shapes exposing (..)\n\n\n" ^ functions_source layout far );
        ( "Main.elm",
          main ~imports:"import Far exposing (..)\nimport Shapes exposing (..)\n"
            ~above:(functions_source layout near) );
      ]

type closure = value list -> value

exception Too_long

let rec bound pattern value scope =
  match (pattern, value) with
  | Anything, _ -> Some scope
  | Name name, _ -> Some ((name, value) :: scope)
  | Alias (inside, name), _ -> bound inside value ((name, value) :: scope)
  | Number_is wanted, V_int found -> if Float.of_int wanted = found then Some scope else None
  | Truth_is wanted, V_bool found -> if wanted = found then Some scope else None
  | Text_is wanted, V_text found -> if String.equal wanted found then Some scope else None
  | Tuple_of (one, other), V_pair (first, second) ->
      Option.bind (bound one first scope) (bound other second)
  | Nothing_there, V_maybe None | Empty, V_list [] -> Some scope
  | Just_of inside, V_maybe (Some held) -> bound inside held scope
  | Cons_of (head, tail), V_list (first :: rest) ->
      Option.bind (bound head first scope) (bound tail (V_list rest))
  | Made_by (name, patterns), V_shape (found, values) when String.equal name found ->
      List.fold_left2
        (fun scope pattern value -> Option.bind scope (bound pattern value))
        (Some scope) patterns values
  | ( ( Number_is _ | Truth_is _ | Text_is _ | Tuple_of _ | Nothing_there | Just_of _ | Empty
      | Cons_of _ | Made_by _ ),
      _ ) ->
      None

let rec run ~budget (functions : (string * closure) list) scope expr =
  let spend steps =
    budget := !budget - steps;
    if !budget < 0 then raise Too_long
  in
  spend 1;
  let run = run ~budget in
  let self = run functions scope in
  let number expr = match self expr with V_int number -> number | _ -> assert false in
  let truth expr = match self expr with V_bool truth -> truth | _ -> assert false in
  let items expr = match self expr with V_list items -> items | _ -> assert false in
  let under names values = List.fold_left2 (fun scope name value -> (name, value) :: scope) scope names values in
  match expr with
  | Number number -> V_int (Float.of_int number)
  | Truth truth -> V_bool truth
  | Word word -> V_text word
  | Variable name -> List.assoc name scope
  | Arithmetic (Plus, one, other) -> V_int (number one +. number other)
  | Arithmetic (Minus, one, other) -> V_int (number one -. number other)
  | Arithmetic (Times, one, other) ->
      let left = Float.rem (number one *. number other) 997. in
      V_int (if left < 0. then left +. 997. else left)
  | Append (one, other) -> begin
      match (self one, self other) with
      | V_text one, V_text other ->
          spend (String.length one + String.length other);
          V_text (one ^ other)
      | V_list one, V_list other ->
          spend (List.length one + List.length other);
          V_list (one @ other)
      | _ -> assert false
    end
  | Order (order, one, other) ->
      let sign = compare (self one) (self other) in
      V_bool
        (match order with Less -> sign < 0 | Greater -> sign > 0 | At_most -> sign <= 0 | At_least -> sign >= 0)
  | Same (one, other) -> V_bool (self one = self other)
  | Both (one, other) -> V_bool (truth one && truth other)
  | Either (one, other) -> V_bool (truth one || truth other)
  | Not inside -> V_bool (not (truth inside))
  | If (test, yes, no) -> self (if truth test then yes else no)
  | Let (name, value, rest) -> run functions ((name, self value) :: scope) rest
  | Local { name; parameters; body; rest } ->
      run ((name, fun values -> run functions (under parameters values) body) :: functions) scope rest
  | Case (value, branches) ->
      let value = self value in
      let scope, body =
        Option.get
          (List.find_map
             (fun (pattern, body) -> Option.map (fun scope -> (scope, body)) (bound pattern value scope))
             branches)
      in
      run functions scope body
  | Items found -> V_list (List.map self found)
  | Cons (head, tail) -> V_list (self head :: items tail)
  | Nothing -> V_maybe None
  | Just inside -> V_maybe (Some (self inside))
  | Tuple (one, other) -> V_pair (self one, self other)
  | Made (name, arguments) -> V_shape (name, List.map self arguments)
  | At (x, y) -> V_point (self x, self y)
  | Field (point, field) -> begin
      match (self point, field) with
      | V_point (x, _), X -> x
      | V_point (_, y), Y -> y
      | _ -> assert false
    end
  | Update (name, field, value) -> begin
      match (List.assoc name scope, field) with
      | V_point (_, y), X -> V_point (self value, y)
      | V_point (x, _), Y -> V_point (x, self value)
      | _ -> assert false
    end
  | Call (name, arguments) -> (List.assoc name functions) (List.map self arguments)
  | Immediate (parameters, body, arguments) ->
      run functions (under parameters (List.map self arguments)) body
  | Map (name, body, found) ->
      V_list (List.map (fun value -> run functions ((name, value) :: scope) body) (items found))
  | Map_partial (name, arguments, found) ->
      let arguments = List.map self arguments in
      V_list (List.map (fun value -> (List.assoc name functions) (arguments @ [ value ])) (items found))
  | Filter (name, body, found) ->
      V_list
        (List.filter (fun value -> run functions ((name, value) :: scope) body = V_bool true) (items found))
  | Fold { item; total; body; start; items = found } ->
      List.fold_left
        (fun so_far value -> run functions ((total, so_far) :: (item, value) :: scope) body)
        (self start) (items found)
  | Loop { name = _; count; total; body; times; start } ->
      let rec go left so_far =
        if left <= 0 then so_far
        else
          go (left - 1)
            (run functions ((total, so_far) :: (count, V_int (Float.of_int left)) :: scope) body)
      in
      go times (self start)

let rec shown value =
  match value with
  | V_int number -> Printf.sprintf "%.0f" (number +. 0.)
  | V_bool truth -> if truth then "T" else "F"
  | V_text text -> "<" ^ text ^ ">"
  | V_list items -> "[" ^ String.concat "," (List.map shown items) ^ "]"
  | V_maybe held -> Option.fold ~none:"-" ~some:(fun value -> "+" ^ shown value) held
  | V_pair (one, other) -> "(" ^ shown one ^ ";" ^ shown other ^ ")"
  | V_point (x, y) -> shown x ^ "@" ^ shown y
  | V_shape ("Dot", _) -> "dot"
  | V_shape ("Circle", [ size ]) -> "circle" ^ shown size
  | V_shape ("Box", [ size; V_text name ]) -> "box" ^ shown size ^ name
  | V_shape ("Wrap", [ V_maybe held ]) -> Option.fold ~none:"bare" ~some:(fun size -> "wrap" ^ shown size) held
  | V_shape _ -> assert false

let expected { functions; answers } =
  let run = run ~budget:(ref 20000) in
  let functions =
    List.fold_left
      (fun functions { name; parameters; body; result = _ } ->
        ( name,
          fun values ->
            run functions (List.combine (List.map fst parameters) values) body )
        :: functions)
      [] functions
  in
  String.concat "\n"
    (List.map
       (fun model ->
         String.concat "|"
           (List.map (fun (_, answer) -> shown (run functions [ ("model", V_int model) ] answer)) answers))
       [ 0.; 1.; 2. ])

let stub =
  Sample.dom
  ^ {|const host = await mounted();
const page = () => tagged(host, "p").map(shown).join("|");
const pages = [page()];
for (const _ of [1, 2]) {
  fired(found(host, "button"), "click");
  await new Promise((settle) => setTimeout(settle));
  pages.push(page());
}
console.log(pages.join("\n"));
|}

let compiled files =
  Dartea.Compiler.compile_modules ~entry:(Some "Main")
    (Project.Sources.of_list (List.map (fun (path, content) -> Node_runner.source path content) files))

let count =
  Option.fold ~none:60 ~some:int_of_string (Sys.getenv_opt "DARTEA_PROGRAM_LAWS")

let shown_files files =
  String.concat "\n" (List.map (fun (path, content) -> "-- " ^ path ^ "\n" ^ content) files)

let law ~layout name =
  Test.make ~name ~count
    ~print:(fun program -> shown_files (sources layout program))
    gen_program
    (fun program ->
      let wanted = try String.trim (expected program) with Too_long -> assume_fail () in
      let outcome = compiled (sources layout program) in
      match outcome.errors with
      | error :: _ ->
          Test.fail_reportf "refused: %s"
            (Reporting.Report.to_string ~colours:false
               (Reporting.Sources.report (Reporting.Sources.of_list outcome.sources) error))
      | [] ->
          let actual = Dartea_test_delivery.printed ~outcome ~stub in
          if String.equal wanted actual then true
          else Test.fail_reportf "expected:\n%s\nbut got:\n%s" wanted actual)

let wrong_type_law =
  let head typ =
    match typ with
    | Int -> 0
    | Bool -> 1
    | Text -> 2
    | Shape -> 3
    | Point -> 4
    | List _ -> 5
    | Maybe _ -> 6
    | Pair _ -> 7
  in
  let gen =
    Gen.map3
      (fun { functions; answers } stranger at ->
        let last = List.length functions - 1 in
        let at = at mod (last + 1) in
        let result = (List.nth functions at).result in
        if head stranger = head result then None
        else
          Some
            {
              functions =
                List.mapi
                  (fun index func -> if index = at then { func with result = stranger } else func)
                  functions;
              answers;
            })
      gen_program (gen_typ 1) Gen.nat_small
  in
  Test.make ~name:"a function whose body has another type is refused" ~count
    ~print:(Option.fold ~none:"" ~some:(fun program -> shown_files (sources One_module program)))
    gen
    (Option.fold ~none:true ~some:(fun program ->
         match (compiled (sources One_module program)).errors with [] -> false | _ :: _ -> true))

type edit = Drop | Twice | Swap | Insert of string

let gen_edits =
  let gen_number =
    Gen.map2
      (fun exponent offset ->
Printf.sprintf "%.0f" (Float.abs (Float.ldexp 1. exponent +. Float.of_int offset)))
      (Gen.int_range 0 80) (Gen.int_range (-2) 2)
  in
  let gen_edit =
    Gen.oneof
      [
        Gen.oneof_list [ Drop; Twice; Swap ];
        Gen.map (fun number -> Insert number) gen_number;
        Gen.map (fun digits -> Insert (Printf.sprintf "\"\\u{%s}\"" digits))
          (Gen.string_size ~gen:(Gen.oneof_list [ '0'; '1'; 'D'; 'F' ]) (Gen.int_range 0 20));
        Gen.map (fun text -> Insert text)
          (Gen.oneof_list
             [
               "case"; "of"; "let"; "in"; "if"; "then"; "else"; "->"; "="; ":"; "|"; "\\"; "("; ")";
               "["; "]"; "{"; "}"; ","; "::"; "++"; ".."; "_"; "-"; "."; "\""; "'"; "\"\"\""; "{-"; "-}";
               "--"; "\n"; "\n    "; "type"; "alias"; "import"; "module"; "port"; "v0"; "f0"; "Just"; "0x";
               "1e999"; "1.5"; "é"; "\xff"; "\t"; "as"; "[glsl|"; "|]"; "<|"; ">>"; "main"; "Int";
             ]);
      ]
  in
  Gen.list_size (Gen.int_range 1 3) (Gen.pair (Gen.int_range 0 100000) gen_edit)

let applied text edits =
  List.fold_left
    (fun pieces (place, edit) ->
      let at = place mod List.length pieces in
      List.concat
        (List.mapi
           (fun index piece ->
             if index <> at then [ piece ]
             else
               match edit with
               | Drop -> [ "" ]
               | Twice -> [ piece; piece ]
               | Swap -> [ List.nth pieces ((at + 2) mod List.length pieces); piece ]
               | Insert text -> [ piece; " "; text; " " ])
           pieces))
    (List.map
       (function Str.Text piece | Str.Delim piece -> piece)
       (Str.full_split (Str.regexp "[ \n]+\\|[][(){},.]") text))
    edits
  |> String.concat ""

let broken_text_law =
  let gen =
    Gen.map2
      (fun program edits ->
        List.map
          (fun (path, content) -> (path, applied content edits))
          (sources One_module program))
      gen_program gen_edits
  in
  Test.make ~name:"a program with broken text gets a report or a script that parses" ~count:(count * 5)
    ~print:shown_files gen
    (fun files ->
      let outcome = compiled files in
      match outcome.errors with
      | _ :: _ as errors ->
          let known = Reporting.Sources.of_list outcome.sources in
          List.for_all
            (fun error ->
              String.length
                (Reporting.Report.to_string ~colours:false (Reporting.Sources.report known error))
              > 0)
            errors
      | [] ->
          let directory = Sample.folder () in
          Dartea_test_delivery.delivered ~size:Readable ~delivery:Dartea_test_delivery.script
            ~output:"main.js" outcome
          |> List.iter (Dartea_test_delivery.written directory);
          let channel =
            Unix.open_process_in
              (Printf.sprintf "cd %s && node --check main.js 2>&1" (Filename.quote directory))
          in
          let complaint = Node_runner.read_all channel in
          let (_ : Unix.process_status) = Unix.close_process_in channel in
          if String.equal complaint "" then true else Test.fail_report complaint)

let suite =
  QCheck_ounit.to_ounit2_test_list
    [
      law ~layout:One_module
        "a compiled program prints what a direct interpreter computes, readable and minified";
      law ~layout:Three_modules "a program spread over modules prints what a direct interpreter computes";
      law ~layout:Without_annotations
        "a program without annotations prints what a direct interpreter computes";
      wrong_type_law;
      broken_text_law;
    ]
