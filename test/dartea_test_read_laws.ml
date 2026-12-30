open QCheck2

type field = Tea | Cart | Low | High [@@deriving enumerate, equal]

type name = One [@rename "one"] | Two [@rename "two"] | Three [@rename "three"]
[@@deriving enumerate, equal, to_string]

(** How a function gets to a field of the model. *)
type way = Access | Renamed | Opened | Matched | Through_helper | Inside_lambda | Unwrapped | Computed [@@deriving enumerate]

(** How a function hands the model on. *)
type hand = Straight | Again | Partly | Boxed [@@deriving enumerate]

type body = { own : (field * way) list; calls : (name * hand) list }
type program = { bodies : (name * body) list; changes : field list }
type model = { tea : int; cart : int; low : int; high : int }

let first = { tea = 1; cart = 10; low = 100; high = 1000 }

let body_of program name =
  List.find_map (fun (held, body) -> if equal_name held name then Some body else None) program.bodies
  |> Option.get

let value model field =
  match field with Tea -> model.tea | Cart -> model.cart | Low -> model.low | High -> model.high

let bumped model field =
  match field with
  | Tea -> { model with tea = model.tea + 1 }
  | Cart -> { model with cart = model.cart + 1 }
  | Low -> { model with low = model.low + 1 }
  | High -> { model with high = model.high + 1 }

let gen_program =
  Gen.bind (Gen.oneof_list all_of_way) @@ fun usual ->
  let gen_way = Gen.oneof [ Gen.return usual; Gen.oneof_list all_of_way ] in
  let gen_body =
    Gen.map2
      (fun own calls -> { own; calls })
      (Gen.list_size (Gen.int_range 0 3) (Gen.pair (Gen.oneof_list all_of_field) gen_way))
      (Gen.list_size (Gen.int_range 0 2) (Gen.pair (Gen.oneof_list all_of_name) (Gen.oneof_list all_of_hand)))
  in
  Gen.map2
    (fun bodies changes -> { bodies = List.combine all_of_name bodies; changes })
    (Gen.flatten_list (List.map (Fun.const gen_body) all_of_name))
    (Gen.list_size (Gen.int_range 1 6) (Gen.oneof_list all_of_field))

let elm program =
  let path field =
    match field with Tea -> "model.tea" | Cart -> "model.cart" | Low -> "model.low.cups" | High -> "model.high.cups"
  in
  let last field = match field with Tea -> "tea" | Cart -> "cart" | Low | High -> "cups" in
  let owner field = match field with Tea | Cart -> "model" | Low -> "model.low" | High -> "model.high" in
  let message field = match field with Tea -> "tea" | Cart -> "cart" | Low -> "low" | High -> "high" in
  let read (field, way) =
    let shown = last field in
    match way with
    | Access -> Printf.sprintf "String.fromInt %s" (path field)
    | Renamed -> Printf.sprintf "(let same = %s in String.fromInt same.%s)" (owner field) shown
    | Opened -> Printf.sprintf "(let { %s } = %s in String.fromInt %s)" shown (owner field) shown
    | Matched -> Printf.sprintf "(case %s of\n        same -> String.fromInt same.%s)" (owner field) shown
    | Through_helper -> Printf.sprintf "%sOf %s" shown (owner field)
    | Inside_lambda -> Printf.sprintf "String.concat (List.map (\\extra -> String.fromInt (extra + %s)) [ 0 ])" (path field)
    | Unwrapped ->
        Printf.sprintf "(case %s of\n        %d ->\n            \"first\"\n\n        _ ->\n            \"later\")" (path field)
          (value first field)
    | Computed -> Printf.sprintf "shownOf (%s + List.length [])" (path field)
  in
  let call (name, hand) =
    let name = string_of_name name in
    match hand with
    | Straight -> Printf.sprintf "%s model (fuel - 1)" name
    | Again -> Printf.sprintf "(let same = model in %s same (fuel - 1))" name
    | Partly -> Printf.sprintf "String.concat (List.map (%s model) [ fuel - 1 ])" name
    | Boxed -> Printf.sprintf "String.concat (List.map (\\boxed -> %s boxed (fuel - 1)) [ model ])" name
  in
  let written name =
    let { own; calls } = body_of program name in
    let joined parts = match parts with [] -> "\"\"" | _ :: _ -> String.concat " ++ \",\" ++ " parts in
    let log = match name with One -> "    let\n        _ =\n            Debug.log \"run\" ()\n    in\n" | Two | Three -> "" in
    Printf.sprintf "%s : Model -> Int -> String\n%s model fuel =\n%s    if fuel == 0 then\n        \"\"\n\n    else\n        \"%s(\" ++ %s ++ \"|\" ++ %s ++ \")\"\n"
      (string_of_name name) (string_of_name name) log (string_of_name name)
      (joined (List.map read own)) (joined (List.map call calls))
  in
  let helper field =
    let field = last field in
    Printf.sprintf "%sOf ({ %s } as same) =\n    if %s < 0 then\n        %sOf same\n\n    else\n        String.fromInt %s\n" field field field field field
  in
  let branch field =
    let set =
      match field with
      | Tea | Cart -> Printf.sprintf "{ model | %s = %s + 1 }" (last field) (path field)
      | Low | High -> Printf.sprintf "{ model | %s = { cups = %s + 1 } }" (message field) (path field)
    in
    Printf.sprintf "        \"%s\" ->\n            %s\n" (message field) set
  in
  Printf.sprintf
    {|module Main exposing (main)

import Browser
import Html exposing (Html, button, div, p, text)
import Html.Events exposing (onClick)


type alias Model =
    { tea : Int, cart : Int, low : { cups : Int }, high : { cups : Int } }


update : String -> Model -> Model
update field model =
    case field of
%s
        _ ->
            model


%s

%s

shownOf : Int -> String
shownOf number =
    if number < 0 then
        shownOf (number + 1)

    else
        String.fromInt number


view : Model -> Html String
view model =
    div [] [ div [] [ %s ], p [] [ text (one model 3) ] ]


main : Program () Model String
main =
    Browser.sandbox { init = { tea = 1, cart = 10, low = { cups = 100 }, high = { cups = 1000 } }, update = update, view = view }
|}
    (String.concat "\n" (List.map branch all_of_field))
    (String.concat "\n\n" (List.map helper [ Tea; Cart; Low ]))
    (String.concat "\n\n" (List.map written all_of_name))
    (String.concat ", "
       (List.map (fun field -> Printf.sprintf "button [ onClick \"%s\" ] []" (message field)) program.changes))

let stub =
  Sample.dom
  ^ {|const print = console.log;
let runs = 0;
console.log = () => { runs += 1; };
const host = await mounted();
const look = () => {
  print(Math.min(runs, 1) + " " + found(host, "p").childNodes.map(({ text }) => text).join(""));
  runs = 0;
};
look();
for (const button of tagged(host, "button")) {
  fired(button, "click");
  await new Promise((settle) => setTimeout(settle));
  look();
}
|}

let law_a_function_runs_only_for_a_field_it_reads =
  let shown_by model (field, way) =
    match way with
    | Unwrapped -> if Int.equal (value model field) (value first field) then "first" else "later"
    | Access | Renamed | Opened | Matched | Through_helper | Inside_lambda | Computed -> string_of_int (value model field)
  in
  let rec shown program model fuel name =
    if Int.equal fuel 0 then ""
    else
      let { own; calls } = body_of program name in
      Printf.sprintf "%s(%s|%s)" (string_of_name name)
        (String.concat "," (List.map (shown_by model) own))
        (String.concat "," (List.map (fun (callee, _) -> shown program model (fuel - 1) callee) calls))
  in
  let watched program =
    let plain name : (name, field) Models.Reads.body =
      let { own; calls } = body_of program name in
      let whole = List.exists (fun (_, hand) -> match hand with Boxed -> true | Straight | Again | Partly -> false) calls in
      { own = (if whole then all_of_field else List.map fst own); calls = List.map fst calls }
    in
    let rec walked (walk : (name, field) Models.Reads.walk) =
      match walk.todo with
      | [] -> walk.found
      | name :: _ -> walked (Models.Reads.step (plain name) walk)
    in
    walked (Models.Reads.start One)
  in
  Test.make ~name:"a function runs only for a field that it or its callees read"
    ~count:(Sample.setting "DARTEA_READ_LAWS" ~default:40)
    ~print:elm gen_program
    (fun program ->
      let watched = watched program in
      let look (model, lines) field =
        let model = bumped model field in
        let ran = if List.exists (equal_field field) watched then 1 else 0 in
        (model, Printf.sprintf "%d %s" ran (shown program model 3 One) :: lines)
      in
      let _, lines = List.fold_left look (first, [ "1 " ^ shown program first 3 One ]) program.changes in
      let wanted = String.concat "\n" (List.rev lines) in
      let actual = String.trim (Dartea_test_delivery.printed_by ~program:(elm program) ~stub) in
      if String.equal wanted actual then true
      else Test.fail_reportf "expected:\n%s\nbut got:\n%s" wanted actual)

let suite = Sample.seeded [ law_a_function_runs_only_for_a_field_it_reads ]
