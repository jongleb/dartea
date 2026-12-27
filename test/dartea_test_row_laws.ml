open QCheck2

type row = { id : int; label : string; score : int }
type model = { rows : row list; selected : int option; mark : int; word : string; count : int }

type message =
  | Select of int
  | Clear
  | Mark of int
  | Both of int
  | Word of string
  | Relabel of int * string
  | Score of int
  | Remove of int
  | Append of int * string
  | Turn
  | Bump

type condition =
  | Is_selected
  | Selected_first
  | Not_selected
  | None_selected
  | Is_marked
  | Not_marked
  | Marked_score
  | Above_mark
  | Same_word
  | Helped
  | At_mark
  | And of condition * condition
  | Or of condition * condition

type piece =
  | Label
  | Count
  | Chosen of condition * string * string
  | Inside of condition * piece list
  | Only of condition * piece

type table = Plain | Indexed | Keyed | Keyed_lazy | Lazy_rows
type passing = Fields | Whole_model

type scenario = {
  table : table;
  passing : passing;
  row : piece list;
  start : row list;
  messages : message list;
}

let gen_id = Gen.int_range 1 5
let gen_label = Gen.oneof_list [ "ab"; "cd"; "ef" ]

let gen_condition table =
  let simple =
    Gen.oneof_list
      ([
         Is_selected; Selected_first; Not_selected; None_selected; Is_marked; Not_marked; Marked_score;
         Above_mark; Same_word; Helped;
       ]
      @ match table with Indexed -> [ At_mark; At_mark; At_mark ] | Plain | Keyed | Keyed_lazy | Lazy_rows -> [])
  in
  Gen.oneof_weighted
    [
      (4, simple);
      (1, Gen.map2 (fun one other -> And (one, other)) simple simple);
      (1, Gen.map2 (fun one other -> Or (one, other)) simple simple);
    ]

let rec gen_piece table size =
  let condition = gen_condition table in
  let leaf =
    Gen.oneof_weighted
      [
        (2, Gen.return Label);
        (1, Gen.return Count);
        (4, Gen.map3 (fun condition one other -> Chosen (condition, one, other)) condition gen_label (Gen.oneof_list [ ""; "zz" ]));
      ]
  in
  if size <= 0 then leaf
  else
    Gen.oneof_weighted
      [
        (3, leaf);
        (2, Gen.map2 (fun condition pieces -> Inside (condition, pieces)) condition
             (Gen.list_size (Gen.int_range 0 2) (gen_piece table (size - 1))));
        (1, Gen.map2 (fun condition piece -> Only (condition, piece)) condition (gen_piece table (size - 1)));
      ]

let gen_scenario =
  let gen_row id = Gen.map2 (fun label score -> { id; label; score }) gen_label gen_id in
  let gen_message =
    Gen.oneof
      [
        Gen.map (fun id -> Select id) gen_id;
        Gen.return Clear;
        Gen.map (fun id -> Mark id) gen_id;
        Gen.map (fun id -> Both id) gen_id;
        Gen.map (fun word -> Word word) gen_label;
        Gen.map2 (fun id label -> Relabel (id, label)) gen_id gen_label;
        Gen.map (fun id -> Score id) gen_id;
        Gen.map (fun id -> Remove id) gen_id;
        Gen.map2 (fun id label -> Append (id, label)) gen_id gen_label;
        Gen.return Turn;
        Gen.return Bump;
      ]
  in
  Gen.bind (Gen.oneof_list [ Plain; Indexed; Keyed; Keyed_lazy; Lazy_rows ]) (fun table ->
      Gen.map3
        (fun (passing, row) start messages -> { table; passing; row; start; messages })
        (Gen.pair
           (Gen.oneof_list [ Fields; Whole_model ])
           (Gen.list_size (Gen.int_range 1 3) (gen_piece table 2)))
        (Gen.bind (Gen.pair (Gen.shuffle_list [ 1; 2; 3; 4; 5 ]) (Gen.int_range 0 5)) (fun (ids, count) ->
             Gen.flatten_list (List.map gen_row (List.filteri (fun at _ -> at < count) ids))))
        (Gen.list_size (Gen.int_range 1 10) gen_message))

let program { table; passing; row; start; messages } =
  let field name = match passing with Fields -> name | Whole_model -> "model." ^ name in
  let rec condition asked =
    match asked with
    | Is_selected -> field "selected" ^ " == Just row.id"
    | Selected_first -> "Just row.id == " ^ field "selected"
    | Not_selected -> field "selected" ^ " /= Just row.id"
    | None_selected -> field "selected" ^ " == Nothing"
    | Is_marked -> field "mark" ^ " == row.id"
    | Not_marked -> "row.id /= " ^ field "mark"
    | Marked_score -> field "mark" ^ " == row.score"
    | Above_mark -> "row.id > " ^ field "mark"
    | Same_word -> field "word" ^ " == row.label"
    | Helped -> "chosen " ^ field "selected" ^ " row.id"
    | At_mark -> "index == " ^ field "mark"
    | And (one, other) -> Printf.sprintf "(%s) && (%s)" (condition one) (condition other)
    | Or (one, other) -> Printf.sprintf "(%s) || (%s)" (condition one) (condition other)
  in
  let rec piece shown =
    match shown with
    | Label -> "text row.label"
    | Count -> "text (String.fromInt " ^ field "count" ^ ")"
    | Chosen (asked, one, other) ->
        Printf.sprintf "text (if %s then \"%s\" else \"%s\")" (condition asked) one other
    | Inside (asked, pieces) ->
        Printf.sprintf "span [ class (if %s then \"on\" else \"off\") ] [ %s ]" (condition asked)
          (String.concat ", " (List.map piece pieces))
    | Only (asked, shown) -> Printf.sprintf "(if %s then %s else text \"-\")" (condition asked) (piece shown)
  in
  let parameters, types =
    match passing with
    | Fields -> ([ "selected"; "mark"; "word"; "count" ], [ "Maybe Int"; "Int"; "String"; "Int" ])
    | Whole_model -> ([ "model" ], [ "Model" ])
  in
  let given =
    match passing with
    | Fields -> "model.selected model.mark model.word model.count"
    | Whole_model -> "model"
  in
  let index, index_type = match table with Indexed -> ([ "index" ], [ "Int" ]) | Plain | Keyed | Keyed_lazy | Lazy_rows -> ([], []) in
  let lazy_row =
    match passing with
    | Fields -> "lazy5 viewRow model.selected model.mark model.word model.count"
    | Whole_model -> "lazy2 viewRow model"
  in
  let elm_row { id; label; score } =
    Printf.sprintf "{ id = %d, label = \"%s\", score = %d }" id label score
  in
  let elm_message message =
    match message with
    | Select id -> Printf.sprintf "Select %d" id
    | Clear -> "Clear"
    | Mark id -> Printf.sprintf "Mark %d" id
    | Both id -> Printf.sprintf "Both %d" id
    | Word word -> Printf.sprintf "Word \"%s\"" word
    | Relabel (id, label) -> Printf.sprintf "Relabel %d \"%s\"" id label
    | Score id -> Printf.sprintf "Score %d" id
    | Remove id -> Printf.sprintf "Remove %d" id
    | Append (id, label) -> Printf.sprintf "Append %d \"%s\"" id label
    | Turn -> "Turn"
    | Bump -> "Bump"
  in
  Printf.sprintf
    {|module Main exposing (main)

import Browser
import Html exposing (Html, button, div, li, span, text, ul)
import Html.Attributes exposing (class)
import Html.Events exposing (onClick)
import Html.Keyed
import Html.Lazy exposing (lazy2, lazy5)


type alias Row =
    { id : Int, label : String, score : Int }


type alias Model =
    { rows : List Row, selected : Maybe Int, mark : Int, word : String, count : Int }


type Msg
    = Select Int
    | Clear
    | Mark Int
    | Both Int
    | Word String
    | Relabel Int String
    | Score Int
    | Remove Int
    | Append Int String
    | Turn
    | Bump


update : Msg -> Model -> Model
update msg model =
    case msg of
        Select id ->
            { model | selected = Just id }

        Clear ->
            { model | selected = Nothing }

        Mark id ->
            { model | mark = id }

        Both id ->
            { model | selected = Just id, mark = id }

        Word word ->
            { model | word = word }

        Relabel id label ->
            { model
                | rows =
                    List.map
                        (\row ->
                            if row.id == id then
                                { row | label = label }

                            else
                                row
                        )
                        model.rows
            }

        Score id ->
            { model
                | rows =
                    List.indexedMap
                        (\at row ->
                            if at == id then
                                { row | score = row.score + 1 }

                            else
                                row
                        )
                        model.rows
            }

        Remove id ->
            { model | rows = List.filter (\row -> row.id /= id) model.rows }

        Append id label ->
            if List.any (\row -> row.id == id) model.rows then
                model

            else
                { model | rows = model.rows ++ [ { id = id, label = label, score = id } ], selected = Just id }

        Turn ->
            { model | rows = List.reverse model.rows }

        Bump ->
            { model | count = model.count + 1 }


chosen : Maybe Int -> Int -> Bool
chosen selected id =
    selected == Just id


viewRow : %s
viewRow %s =
    li [] [ %s ]


view : Model -> Html Msg
view model =
    div []
        [ div [] [ %s ]
        , %s
        ]


main : Program () Model Msg
main =
    Browser.sandbox
        { init = { rows = [ %s ], selected = Nothing, mark = 2, word = "ab", count = 0 }
        , update = update
        , view = view
        }
|}
    (String.concat " -> " (types @ index_type @ [ "Row"; "Html Msg" ]))
    (String.concat " " (parameters @ index @ [ "row" ]))
    (String.concat ", " (List.map piece row))
    (String.concat ", "
       (List.map (fun message -> Printf.sprintf "button [ onClick (%s) ] []" (elm_message message)) messages))
    (match table with
    | Plain -> Printf.sprintf "ul [] (List.map (viewRow %s) model.rows)" given
    | Indexed -> Printf.sprintf "ul [] (List.indexedMap (viewRow %s) model.rows)" given
    | Lazy_rows -> Printf.sprintf "ul [] (List.map (\\row -> %s row) model.rows)" lazy_row
    | Keyed ->
        Printf.sprintf "Html.Keyed.node \"ul\" [] (List.map (\\row -> ( String.fromInt row.id, viewRow %s row )) model.rows)" given
    | Keyed_lazy ->
        Printf.sprintf "Html.Keyed.node \"ul\" [] (List.map (\\row -> ( String.fromInt row.id, %s row )) model.rows)" lazy_row)
    (String.concat ", " (List.map elm_row start))

let changed model message =
  match message with
  | Select id -> { model with selected = Some id }
  | Clear -> { model with selected = None }
  | Mark id -> { model with mark = id }
  | Both id -> { model with selected = Some id; mark = id }
  | Word word -> { model with word }
  | Relabel (id, label) ->
      { model with rows = List.map (fun (row : row) -> if row.id = id then { row with label } else row) model.rows }
  | Score id ->
      {
        model with
        rows = List.mapi (fun at (row : row) -> if at = id then { row with score = row.score + 1 } else row) model.rows;
      }
  | Remove id -> { model with rows = List.filter (fun (row : row) -> row.id <> id) model.rows }
  | Append (id, label) ->
      if List.exists (fun (row : row) -> row.id = id) model.rows then model
      else { model with rows = model.rows @ [ { id; label; score = id } ]; selected = Some id }
  | Turn -> { model with rows = List.rev model.rows }
  | Bump -> { model with count = model.count + 1 }

let page { row = pieces; _ } model =
  let shown_row index (row : row) =
    let rec holds asked =
      match asked with
      | Is_selected | Selected_first | Helped -> model.selected = Some row.id
      | Not_selected -> model.selected <> Some row.id
      | None_selected -> model.selected = None
      | Is_marked -> model.mark = row.id
      | Not_marked -> model.mark <> row.id
      | Marked_score -> model.mark = row.score
      | Above_mark -> row.id > model.mark
      | Same_word -> String.equal model.word row.label
      | At_mark -> index = model.mark
      | And (one, other) -> holds one && holds other
      | Or (one, other) -> holds one || holds other
    in
    let rec piece shown =
      match shown with
      | Label -> row.label
      | Count -> string_of_int model.count
      | Chosen (asked, one, other) -> if holds asked then one else other
      | Inside (asked, pieces) ->
          Printf.sprintf "<span class=\"%s\">%s</span>"
            (if holds asked then "on" else "off")
            (String.concat "" (List.map piece pieces))
      | Only (asked, shown) -> if holds asked then piece shown else "-"
    in
    "<li>" ^ String.concat "" (List.map piece pieces) ^ "</li>"
  in
  "<ul>" ^ String.concat "" (List.mapi shown_row model.rows) ^ "</ul>"

let stub =
  Sample.dom
  ^ {|const serial = (node) =>
  node.tag === undefined
    ? node.text
    : "<" + node.tag + Object.keys(node.attributes).sort().map((key) => " " + key + "=\"" + node.attributes[key] + "\"").join("") + ">" + node.childNodes.map(serial).join("") + "</" + node.tag + ">";
const host = await mounted();
const seen = [serial(found(host, "ul"))];
for (const button of tagged(host, "button")) {
  fired(button, "click");
  await new Promise((settle) => setTimeout(settle));
  seen.push(serial(found(host, "ul")));
}
console.log(seen.join("\n"));
|}

let law_rows_follow_every_message =
  Test.make ~name:"rows show the model after every message, however the row asks about it"
    ~count:(Option.fold ~none:80 ~some:int_of_string (Sys.getenv_opt "DARTEA_ROW_LAWS"))
    ~print:program gen_scenario
    (fun scenario ->
      let first = { rows = scenario.start; selected = None; mark = 2; word = "ab"; count = 0 } in
      let _, pages =
        List.fold_left
          (fun (model, pages) message ->
            let model = changed model message in
            (model, page scenario model :: pages))
          (first, [ page scenario first ])
          scenario.messages
      in
      let wanted = String.concat "\n" (List.rev pages) in
      let actual = Dartea_test_delivery.printed_by ~program:(program scenario) ~stub in
      if String.equal wanted actual then true
      else Test.fail_reportf "expected:\n%s\nbut got:\n%s" wanted actual)

let suite = QCheck_ounit.to_ounit2_test_list [ law_rows_follow_every_message ]
