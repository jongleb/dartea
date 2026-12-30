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
  | Score_as_id
  | Second
  | Known_second
  | Known_twice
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

(** What the rows are known by: a number, or a type of its own around the number. *)
type ids = Numbers | Wrapped [@@deriving enumerate]

type scenario = {
  table : table;
  passing : passing;
  ids : ids;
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
         Score_as_id; Second; Known_second; Known_twice;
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
        (fun (passing, ids, row) start messages -> { table; passing; ids; row; start; messages })
        (Gen.triple
           (Gen.oneof_list [ Fields; Whole_model ])
           (Gen.oneof_list all_of_ids)
           (Gen.list_size (Gen.int_range 1 3) (gen_piece table 2)))
        (Gen.bind (Gen.pair (Gen.shuffle_list [ 1; 2; 3; 4; 5 ]) (Gen.int_range 0 5)) (fun (ids, count) ->
             Gen.flatten_list (List.map gen_row (List.filteri (fun at _ -> at < count) ids))))
        (Gen.list_size (Gen.int_range 1 10) gen_message))

let program { table; passing; ids; row; start; messages } =
  let as_id written = match ids with Numbers -> written | Wrapped -> Printf.sprintf "(Id %s)" written in
  let known id = as_id (string_of_int id) in
  let field name = match passing with Fields -> name | Whole_model -> "model." ^ name in
  let rec condition asked =
    match asked with
    | Is_selected -> field "selected" ^ " == Just row.id"
    | Selected_first -> "Just row.id == " ^ field "selected"
    | Not_selected -> field "selected" ^ " /= Just row.id"
    | None_selected -> field "selected" ^ " == Nothing"
    | Is_marked -> field "mark" ^ " == row.id"
    | Not_marked -> "row.id /= " ^ field "mark"
    | Marked_score -> "number " ^ field "mark" ^ " == row.score"
    | Score_as_id -> field "mark" ^ " == " ^ as_id "row.score"
    | Second -> "second row.id"
    | Known_second -> "second " ^ known 2
    | Known_twice -> Printf.sprintf "(let two = %s in two == row.id || row.id == two)" (known 2)
    | Above_mark -> "number row.id > number " ^ field "mark"
    | Same_word -> field "word" ^ " == row.label"
    | Helped -> "chosen " ^ field "selected" ^ " row.id"
    | At_mark -> "index == number " ^ field "mark"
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
    | Fields -> ([ "selected"; "mark"; "word"; "count" ], [ "Maybe Id"; "Id"; "String"; "Int" ])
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
    Printf.sprintf "{ id = %s, label = \"%s\", score = %d }" (known id) label score
  in
  let elm_message message =
    match message with
    | Select id -> Printf.sprintf "Select %s" (known id)
    | Clear -> "Clear"
    | Mark id -> Printf.sprintf "Mark %s" (known id)
    | Both id -> Printf.sprintf "Both %s" (known id)
    | Word word -> Printf.sprintf "Word \"%s\"" word
    | Relabel (id, label) -> Printf.sprintf "Relabel %s \"%s\"" (known id) label
    | Score id -> Printf.sprintf "Score %d" id
    | Remove id -> Printf.sprintf "Remove %s" (known id)
    | Append (id, label) -> Printf.sprintf "Append %s \"%s\"" (known id) label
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


%s


type alias Row =
    { id : Id, label : String, score : Int }


type alias Model =
    { rows : List Row, selected : Maybe Id, mark : Id, word : String, count : Int }


type Msg
    = Select Id
    | Clear
    | Mark Id
    | Both Id
    | Word String
    | Relabel Id String
    | Score Int
    | Remove Id
    | Append Id String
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
                { model | rows = model.rows ++ [ { id = id, label = label, score = number id } ], selected = Just id }

        Turn ->
            { model | rows = List.reverse model.rows }

        Bump ->
            { model | count = model.count + 1 }


second : Id -> Bool
second id =
    case id of
        %s ->
            True

        _ ->
            False


chosen : Maybe Id -> Id -> Bool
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
        { init = { rows = [ %s ], selected = Nothing, mark = %s, word = "ab", count = 0 }
        , update = update
        , view = view
        }
|}
    (match ids with
    | Numbers -> "type alias Id =\n    Int\n\n\nnumber : Id -> Int\nnumber id =\n    id"
    | Wrapped -> "type Id\n    = Id Int\n\n\nnumber : Id -> Int\nnumber (Id id) =\n    id")
    (known 2)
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
        Printf.sprintf "Html.Keyed.node \"ul\" [] (List.map (\\row -> ( String.fromInt (number row.id), viewRow %s row )) model.rows)" given
    | Keyed_lazy ->
        Printf.sprintf "Html.Keyed.node \"ul\" [] (List.map (\\row -> ( String.fromInt (number row.id), %s row )) model.rows)" lazy_row)
    (String.concat ", " (List.map elm_row start))
    (known 2)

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
      | Marked_score | Score_as_id -> model.mark = row.score
      | Second | Known_twice -> row.id = 2
      | Known_second -> true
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
    ~count:(Sample.setting "DARTEA_ROW_LAWS" ~default:80)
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

type probe = Count_runs | Leave_alone
type tea = { label : string; copy : int }
type edit = Rebuild of int | Rebuild_all | Drop of int | Insert of int * string | Reverse | Look of int | Look_again of int | Again

let edited (view, teas, copies) edit =
  let fresh label at = { label; copy = copies + at } in
  let teas =
    match edit with
    | Rebuild at -> List.mapi (fun index tea -> if index = at then fresh (tea.label ^ "+") 0 else tea) teas
    | Rebuild_all -> List.mapi (fun index tea -> fresh tea.label index) teas
    | Drop at -> List.filteri (fun index _ -> index <> at) teas
    | Insert (at, label) -> List.take at teas @ (fresh label 0 :: List.drop at teas)
    | Reverse -> List.rev teas
    | Look _ | Look_again _ | Again -> teas
  in
  let view = match edit with Look view | Look_again view -> view | Rebuild _ | Rebuild_all | Drop _ | Insert _ | Reverse | Again -> view in
  (view, teas, copies + List.length teas + 1)

let gen_visit =
  let label = Gen.oneof_list [ "ab"; "cd"; "ef" ] in
  let at = Gen.int_range 0 6 in
  Gen.triple
    (Gen.oneof_list [ Count_runs; Leave_alone ])
    (Gen.list_size (Gen.int_range 0 6) label)
    (Gen.list_size (Gen.int_range 1 10)
       (Gen.oneof
          [
            Gen.map (fun at -> Rebuild at) at;
            Gen.return Rebuild_all;
            Gen.map (fun at -> Drop at) at;
            Gen.map2 (fun at label -> Insert (at, label)) at label;
            Gen.return Reverse;
            Gen.map (fun view -> Look view) (Gen.int_range 0 2);
            Gen.map (fun view -> Look_again view) (Gen.int_range 0 2);
            Gen.return Again;
          ]))

let visit_program (probe, labels, edits) =
  let elm_edit edit =
    match edit with
    | Rebuild at -> Printf.sprintf "Rebuild %d" at
    | Rebuild_all -> "RebuildAll"
    | Drop at -> Printf.sprintf "Drop %d" at
    | Insert (at, label) -> Printf.sprintf "Insert %d \"%s\"" at label
    | Reverse -> "Reverse"
    | Look view -> Printf.sprintf "Look %d" view
    | Look_again view -> Printf.sprintf "LookAgain %d" view
    | Again -> "Again"
  in
  Printf.sprintf
    {|module Main exposing (main)

import Browser
import Html exposing (Html, button, div, li, text, ul)
import Html.Events exposing (onClick)


type alias Tea =
    { label : String }


type alias Model =
    { view : Int, teas : List Tea }


type Msg
    = Rebuild Int
    | RebuildAll
    | Drop Int
    | Insert Int String
    | Reverse
    | Look Int
    | LookAgain Int
    | Again


update : Msg -> Model -> Model
update msg model =
    case msg of
        Rebuild at ->
            { model
                | teas =
                    List.indexedMap
                        (\index tea ->
                            if index == at then
                                { tea | label = tea.label ++ "+" }

                            else
                                tea
                        )
                        model.teas
            }

        RebuildAll ->
            { model | teas = List.map (\tea -> { tea | label = tea.label }) model.teas }

        Drop at ->
            { model | teas = List.take at model.teas ++ List.drop (at + 1) model.teas }

        Insert at label ->
            { model | teas = List.take at model.teas ++ ({ label = label } :: List.drop at model.teas) }

        Reverse ->
            { model | teas = List.reverse model.teas }

        Look at ->
            { model | view = at }

        LookAgain at ->
            { model | view = at, teas = List.map identity model.teas }

        Again ->
            { model | teas = List.map identity model.teas }


viewTea : Int -> Tea -> Html Msg
viewTea view tea =
%s    li [] [ text (String.fromInt view), text tea.label ]


main : Program () Model Msg
main =
    Browser.sandbox
        { init = { view = 0, teas = [ %s ] }
        , update = update
        , view = \model -> div [] [ div [] [ %s ], ul [] (List.map (viewTea model.view) model.teas) ]
        }
|}
    (match probe with
    | Count_runs -> "    let\n        _ =\n            Debug.log \"run\" ()\n    in\n"
    | Leave_alone -> "")
    (String.concat ", " (List.map (Printf.sprintf "{ label = \"%s\" }") labels))
    (String.concat ", " (List.map (fun edit -> Printf.sprintf "button [ onClick (%s) ] []" (elm_edit edit)) edits))

let law_a_row_runs_only_for_a_new_item =
  let rows_shown =
    {|[runs, ...found(host, "ul").childNodes.map((row) => {
    if (!seats.has(row)) seats.set(row, seats.size);
    return seats.get(row) + ":" + row.childNodes.map(({ text }) => text).join("");
  })].join(" ")|}
  in
  let rec drawn (state : (int, tea) Models.Rows.t) =
    match state.phase with Drawn -> state | Stale | Walk _ -> drawn (Models.Rows.step (Models.Rows.start state))
  in
  Test.make ~name:"a list draws again only the rows the model says, in the nodes it had"
    ~count:(Sample.setting "DARTEA_ROW_LAWS" ~default:80)
    ~print:visit_program gen_visit
    (fun ((probe, labels, edits) as visit) ->
      let line (state : (int, tea) Models.Rows.t) seats =
        let runs = match probe with Count_runs -> state.runs | Leave_alone -> 0 in
        String.concat " "
          (string_of_int runs
          :: List.map2
               (fun seat ({ shown = view, { label; _ }; _ } : (int, tea) Models.Rows.row) -> Printf.sprintf "%d:%d%s" seat view label)
               seats state.rows)
      in
      let look (state, seats, next, lines) (view, teas, _) =
        let state = drawn (Models.Rows.want view teas state) in
        let count = List.length teas in
        let grown = Int.max 0 (count - List.length seats) in
        let seats = List.take count seats @ List.init grown (fun at -> next + at) in
        (state, seats, next + grown, line state seats :: lines)
      in
      let first = (0, List.mapi (fun copy label -> { label; copy }) labels, List.length labels) in
      let shows = List.rev (List.fold_left (fun shows edit -> edited (List.hd shows) edit :: shows) [ first ] edits) in
      let _, _, _, lines = List.fold_left look (Models.Rows.empty 0, [], 0, []) shows in
      let wanted = String.concat "\n" (List.rev lines) in
      let actual = Dartea_test_delivery.printed_by ~program:(visit_program visit) ~stub:(Sample.runs_of ~look:rows_shown) in
      if String.equal wanted actual then true
      else Test.fail_reportf "expected:\n%s\nbut got:\n%s" wanted actual)

let law_a_wrapper_leaves_no_trace =
  let emitted scenario =
    Node_runner.output_of
      (Dartea.Compiler.compile_modules ~entry:None (Project.Sources.of_list [ Node_runner.source "Main.elm" (program scenario) ]))
    |> Dartea.Delivery.Esm_folder.files ~entry:None ~output:"." ~size:Readable ~chunks:[]
    |> List.map (fun (file : Dartea.Delivery.file) -> file.content)
    |> String.concat "\n"
  in
  Test.make ~name:"ids of an own type give the very JavaScript that plain numbers give" ~count:60 ~print:program gen_scenario
    (fun scenario ->
      let named_alike = Str.global_replace (Str.regexp "\\$Maybe\\$Id") "$Maybe$Int" in
      let plain = emitted { scenario with ids = Numbers } in
      let wrapped = named_alike (emitted { scenario with ids = Wrapped }) in
      if String.equal plain wrapped then true
      else
        let lines text = String.split_on_char '\n' text in
        let differ = List.filter (fun line -> not (List.mem line (lines plain))) (lines wrapped) in
        Test.fail_reportf "only with an own type:\n%s" (String.concat "\n" differ))

let suite = QCheck_ounit.to_ounit2_test_list [ law_rows_follow_every_message; law_a_wrapper_leaves_no_trace; law_a_row_runs_only_for_a_new_item ]
