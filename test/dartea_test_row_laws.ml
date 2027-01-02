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

type fold = List_right | List_left | Array_right | Array_left | Own_right [@@deriving enumerate]

let chain_source =
  {|foldChain : (a -> b -> b) -> b -> Chain a -> b
foldChain step start items =
    case items of
        End ->
            start

        Link item rest ->
            step item (foldChain step start rest)|}

let name_of_fold = function
  | List_right -> "List.foldr"
  | List_left -> "List.foldl"
  | Array_right -> "Array.foldr"
  | Array_left -> "Array.foldl"
  | Own_right -> "foldChain"

type step = Whole_row | Lambda [@@deriving enumerate]

(** How the view goes over the rows. *)
type walk =
  | Map
  | Fold of fold * step
  | Filter  (** Only the rows with a small score. *)
[@@deriving enumerate]

type scenario = {
  table : table;
  walk : walk;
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
      let walks = match table with Indexed -> [ Map; Filter ] | Plain | Keyed | Keyed_lazy | Lazy_rows -> all_of_walk in
      Gen.map3
        (fun (passing, ids, (walk, row)) start messages -> { table; walk; passing; ids; row; start; messages })
        (Gen.triple
           (Gen.oneof_list [ Fields; Whole_model ])
           (Gen.oneof_list all_of_ids)
           (Gen.pair (Gen.oneof_list walks)
           (Gen.list_size (Gen.int_range 1 3) (gen_piece table 2))))
        (Gen.bind (Gen.pair (Gen.shuffle_list [ 1; 2; 3; 4; 5 ]) (Gen.int_range 0 5)) (fun (ids, count) ->
             Gen.flatten_list (List.map gen_row (List.filteri (fun at _ -> at < count) ids))))
        (Gen.list_size (Gen.int_range 1 10) gen_message))

let program { table; walk; passing; ids; row; start; messages } =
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
  let shown_row given =
    let lazy_row = begin match passing with Fields -> "lazy5" | Whole_model -> "lazy2" end ^ " viewRow " ^ given in
    let keyed shown = Printf.sprintf "( String.fromInt (number row.id), %s row )" shown in
    match table with
    | Plain | Indexed -> Printf.sprintf "viewRow %s row" given
    | Lazy_rows -> lazy_row ^ " row"
    | Keyed -> keyed ("viewRow " ^ given)
    | Keyed_lazy -> keyed lazy_row
  in
  let rows =
    match walk with
    | Map | Filter ->
        let items = match walk with Filter -> "(List.filter small model.rows)" | Map | Fold _ -> "model.rows" in
        begin
          match table with
          | Plain -> Printf.sprintf "(List.map (viewRow %s) %s)" given items
          | Indexed -> Printf.sprintf "(List.indexedMap (viewRow %s) %s)" given items
          | Keyed | Keyed_lazy | Lazy_rows -> Printf.sprintf "(List.map (\\row -> %s) %s)" (shown_row given) items
        end
    | Fold (fold, step) ->
        let written =
          match step with
          | Whole_row -> Printf.sprintf "(putRow %s)" given
          | Lambda -> Printf.sprintf "(\\row rest -> %s :: rest)" (shown_row given)
        in
        let source =
          match fold with
          | List_right | List_left -> "model.rows"
          | Array_right | Array_left -> "(Array.fromList model.rows)"
          | Own_right -> "(chain model.rows)"
        in
        Printf.sprintf "(%s %s [] %s)" (name_of_fold fold) written source
  in
  let element = match table with Plain | Indexed | Lazy_rows -> "ul" | Keyed | Keyed_lazy -> "Html.Keyed.node \"ul\"" in
  let row_type = match table with Plain | Indexed | Lazy_rows -> "Html Msg" | Keyed | Keyed_lazy -> "( String, Html Msg )" in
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

import Array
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


type Chain a
    = End
    | Link a (Chain a)


chain : List a -> Chain a
chain items =
    List.foldr Link End items


%s


small : Row -> Bool
small row =
    row.score < 4


%s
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
    chain_source
    begin match walk with
    | Fold (_, Whole_row) ->
        Printf.sprintf "putRow : %s\nputRow %s =\n    %s :: rest\n\n"
          (String.concat " -> " (types @ [ "Row"; "List (" ^ row_type ^ ")"; "List (" ^ row_type ^ ")" ]))
          (String.concat " " (parameters @ [ "row"; "rest" ]))
          (shown_row (String.concat " " parameters))
    | Map | Filter | Fold (_, Lambda) -> ""
    end
    (String.concat ", "
       (List.map (fun message -> Printf.sprintf "button [ onClick (%s) ] []" (elm_message message)) messages))
    (Printf.sprintf "%s [] %s" element rows)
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

let page { row = pieces; walk; _ } model =
  let walked =
    match walk with
    | Map | Fold ((List_right | Array_right | Own_right), _) -> model.rows
    | Fold ((List_left | Array_left), _) -> List.rev model.rows
    | Filter -> List.filter (fun (row : row) -> row.score < 4) model.rows
  in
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
  "<ul>" ^ String.concat "" (List.mapi shown_row walked) ^ "</ul>"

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

(** How a fold does more than put one row for every item in front of the rest, or hides a name. *)
type fold_step =
  | Counts_the_rest
  | Skips_odd
  | Puts_two
  | Starts_with_one
  | Ends_with_its_own  (** A fold that knows what it builds and adds to it. *)
  | Item_named_as_outer
  | Inner_named_as_outer
  | Rest_shadowed
[@@deriving enumerate]

type behaviour = {
  item : string;
  body : string;
  fold : string;
  start : string;
  shown_start : int list;
  put : given:int -> int -> int list -> int list;
}

let behaviour_of step =
  let plain =
    {
      item = "item";
      body = "line (item + given) :: rest";
      fold = "List.foldr";
      start = "[]";
      shown_start = [];
      put = (fun ~given item rest -> (item + given) :: rest);
    }
  in
  match step with
  | Counts_the_rest ->
      {
        plain with
        body = "line (item + given + 100 * List.length rest) :: rest";
        put = (fun ~given item rest -> (item + given + (100 * List.length rest)) :: rest);
      }
  | Skips_odd ->
      {
        plain with
        body = "if modBy 2 item == 1 then rest else line (item + given) :: rest";
        put = (fun ~given item rest -> if item mod 2 = 1 then rest else (item + given) :: rest);
      }
  | Puts_two ->
      {
        plain with
        body = "line (item + given) :: line item :: rest";
        put = (fun ~given item rest -> (item + given) :: item :: rest);
      }
  | Starts_with_one -> { plain with start = "[ line 77 ]"; shown_start = [ 77 ] }
  | Ends_with_its_own -> { plain with fold = "sealed"; shown_start = [ 88 ] }
  | Item_named_as_outer ->
      {
        plain with
        item = "outer";
        body = "line (outer * 10 + given) :: rest";
        put = (fun ~given item rest -> ((item * 10) + given) :: rest);
      }
  | Inner_named_as_outer ->
      {
        plain with
        body = "line (List.sum (List.map (\\outer -> outer * 10 + given) [ item, 1 ])) :: rest";
        put = (fun ~given item rest -> ((item * 10) + given + 10 + given) :: rest);
      }
  | Rest_shadowed ->
      {
        plain with
        body = "(case rest of\n        [] -> line (item + given)\n        _ -> line item) :: rest";
        put = (fun ~given item rest -> (if List.is_empty rest then item + given else item) :: rest);
      }

let law_any_fold_shows_what_it_builds =
  let gen =
    Gen.triple (Gen.oneof_list all_of_fold_step) (Gen.list_size (Gen.int_range 0 5) (Gen.int_range 0 9)) (Gen.int_range 1 3)
  in
  let program (step, items, clicks) =
    let { item; body; fold; start; _ } = behaviour_of step in
    Printf.sprintf
      {|module Main exposing (main)

import Browser
import Html exposing (Html, button, div, li, text, ul)
import Html.Events exposing (onClick)


type Msg
    = Bump


line : Int -> Html Msg
line number =
    li [] [ text (String.fromInt number) ]


sealed : (Int -> List (Html Msg) -> List (Html Msg)) -> List (Html Msg) -> List Int -> List (Html Msg)
sealed step start items =
    List.foldr step start items ++ [ line 88 ]


putRow : Int -> Int -> List (Html Msg) -> List (Html Msg)
putRow given %s rest =
    %s


view : Int -> Html Msg
view outer =
    div [] [ div [] [ %s ], ul [] (%s (putRow outer) %s [ %s ]) ]


main : Program () Int Msg
main =
    Browser.sandbox { init = 1, update = \Bump model -> model + 1, view = view }
|}
      item body
      (String.concat ", " (List.init clicks (fun _ -> "button [ onClick Bump ] []")))
      fold start
      (String.concat ", " (List.map string_of_int items))
  in
  Test.make ~name:"a fold over rows shows what it builds, whatever its step does" ~count:120 ~print:program gen
    (fun ((step, items, clicks) as scenario) ->
      let { put; shown_start; _ } = behaviour_of step in
      let shown given =
        String.concat " " ("rows" :: List.map string_of_int (List.fold_right (put ~given) items shown_start))
      in
      let wanted = String.concat "\n" (List.init (clicks + 1) (fun at -> shown (at + 1))) in
      let look = {|["rows", ...found(host, "ul").childNodes.map((row) => row.childNodes.map(({ text }) => text).join(""))].join(" ")|} in
      let actual = Dartea_test_delivery.printed_by ~program:(program scenario) ~stub:(Sample.runs_of ~look) in
      if String.equal wanted actual then true
      else Test.fail_reportf "expected:\n%s\nbut got:\n%s" wanted actual)

type place = Child | Children | Attribute | Attributes [@@deriving enumerate]

let law_work_in_a_constant_is_done_once =
  let gen = Gen.triple (Gen.oneof_list all_of_place) (Gen.int_range 1 5) (Gen.int_range 1 4) in
  let program (place, rows, clicks) =
    let typ, made, attributes, children =
      match place with
      | Child -> ("Html Msg", {|text (Debug.log "run" "ab")|}, "[]", "[ made, text (String.fromInt row) ]")
      | Children -> ("List (Html Msg)", {|[ text (Debug.log "run" "ab") ]|}, "[ title (String.fromInt row) ]", "made")
      | Attribute -> ("Attribute Msg", {|title (Debug.log "run" "ab")|}, "[ made ]", "[ text (String.fromInt row) ]")
      | Attributes -> ("List (Attribute Msg)", {|[ title (Debug.log "run" "ab") ]|}, "made", "[ text (String.fromInt row) ]")
    in
    Printf.sprintf
      {|module Main exposing (main)

import Browser
import Html exposing (Attribute, Html, button, div, li, text, ul)
import Html.Attributes exposing (title)
import Html.Events exposing (onClick)


type Msg
    = Bump


made : %s
made =
    %s


viewRow : Int -> Html Msg
viewRow row =
    li %s %s


view : Int -> Html Msg
view model =
    div [] [ div [] [ %s ], ul [] (List.map viewRow (List.range model (model + %d))) ]


main : Program () Int Msg
main =
    Browser.sandbox { init = 1, update = \Bump model -> model + 1, view = view }
|}
      typ made attributes children
      (String.concat ", " (List.init clicks (fun _ -> "button [ onClick Bump ] []")))
      (rows - 1)
  in
  Test.make ~name:"work in a constant is done once, however many rows show it" ~count:30 ~print:program gen
    (fun ((_, rows, clicks) as scenario) ->
      let line runs = Printf.sprintf "%d %d" runs rows in
      let wanted = String.concat "\n" (line 1 :: List.init clicks (fun _ -> line 0)) in
      let look = {|runs + " " + found(host, "ul").childNodes.length|} in
      let actual = Dartea_test_delivery.printed_by ~program:(program scenario) ~stub:(Sample.runs_of ~look) in
      if String.equal wanted actual then true
      else Test.fail_reportf "expected:\n%s\nbut got:\n%s" wanted actual)

let law_a_wrapper_leaves_no_trace =
  let emitted scenario = Dartea_test_block_laws.emitted (program scenario) in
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

(** How a list that the rows come from is made. *)
type source = As_it_is | Small_ones | Gathered of fold [@@deriving enumerate]

let law_a_selection_touches_two_rows =
  let gen =
    Gen.triple (Gen.oneof_list all_of_source) (Gen.int_range 1 12)
      (Gen.list_size (Gen.int_range 1 8) (Gen.int_range 0 14))
  in
  let program (source, count, clicks) =
    let rows =
      match source with
      | As_it_is -> "List.map (viewRow model.selected) model.rows"
      | Small_ones -> "List.map (viewRow model.selected) (List.filter small model.rows)"
      | Gathered fold ->
          let made =
            match fold with
            | List_right | List_left -> "model.rows"
            | Array_right | Array_left -> "model.array"
            | Own_right -> "(List.foldr Link End model.rows)"
          in
          Printf.sprintf "%s (putRow model.selected) [] %s" (name_of_fold fold) made
    in
    Printf.sprintf
      {|module Main exposing (main)

import Array exposing (Array)
import Browser
import Html exposing (Html, button, div, li, ol, text, ul)
import Html.Events exposing (onClick)


type alias Model =
    { selected : Int, rows : List Int, array : Array Int, more : List Int }


type Msg
    = Select Int


type Chain a
    = End
    | Link a (Chain a)


%s


small : Int -> Bool
small row =
    let
        _ =
            Debug.log "kept" ()
    in
    modBy 3 row /= 0


viewRow : Int -> Int -> Html Msg
viewRow selected row =
    let
        _ =
            Debug.log "run" ()
    in
    li [] [ text (if selected == row then "on" else "off") ]


putRow : Int -> Int -> List (Html Msg) -> List (Html Msg)
putRow selected row rest =
    viewRow selected row :: rest


view : Model -> Html Msg
view model =
    div [] [ div [] [ %s ], ul [] (%s), ol [] (List.foldr (putRow model.selected) [] model.more) ]


main : Program () Model Msg
main =
    Browser.sandbox
        { init = { selected = 0, rows = List.range 1 %d, array = Array.fromList (List.range 1 %d), more = List.range 1 %d }
        , update = \(Select id) model -> { model | selected = id }
        , view = view
        }
|}
      chain_source
      (String.concat ", " (List.map (Printf.sprintf "button [ onClick (Select %d) ] []") clicks))
      rows count count count
  in
  Test.make ~name:"a selection runs the two rows it concerns and never makes the list again" ~count:60 ~print:program gen
    (fun ((source, count, clicks) as scenario) ->
      let everything = List.init count succ in
      let shown, sifted =
        match source with
        | As_it_is | Gathered (List_right | Array_right | Own_right) -> (everything, 0)
        | Gathered (List_left | Array_left) -> (List.rev everything, 0)
        | Small_ones -> (List.filter (fun row -> row mod 3 <> 0) everything, count)
      in
      let line runs selected =
        string_of_int runs ^ " "
        ^ String.concat "" (List.map (fun row -> Printf.sprintf "<li>%s</li>" (if row = selected then "on" else "off")) shown)
      in
      let _, lines =
        List.fold_left
          (fun (held, lines) selected ->
            let touched = List.filter (fun row -> row = held || row = selected) (shown @ everything) in
            let runs = if held = selected then 0 else List.length touched in
            (selected, line runs selected :: lines))
          (0, [ line (sifted + List.length shown + count) 0 ])
          clicks
      in
      let wanted = String.concat "\n" (List.rev lines) in
      let look =
        {|runs + " " + found(host, "ul").childNodes.map((row) => "<li>" + row.childNodes.map(({ text }) => text).join("") + "</li>").join("")|}
      in
      let actual = Dartea_test_delivery.printed_by ~program:(program scenario) ~stub:(Sample.runs_of ~look) in
      if String.equal wanted actual then true
      else Test.fail_reportf "expected:\n%s\nbut got:\n%s" wanted actual)

let suite =
  QCheck_ounit.to_ounit2_test_list
    [
      law_a_selection_touches_two_rows;
      law_any_fold_shows_what_it_builds;
      law_work_in_a_constant_is_done_once;
      law_rows_follow_every_message;
      law_a_wrapper_leaves_no_trace;
      law_a_row_runs_only_for_a_new_item;
    ]
