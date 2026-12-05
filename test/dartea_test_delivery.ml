open OUnit2

let source content = Project.Elm_file.of_path ~path:"Main.elm" content

let outcome_of ~entry content =
  let outcome =
    Dartea.Compiler.compile_modules ~entry
      (Project.Sources.of_list [ source content ])
  in
  match outcome.errors with
  | [] -> outcome
  | error :: _ ->
      assert_failure
        (Reporting.Report.to_string ~colours:false
           (Reporting.Sources.report
              (Reporting.Sources.of_list outcome.sources)
              error))

let delivered ?(size = Dartea.Delivery.Readable) ~delivery ~output outcome =
  Dartea.Delivery.produce ~delivery ~output ~size outcome

let refused ~delivery ~output outcome =
  match delivered ~delivery ~output outcome with
  | _ -> assert_failure "the delivery accepted the entry point"
  | exception Diagnostic.Failure.Found { problem; _ } -> problem
  | exception Reporting.Error.Found error ->
      assert_failure (Reporting.Error.show_problem error.problem)

let paths files =
  List.map (fun (file : Dartea.Delivery.file) -> file.path) files
  |> List.sort String.compare

let page : (module Dartea.Delivery.S) = (module Dartea.Delivery.Sandwich)
let script : (module Dartea.Delivery.S) = (module Dartea.Delivery.Script)

let test_esm_folder_is_one_file_per_module _ =
  let outcome = outcome_of ~entry:None Sample.starter in
  let files = delivered ~delivery:Dartea.Delivery.default ~output:"." outcome in
  assert_equal ~printer:Sample.names
    (List.map
       (fun (module_name, _) -> "./" ^ Codegen_js.Of_optimized.module_file module_name)
       (Sample.delivered ~delivery:Dartea.Delivery.default outcome)
    |> List.sort String.compare)
    (paths files);
  List.iter2
    (fun (module_name, source) (file : Dartea.Delivery.file) ->
      assert_equal ~printer:Fun.id ~msg:module_name source file.content)
    (Sample.delivered ~delivery:Dartea.Delivery.default outcome)
    (List.filter
       (fun (file : Dartea.Delivery.file) ->
         not
           (String.equal file.path ("./" ^ Dartea.Delivery.licence_file)))
       files)

let test_a_page_is_one_file _ =
  let outcome = outcome_of ~entry:(Some "Main") Sample.program in
  assert_equal ~printer:Sample.names [ "build/index.html" ]
    (paths (delivered ~delivery:page ~output:"build/index.html" outcome));
  assert_equal ~printer:Sample.names
    [ "build/dartea.LICENSE.txt"; "build/main.js" ]
    (paths (delivered ~delivery:script ~output:"build/main.js" outcome))

let written directory (file : Dartea.Delivery.file) =
  Sample.written ~folder:directory ~path:file.path file.content

let printed ~outcome ~stub =
  let run size =
    let directory = Sample.folder () in
    List.iter (written directory)
      (delivered ~size ~delivery:script ~output:"build/main.js" outcome);
    Sample.written
      ~folder:(Filename.concat directory "build")
      ~path:"stub.mjs" stub;
    let command =
      Printf.sprintf "cd %s && node stub.mjs 2>&1"
        (Filename.quote (Filename.concat directory "build"))
    in
    let channel = Unix.open_process_in command in
    let printed = Node_runner.read_all channel in
    let (_ : Unix.process_status) = Unix.close_process_in channel in
    String.trim printed
  in
  let readable = run Readable in
  assert_equal ~printer:Fun.id ~msg:"the minified script prints the same" readable (run Minified);
  readable

let printed_by ~program ~stub =
  printed ~outcome:(outcome_of ~entry:(Some "Main") program) ~stub

let printed_from ~folder ~stub =
  printed
    ~outcome:
      (Sample.compiled_in ~entry:(Some "Main")
         (Filename.concat Sample.playground_root folder))
    ~stub

let test_the_real_todomvc_runs _ =
  assert_equal ~printer:Fun.id
    "Elm • TodoMVC | added milk / cat | edited kefir / cat | left cat / All \
     | 1 item left"
    (printed_from ~folder:"todomvc" ~stub:Sample.todomvc_stub)

let test_typing_reaches_the_model _ =
  assert_equal ~printer:Fun.id
    {|<ok> -> <ok!> (stopped 1, prevented 1, value "ok!")|}
    (printed_by ~program:Sample.typing_program ~stub:Sample.typing_stub)

let test_the_counter_reacts_to_a_click _ =
  assert_equal ~printer:Fun.id
    "+0 -> +2 (created 0, replaced 0, same node true)"
    (printed_by ~program:Sample.program ~stub:Sample.dom_stub)

let test_mapped_messages_reach_the_model _ =
  assert_equal ~printer:Fun.id
    "pokepokeattr[L0RAL4] (created 0 , same buttons true )"
    (printed_by ~program:Sample.mapped_program ~stub:Sample.mapped_stub)

let test_a_point_change_writes_once _ =
  assert_equal ~printer:Fun.id
    {|bump 0/0/0/1 | paint 0/1/0/0 | strip 0/0/1/0 | "bps1"|}
    (printed_by ~program:Sample.counted_program ~stub:Sample.counted_stub)

let test_tasks_run_in_order _ =
  assert_equal ~printer:Fun.id "ok:ab!recovered err:boom ok:123"
    (printed_by ~program:Sample.task_program ~stub:Sample.task_stub)

let test_a_mapped_command_keeps_its_tagger _ =
  assert_equal ~printer:Fun.id "ok:one err:two"
    (printed_by ~program:Sample.mapped_command_program ~stub:Sample.task_stub)

let test_a_subscription_outlives_updates _ =
  assert_equal ~printer:Fun.id
    "timers 1 | ticks 2 | still 1 | after stop 0 | silent 2"
    (printed_by ~program:Sample.ticking_program ~stub:Sample.ticking_stub)

let test_a_subscription_uses_its_latest_tagger _ =
  assert_equal ~printer:Fun.id "1 3 13 33 | timers 1 | keys 1"
    (printed_by ~program:Sample.latest_program ~stub:Sample.latest_stub)

let test_ports_carry_both_ways _ =
  assert_equal ~printer:Fun.id
    {|sendfromJsmore | outgoing ["out:fromJs"]|}
    (printed_by ~program:Sample.port_program ~stub:Sample.port_stub)

let test_guards_stay_silent_like_elm _ =
  assert_equal ~printer:Fun.id
    {|script p | svg http://www.w3.org/2000/svg | xlink http://www.w3.org/1999/xlink #icon | viewBox undefined | hrefs ["","","","","/safe"] | onclick {"data-onclick":"boom()"} | innerHTML "<b>"|}
    (printed_by ~program:Sample.guarded_program ~stub:Sample.guarded_stub)

let test_lazy_skips_an_unchanged_subtree _ =
  assert_equal ~printer:Fun.id
    "br1-!-!2-!23-!234-!2345-!23456-!234567-!2345678 (skipped 0, recomputed 8)"
    (printed_by ~program:Sample.lazy_program ~stub:Sample.lazy_stub)

let test_a_mapped_subtree_survives_being_replaced _ =
  assert_equal ~printer:Fun.id "flipblock[PP]"
    (printed_by ~program:Sample.reshaped_program ~stub:Sample.reshaped_stub)

let test_keyed_list_moves_nodes_instead_of_making_them _ =
  assert_equal ~printer:Fun.id
    "-10,1,2,3,4,5,6,7,8,9,10 (created 1, kept true) -> \
     10,9,8,7,6,5,4,3,2,1,-10 (created 0, kept true)"
    (printed_by ~program:Sample.keyed_program ~stub:Sample.keyed_stub)

let test_a_case_patches_the_row_it_already_drew _ =
  assert_equal ~printer:Fun.id
    "node running:agent-1работает,node needs-you:agent-2ждёт тебя | node \
     queued:agent-1в очереди,:down2 | node done:agent-1готово,node \
     running:agent-2работает | node needs-you:agent-1ждёт тебя,node \
     queued:agent-2в очереди | :down1,node done:agent-2готово | node \
     running:agent-1работает,node needs-you:agent-2ждёт тебя (replaced 0, \
     kept true)"
    (printed_by ~program:Sample.forms_program ~stub:Sample.forms_stub)

let test_a_handler_sees_what_the_element_did_first _ =
  assert_equal ~printer:Fun.id
    "тест 0 | focused 0 | focused 1 (heard 1, escaped 0, stopped 1)"
    (printed_by ~program:Sample.shadowed_program ~stub:Sample.shadowed_stub)

let test_value_lands_on_the_property _ =
  assert_equal ~printer:Fun.id
    {|property "3", attribute undefined, class "wrap"|}
    (printed_by ~program:Sample.field_program ~stub:Sample.property_stub)

let classes_program = {|module Main exposing (main)

import Browser
import Html exposing (Html, button, div)
import Html.Attributes exposing (attribute, class, classList, property)
import Html.Events exposing (onClick)
import Json.Encode
import Svg
import Svg.Attributes


type Msg
    = Bump


view : Int -> Html Msg
view model =
    let
        odd =
            modBy 2 model == 1
    in
    div []
        [ button [ onClick Bump ] []
        , div [ class "a", class "b" ] []
        , div [ class "a", classList [ ( "b", True ), ( "c", False ) ] ] []
        , div [ class "a", class (if odd then "on" else "off") ] []
        , div [ attribute "class" "a", attribute "class" "b" ] []
        , div [ property "className" (Json.Encode.string "a"), class "b" ] []
        , div (if odd then [ class "a", class "b" ] else [ class "c" ]) []
        , div ([ class "a" ] ++ (if odd then [ class "b" ] else [])) []
        , div [ class "a", classList [ ( "on", odd ) ] ] []
        , div [ class "", class "b" ] []
        , div [ class "a", attribute "class" "b" ] []
        , div [ attribute "class" "b", class "a" ] []
        , Svg.svg [ Svg.Attributes.class "a", Svg.Attributes.class (if odd then "on" else "off") ] []
        ]


main : Program () Int Msg
main =
    Browser.sandbox { init = 0, update = \_ model -> model + 1, view = view }
|}

let classes_stub =
  Sample.dom
  ^ {|const host = await mounted();
const seen = () =>
  [...tagged(host, "div").slice(1), found(host, "svg")]
    .map((node) => JSON.stringify(node.attributes.class))
    .join(" ");
const steps = [seen()];
for (let step = 0; step < 2; step += 1) {
  fired(found(host, "button"), "click");
  steps.push(seen());
}
console.log(steps.join(" | "));
|}

let test_class_attributes_merge_like_elm _ =
  assert_equal ~printer:Fun.id
    {|"a b" "a b" "a off" "a b" "a b" "c" "a" "a " "b" "b" "a" "a off" | "a b" "a b" "a on" "a b" "a b" "a b" "a b" "a on" "b" "b" "a" "a on" | "a b" "a b" "a off" "a b" "a b" "c" "a" "a " "b" "b" "a" "a off"|}
    (printed_by ~program:classes_program ~stub:classes_stub)

let twin_branches_program = {|module Main exposing (main)

import Browser
import Html exposing (Html, button, div, p, text)
import Html.Attributes exposing (class, classList)
import Html.Events exposing (onClick)


type Msg
    = Bump


view : Int -> Html Msg
view model =
    div []
        [ button [ onClick Bump ] []
        , if model == 1 then
            p [] [ text (String.fromInt 5) ]

          else
            p [] [ text (String.fromInt 6) ]
        , if model == 1 then
            p [ classList [], class "b" ] []

          else
            p [ class "a", classList [] ] []
        ]


main : Program () Int Msg
main =
    Browser.sandbox { init = 0, update = \_ model -> model + 1, view = view }
|}

let twin_branches_stub =
  Sample.dom
  ^ {|const host = await mounted();
const seen = () =>
  tagged(host, "p").map((node) => shown(node) + JSON.stringify(node.attributes.class ?? "")).join(" ");
const steps = [seen()];
for (let step = 0; step < 2; step += 1) {
  fired(found(host, "button"), "click");
  steps.push(seen());
}
console.log(steps.join(" | "));
|}

let test_twin_branches_each_draw_their_own_values _ =
  assert_equal ~printer:Fun.id
    {|6"" "a " | 5"" "b" | 6"" "a "|}
    (printed_by ~program:twin_branches_program ~stub:twin_branches_stub)

let test_browser_needs_an_entry _ =
  match
    refused ~delivery:page ~output:"index.html"
      (outcome_of ~entry:None Sample.program)
  with
  | Delivery_needs_entry { delivery } ->
      assert_equal ~printer:Fun.id "page" delivery
  | problem -> assert_failure (Diagnostic.Project_error.show problem)

let test_browser_needs_an_exposed_entry _ =
  let hidden = {|module Main exposing (other)


other : Int
other =
    1


main : String
main =
    "hi"
|} in
  match refused ~delivery:page ~output:"index.html"
      (outcome_of ~entry:(Some "Main") hidden) with
  | Entry_not_exposed { delivery; module_name; declaration } ->
      assert_equal ~printer:Fun.id "page" delivery;
      assert_equal ~printer:Fun.id "Main" module_name;
      assert_equal ~printer:Fun.id "main" declaration
  | problem -> assert_failure (Diagnostic.Project_error.show problem)

let test_browser_needs_a_view_or_a_program _ =
  match
    refused ~delivery:page ~output:"index.html"
      (outcome_of ~entry:(Some "Main") Sample.starter)
  with
  | Bad_entry { expected; found; _ } ->
      assert_equal ~printer:Fun.id "Html, Svg, and Programs" expected;
      assert_equal ~printer:Fun.id "String" found
  | problem -> assert_failure (Diagnostic.Project_error.show problem)

let deep_loop_program =
  {|module Main exposing (main)

import Browser
import Html exposing (Html, text)


count : Int -> String
count total =
    let
        loop left acc =
            if left == 0 then
                String.fromInt acc

            else
                loop (left - 1) (acc + 1)
    in
    loop total 0


view : Int -> Html msg
view total =
    text (count total)


main : Program () Int msg
main =
    Browser.sandbox { init = 200000, update = \_ model -> model, view = view }
|}

let deep_loop_stub =
  Sample.dom
  ^ {|const host = await mounted();
console.log(host.childNodes[0].text);
|}

let test_a_let_bound_loop_runs_in_constant_stack _ =
  assert_equal ~printer:Fun.id "200000"
    (printed_by ~program:deep_loop_program ~stub:deep_loop_stub)

let aimed_rows_program =
  {|module Main exposing (main)

import Browser
import Html exposing (Html, button, div, li, text, ul)
import Html.Events exposing (onClick)


type Msg
    = Pick Int


viewRow : Int -> Int -> Html Msg
viewRow selected id =
    li []
        [ text
            (if selected == id then
                "on"

             else
                "off"
            )
        ]


view : Int -> Html Msg
view model =
    div []
        [ button [ onClick (Pick 3) ] []
        , ul [] (List.map (viewRow model) (List.range 1 5))
        ]


main : Program () Int Msg
main =
    Browser.sandbox { init = 1, update = \(Pick id) _ -> id, view = view }
|}

let aimed_rows_stub =
  Sample.dom
  ^ {|const host = await mounted();
const texts = (node) =>
  node.tag === undefined ? node.text : node.childNodes.map(texts).join("");
const list = found(host, "ul");
const before = texts(list);
written = 0;
fired(found(host, "button"), "click");
await new Promise((settle) => setTimeout(settle));
console.log(before + " -> " + texts(list) + " writes " + written);
|}

let test_a_selection_touches_two_rows _ =
  assert_equal ~printer:Fun.id "onoffoffoffoff -> offoffonoffoff writes 2"
    (printed_by ~program:aimed_rows_program ~stub:aimed_rows_stub)

let counted_rows_stub =
  Sample.dom
  ^ {|const print = console.log;
let made = 0;
console.log = () => { made += 1; };
const host = await mounted();
const texts = (node) =>
  node.tag === undefined ? node.text : node.childNodes.map(texts).join("");
const list = found(host, "ul");
const before = texts(list);
made = 0;
fired(found(host, "button"), "click");
await new Promise((settle) => setTimeout(settle));
print(before + " -> " + texts(list) + " rows " + made);
|}

let selection_program ~row ~rows =
  {|module Main exposing (main)

import Browser
import Html exposing (Html, button, div, li, text, ul)
import Html.Events exposing (onClick)


type alias Model =
    { chosen : Int, clicks : Int, names : List String }


type Msg
    = Pick Int

|}
  ^ row
  ^ {|

view : Model -> Html Msg
view model =
|}
  ^ rows
  ^ {|


main : Program () Model Msg
main =
    Browser.sandbox
        { init = { chosen = 0, clicks = 0, names = [ "a", "b", "c", "d", "e" ] }
        , update = \(Pick index) model -> { model | chosen = index, clicks = model.clicks + 1 }
        , view = view
        }
|}

let closure_rows ~items ~extra =
  {|    let
        option index name =
            let
                _ =
                    Debug.log "row" index
            in
            li []
                [ text
                    (if index == model.chosen then
                        name

                     else
                        "-"
                    )
                |}
  ^ extra
  ^ {|
                ]
    in
    div [] [ button [ onClick (Pick 3) ] [], ul [] (List.indexedMap option |}
  ^ items
  ^ ") ]"

let test_a_closure_selection_makes_two_rows _ =
  assert_equal ~printer:Fun.id "a---- -> ---d- rows 2"
    (printed_by
       ~program:(selection_program ~row:"" ~rows:(closure_rows ~items:"model.names" ~extra:""))
       ~stub:counted_rows_stub)

let field_row =
  {|viewRow : Model -> Int -> String -> Html Msg
viewRow model index name =
    let
        _ =
            Debug.log "row" index
    in
    li []
        [ text
            (if model.chosen == index then
                name

             else
                "-"
            )
        ]
|}

let test_a_selection_through_a_field_makes_two_rows _ =
  assert_equal ~printer:Fun.id "a---- -> ---d- rows 2"
    (printed_by
       ~program:
         (selection_program ~row:field_row
            ~rows:
              {|    div [] [ button [ onClick (Pick 3) ] [], ul [] (List.indexedMap (viewRow model) model.names) ]|})
       ~stub:counted_rows_stub)

let compared_row ~signature ~params ~compared =
  {|viewRow : Model -> |}
  ^ signature
  ^ {| -> Html Msg
viewRow model |}
  ^ params
  ^ {| =
    let
        _ =
            Debug.log "row" name
    in
    li []
        [ text
            (if |}
  ^ compared
  ^ {| then
                name

             else
                "-"
            )
        ]
|}

let test_a_selection_against_just_makes_two_rows _ =
  assert_equal ~printer:Fun.id "a---- -> ---d- rows 2"
    (printed_by
       ~program:
         (selection_program
            ~row:
              (compared_row ~signature:"String" ~params:"name"
                 ~compared:"List.head (List.drop model.chosen model.names) == Just name")
            ~rows:{|    div [] [ button [ onClick (Pick 3) ] [], ul [] (List.map (viewRow model) model.names) ]|})
       ~stub:counted_rows_stub)

let test_a_selection_by_a_function_makes_two_rows _ =
  assert_equal ~printer:Fun.id "a---- -> ---d- rows 2"
    (printed_by
       ~program:
         (selection_program
            ~row:
              (compared_row ~signature:"Int -> String" ~params:"index name"
                 ~compared:"index == modBy 5 model.chosen")
            ~rows:
              {|    div [] [ button [ onClick (Pick 3) ] [], ul [] (List.indexedMap (viewRow model) model.names) ]|})
       ~stub:counted_rows_stub)

let test_a_selection_inside_a_helper_makes_two_rows _ =
  assert_equal ~printer:Fun.id "*abcde -> abc*de rows 2"
    (printed_by
       ~program:
         (selection_program ~row:""
            ~rows:
              {|    let
        tag index =
            if model.chosen == index then
                "*"

            else
                ""

        option index name =
            let
                _ =
                    Debug.log "row" name
            in
            li [] [ text (tag index ++ name) ]
    in
    div [] [ button [ onClick (Pick 3) ] [], ul [] (List.indexedMap option model.names) ]|})
       ~stub:counted_rows_stub)

let split_program =
  {|module Main exposing (main)

import Browser
import Html exposing (Html, button, div, text)
import Html.Events exposing (onClick)
import Html.Split


type alias Model =
    { open : Bool, name : String }


type Msg
    = Open


shout : String -> String
shout name =
    String.toUpper name ++ "!"


settings : String -> Html Msg
settings name =
    div [] [ text ("settings of " ++ shout name) ]


view : Model -> Html Msg
view model =
    div []
        [ button [ onClick Open ] [ text "open" ]
        , if model.open then
            Html.Split.view (text "loading") settings model.name

          else
            text "home"
        ]


main : Program () Model Msg
main =
    Browser.sandbox { init = { open = False, name = "ann" }, update = \Open model -> { model | open = True }, view = view }
|}

let split_stub =
  Sample.dom
  ^ {|document.baseURI = import.meta.url;
const host = await mounted();
const texts = (node) =>
  node.tag === undefined ? node.text : node.childNodes.map(texts).join("");
const before = texts(host);
fired(found(host, "button"), "click");
await Promise.resolve();
const waiting = texts(host);
await new Promise((settle) => setTimeout(settle, 100));
console.log(before + " | " + waiting + " | " + texts(host));
|}

let test_a_split_screen_loads_on_demand _ =
  assert_equal ~printer:Fun.id "openhome | openloading | opensettings of ANN!"
    (printed_by ~program:split_program ~stub:split_stub)

let test_a_split_page_writes_its_chunk_beside _ =
  assert_equal ~printer:Sample.names [ "build/index.Main.settings.js"; "build/index.html" ]
    (paths
       (delivered ~delivery:page ~output:"build/index.html"
          (outcome_of ~entry:(Some "Main") split_program)))

let constructor_split_outcome () =
  let outcome =
    Dartea.Compiler.compile_modules ~entry:(Some "Main")
      (Project.Sources.of_list
         [
           Project.Elm_file.of_path ~path:"Widget.elm"
             {|module Widget exposing (Widget(..), title)


type Widget
    = Input String
    | Editor Int String


title : Widget -> String
title widget =
    case widget of
        Input label ->
            "input " ++ label

        Editor size label ->
            "editor " ++ String.fromInt size ++ " " ++ label
|};
           source
             {|module Main exposing (main)

import Browser
import Html exposing (Html, button, div, text)
import Html.Events exposing (onClick)
import Html.Split
import Widget exposing (Widget(..))


type Msg
    = Open


queue : String -> Html Msg
queue name =
    div [] [ text (Widget.title (Input name) ++ ", " ++ Widget.title (Editor 2 name) ++ marked [ Input name, Editor 1 name ]) ]


marked : List Widget -> String
marked widgets =
    let
        editing widget =
            case widget of
                Editor _ _ ->
                    True

                _ ->
                    False
    in
    if List.any editing widgets then
        "."

    else
        ""


view : Bool -> Html Msg
view open =
    div []
        [ button [ onClick Open ] [ text "open" ]
        , if open then
            Html.Split.view (text "loading") queue "ann"

          else
            text (Widget.title (Input "home"))
        ]


main : Program () Bool Msg
main =
    Browser.sandbox { init = False, update = \Open _ -> True, view = view }
|};
         ])
  in
  match outcome.errors with
  | [] -> outcome
  | error :: _ ->
      assert_failure
        (Reporting.Report.to_string ~colours:false
           (Reporting.Sources.report (Reporting.Sources.of_list outcome.sources) error))

let test_a_constructor_built_only_in_a_chunk_arrives _ =
  assert_equal ~printer:Fun.id "openinput home | openloading | openinput ann, editor 2 ann."
    (printed ~outcome:(constructor_split_outcome ()) ~stub:split_stub)

let lazy_split_program =
  {|module Main exposing (main)

import Browser
import Html exposing (Html, button, div, li, text, ul)
import Html.Events exposing (onClick)
import Html.Lazy
import Html.Split


type Msg
    = Open


settings : Int -> Html Msg
settings count =
    text ("settings " ++ String.fromInt count)


body : Bool -> Html Msg
body open =
    if open then
        ul [] (List.map (\count -> li [] [ Html.Split.view (text "loading") settings count ]) [ 1, 2 ])

    else
        text "home"


main : Program () Bool Msg
main =
    Browser.sandbox
        { init = False
        , update = \Open _ -> True
        , view = \open -> div [] [ button [ onClick Open ] [ text "open" ], Html.Lazy.lazy body open ]
        }
|}

let test_a_split_screen_under_lazy_still_arrives _ =
  assert_equal ~printer:Fun.id "openhome | openloadingloading | opensettings 1settings 2"
    (printed_by ~program:lazy_split_program ~stub:split_stub)

let test_a_split_screen_is_its_own_file _ =
  let files =
    delivered ~delivery:script ~output:"build/main.js"
      (outcome_of ~entry:(Some "Main") split_program)
  in
  let content path =
    List.find_map
      (fun (file : Dartea.Delivery.file) -> if String.equal file.path path then Some file.content else None)
      files
    |> Option.value ~default:""
  in
  let holds text content =
    match Str.search_forward (Str.regexp_string text) content 0 with
    | _ -> "has " ^ text
    | exception Not_found -> "lacks " ^ text
  in
  assert_equal ~printer:Fun.id
    "build/dartea.LICENSE.txt, build/main.Main.settings.js, build/main.js | main lacks settings of | chunk has settings of | main lacks toUpper | chunk has toUpper"
    (String.concat ", " (paths files)
    ^ " | main " ^ holds "settings of" (content "build/main.js")
    ^ " | chunk " ^ holds "settings of" (content "build/main.Main.settings.js")
    ^ " | main " ^ holds "toUpper" (content "build/main.js")
    ^ " | chunk " ^ holds "toUpper" (content "build/main.Main.settings.js"))

let test_a_rebuilt_list_makes_two_rows _ =
  assert_equal ~printer:Fun.id "a---- -> ---d- rows 2"
    (printed_by
       ~program:
         (selection_program ~row:""
            ~rows:(closure_rows ~items:"(List.take 5 model.names)" ~extra:""))
       ~stub:counted_rows_stub)

let test_a_selection_read_elsewhere_redraws_every_row _ =
  assert_equal ~printer:Fun.id "a0-0-0-0-0 -> -3-3-3d3-3 rows 5"
    (printed_by
       ~program:
         (selection_program ~row:""
            ~rows:
              (closure_rows ~items:"model.names"
                 ~extra:", text (String.fromInt model.chosen)"))
       ~stub:counted_rows_stub)

let svg_program = {|module Main exposing (main)

import Browser
import Html exposing (Html, div)
import Svg exposing (circle, svg)
import Svg.Attributes exposing (cx, fill, from, r, xlinkHref)


view : Int -> Html ()
view model =
    div []
        [ svg [ Svg.Attributes.width "40" ]
            [ circle [ cx "20", r (String.fromInt model), fill "red" ] []
            , Svg.a [ xlinkHref "javascript:alert(1)", from " java script:x" ] []
            ]
        ]


main : Program () Int ()
main =
    Browser.sandbox { init = 7, update = \_ model -> model, view = view }
|}

let svg_stub =
  Sample.dom
  ^ {|const host = await mounted();
const circle = found(host, "circle");
const link = found(host, "a");
console.log(
  [
    found(host, "svg").namespace,
    circle.namespace,
    circle.attributes.r,
    circle.attributes.fill,
    JSON.stringify(link.attributes["xlink:href"]),
    JSON.stringify(link.attributes.from),
  ].join(" "),
);
|}

let test_svg_lands_in_its_namespace _ =
  assert_equal ~printer:Fun.id
    {|http://www.w3.org/2000/svg http://www.w3.org/2000/svg 7 red "" ""|}
    (printed_by ~program:svg_program ~stub:svg_stub)

let random_program = {|module Main exposing (main)

import Browser
import Html exposing (Html, text)
import Random


type Msg
    = Rolled (List Int)


dice : Random.Generator (List Int)
dice =
    Random.list 30 (Random.int 1 6)


update : Msg -> List (List Int) -> ( List (List Int), Cmd Msg )
update msg model =
    case msg of
        Rolled roll ->
            ( model ++ [ roll ]
            , if List.length model < 2 then Random.generate Rolled dice else Cmd.none
            )


view : List (List Int) -> Html Msg
view model =
    let
        seeded =
            Tuple.first (Random.step dice (Random.initialSeed 42))

        inRange =
            List.all (\roll -> List.length roll == 30 && List.all (\n -> n >= 1 && n <= 6) roll) model
    in
    text
        (String.join " "
            [ "rolls " ++ String.fromInt (List.length model)
            , if inRange then "in range" else "out of range"
            , if List.head model == Just seeded then "seeded by the clock" else "seeded elsewhere"
            , case model of
                one :: two :: three :: _ ->
                    if one /= two && two /= three then "advancing" else "repeating"

                _ ->
                    "short"
            ]
        )


main : Program () (List (List Int)) Msg
main =
    Browser.element
        { init = \_ -> ( [], Random.generate Rolled dice )
        , view = view
        , update = update
        , subscriptions = \_ -> Sub.none
        }
|}

let random_stub =
  Sample.dom
  ^ {|Date.now = () => 42;
const host = await mounted();
await new Promise((settle) => setTimeout(settle));
console.log(shown(host));
|}

let test_random_commands_share_one_seed _ =
  assert_equal ~printer:Fun.id
    "rolls 3 in range seeded by the clock advancing"
    (printed_by ~program:random_program ~stub:random_stub)

let still_stub =
  Sample.dom
  ^ {|const host = await mounted();
console.log(shown(host) + " " + (found(host, "circle")?.namespace ?? "no svg"));
|}

let test_a_view_is_a_page _ =
  assert_equal ~printer:Fun.id "Hello! no svg"
    (printed_by
       ~program:
         {|module Main exposing (main)

import Html exposing (div, text)


main =
    div [] [ text "Hello!" ]
|}
       ~stub:still_stub)

let test_an_svg_is_a_page _ =
  assert_equal ~printer:Fun.id "http://www.w3.org/2000/svg"
    (printed_by
       ~program:
         {|module Main exposing (main)

import Svg exposing (circle, svg)
import Svg.Attributes exposing (r)


main : Svg.Svg msg
main =
    svg [] [ circle [ r "4" ] [] ]
|}
       ~stub:still_stub)

let file_program = {|module Main exposing (main)

import Browser
import File exposing (File)
import Html exposing (Html, text)
import Json.Decode as Decode
import Time


view : String -> Html ()
view model =
    text model


shown : Decode.Value -> String
shown flags =
    case Decode.decodeValue (Decode.field "file" File.decoder) flags of
        Ok file ->
            String.join " "
                [ File.name file
                , File.mime file
                , String.fromInt (File.size file)
                , String.fromInt (Time.posixToMillis (File.lastModified file))
                , case Decode.decodeValue File.decoder (Decode.field "file" Decode.value |> always flags) of
                    Ok _ ->
                        "an object is a file"

                    Err error ->
                        Decode.errorToString error |> String.lines |> List.reverse |> List.head |> Maybe.withDefault ""
                ]

        Err error ->
            Decode.errorToString error


main : Program Decode.Value String ()
main =
    Browser.element
        { init = \flags -> ( shown flags, Cmd.none )
        , view = view
        , update = \_ model -> ( model, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }
|}

let file_stub =
  Sample.dom
  ^ {|const host = await launched({
  file: new File(["hello"], "note.txt", { type: "text/plain", lastModified: 1234 }),
});
console.log(shown(host));
|}

let test_a_file_comes_in_through_flags _ =
  assert_equal ~printer:Fun.id "note.txt text/plain 5 1234 Expecting a FILE"
    (printed_by ~program:file_program ~stub:file_stub)

let suite =
  [
    "a_file_comes_in_through_flags" >:: test_a_file_comes_in_through_flags;
    "a_view_is_a_page" >:: test_a_view_is_a_page;
    "an_svg_is_a_page" >:: test_an_svg_is_a_page;
    "random_commands_share_one_seed" >:: test_random_commands_share_one_seed;
    "svg_lands_in_its_namespace" >:: test_svg_lands_in_its_namespace;
    "esm_folder_is_one_file_per_module"
    >:: test_esm_folder_is_one_file_per_module;
    "a_page_is_one_file" >:: test_a_page_is_one_file;
    "the_counter_reacts_to_a_click" >:: test_the_counter_reacts_to_a_click;
    "typing_reaches_the_model" >:: test_typing_reaches_the_model;
    "mapped_messages_reach_the_model" >:: test_mapped_messages_reach_the_model;
    "a_point_change_writes_once" >:: test_a_point_change_writes_once;
    "tasks_run_in_order" >:: test_tasks_run_in_order;
    "ports_carry_both_ways" >:: test_ports_carry_both_ways;
    "a_subscription_uses_its_latest_tagger"
    >:: test_a_subscription_uses_its_latest_tagger;
    "a_subscription_outlives_updates" >:: test_a_subscription_outlives_updates;
    "a_mapped_command_keeps_its_tagger"
    >:: test_a_mapped_command_keeps_its_tagger;
    "guards_stay_silent_like_elm" >:: test_guards_stay_silent_like_elm;
    "the_real_todomvc_runs" >:: test_the_real_todomvc_runs;
    "the_real_todomvc_runs" >:: test_the_real_todomvc_runs;
    "a_let_bound_loop_runs_in_constant_stack"
    >:: test_a_let_bound_loop_runs_in_constant_stack;
    "a_selection_touches_two_rows" >:: test_a_selection_touches_two_rows;
    "a_closure_selection_makes_two_rows" >:: test_a_closure_selection_makes_two_rows;
    "a_selection_through_a_field_makes_two_rows"
    >:: test_a_selection_through_a_field_makes_two_rows;
    "a_rebuilt_list_makes_two_rows" >:: test_a_rebuilt_list_makes_two_rows;
    "a_split_screen_loads_on_demand" >:: test_a_split_screen_loads_on_demand;
    "a_split_screen_is_its_own_file" >:: test_a_split_screen_is_its_own_file;
    "a_split_page_writes_its_chunk_beside" >:: test_a_split_page_writes_its_chunk_beside;
    "a_constructor_built_only_in_a_chunk_arrives" >:: test_a_constructor_built_only_in_a_chunk_arrives;
    "a_split_screen_under_lazy_still_arrives" >:: test_a_split_screen_under_lazy_still_arrives;
    "a_selection_inside_a_helper_makes_two_rows" >:: test_a_selection_inside_a_helper_makes_two_rows;
    "a_selection_against_just_makes_two_rows" >:: test_a_selection_against_just_makes_two_rows;
    "a_selection_by_a_function_makes_two_rows" >:: test_a_selection_by_a_function_makes_two_rows;
    "a_selection_read_elsewhere_redraws_every_row"
    >:: test_a_selection_read_elsewhere_redraws_every_row;
    "lazy_skips_an_unchanged_subtree" >:: test_lazy_skips_an_unchanged_subtree;
    "a_mapped_subtree_survives_being_replaced"
    >:: test_a_mapped_subtree_survives_being_replaced;
    "keyed_list_moves_nodes_instead_of_making_them"
    >:: test_keyed_list_moves_nodes_instead_of_making_them;
    "a_case_patches_the_row_it_already_drew"
    >:: test_a_case_patches_the_row_it_already_drew;
    "a_handler_sees_what_the_element_did_first"
    >:: test_a_handler_sees_what_the_element_did_first;
    "value_lands_on_the_property" >:: test_value_lands_on_the_property;
    "class_attributes_merge_like_elm" >:: test_class_attributes_merge_like_elm;
    "twin_branches_each_draw_their_own_values" >:: test_twin_branches_each_draw_their_own_values;
    "browser_needs_an_entry" >:: test_browser_needs_an_entry;
    "browser_needs_an_exposed_entry" >:: test_browser_needs_an_exposed_entry;
    "browser_needs_a_view_or_a_program" >:: test_browser_needs_a_view_or_a_program;
  ]
