open QCheck2

let gen_scenario =
  let gen_condition = Gen.map2 (Printf.sprintf "modBy %d model.n == %d") (Gen.int_range 2 3) (Gen.int_range 0 1) in
  let gen_said = Gen.map (Printf.sprintf "\"%c\"") (Gen.char_range 'a' 'z') in
  let rec gen_subscription size =
    let decoder =
      Gen.oneof_weighted
        [
          (3, Gen.map (Printf.sprintf "(D.succeed (Heard %s))") gen_said);
          (1, Gen.return "(D.map Heard (D.field \"type\" D.string))");
          (1, Gen.return "(D.map Heard (D.field \"missing\" D.string))");
        ]
    in
    let one =
      Gen.oneof
        [
          Gen.map2 (Printf.sprintf "Events.%s %s") (Gen.oneof_list [ "onKeyDown"; "onKeyDown"; "onKeyUp"; "onClick"; "onMouseMove" ]) decoder;
          Gen.map (Printf.sprintf "Events.onResize (\\wide high -> Heard (%s ++ String.fromInt wide ++ String.fromInt high))") gen_said;
          Gen.map (Printf.sprintf "Events.onVisibilityChange (\\_ -> Heard %s)") gen_said;
          Gen.map2 (Printf.sprintf "Time.every %d (\\_ -> Heard %s)") (Gen.oneof_list [ 5; 7 ]) gen_said;
        ]
    in
    if size <= 0 then one
    else
      Gen.oneof_weighted
        [
          (4, one);
          (2, Gen.map2 (Printf.sprintf "(if %s then %s else Sub.none)") gen_condition (gen_subscription (size - 1)));
          (1, Gen.map (Printf.sprintf "Sub.map (\\msg -> Wrap msg) (%s)") (gen_subscription (size - 1)));
          (2, gen_batch (size - 1));
        ]
  and gen_batch size =
    Gen.map (fun all -> "Sub.batch [ " ^ String.concat ", " all ^ " ]") (Gen.list_size (Gen.int_range 0 4) (Gen.delay (fun () -> gen_subscription size)))
  in
  let gen_commands =
    Gen.map
      (fun delays ->
        "Cmd.batch [ "
        ^ String.concat ", " (List.map (fun delay -> Printf.sprintf "Task.attempt (\\_ -> Heard \"%d\") (Texture.load \"1x1@%d\")" delay delay) delays)
        ^ " ]")
      (Gen.map (List.sort_uniq (fun (_, one) (_, other) -> Int.compare one other)) (Gen.list_size (Gen.int_range 0 3) (Gen.pair (Gen.int_range 0 9) (Gen.oneof_list [ 5; 20; 35; 50 ])))
      |> Gen.map (List.sort (fun (one, _) (other, _) -> Int.compare one other))
      |> Gen.map (List.map snd))
  in
  let source subscriptions commands =
    Printf.sprintf
      {|module Main exposing (main)

import Browser
import Browser.Events as Events
import Html exposing (node, text)
import Html.Events exposing (onClick)
import Json.Decode as D
import Task
import Time
import WebGL.Texture as Texture


type alias Model =
    { n : Int, log : List String }


type Msg
    = Add
    | Heard String
    | Wrap Msg


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Add ->
            ( { model | n = model.n + 1 }, %s )

        Heard word ->
            ( { model | n = model.n + 1, log = word :: model.log }, Cmd.none )

        Wrap inner ->
            update inner { model | log = "(" :: model.log }


main : Program () Model Msg
main =
    Browser.element
        { init = \_ -> ( { n = 0, log = [] }, Cmd.none )
        , update = update
        , view = \model -> node "main" [] [ node "pre" [] [ text (String.join "," model.log) ], node "button" [ onClick Add ] [ text (String.fromInt model.n) ] ]
        , subscriptions = \model -> %s
        }
|}
      commands subscriptions
  in
  Gen.map2
    (fun source touches -> { Dartea_test_page_laws.source; touches })
    (Gen.map2 source (gen_batch 2) gen_commands)
    (Gen.list_size (Gen.int_range 1 8)
       (Gen.map
          (fun event -> { Dartea_test_page_laws.place = 0; event; settle = `Wait })
          (Gen.oneof_list [ "click"; "click"; "keydown"; "keydown"; "keyup"; "mousemove"; "resize"; "visibilitychange"; "tick5"; "tick7" ])))

let heard_by ~init ~subscriptions =
  Printf.sprintf
    {|module Main exposing (main)

import Browser
import Browser.Events as Events
import Html exposing (node, text)
import Json.Decode as D
import Task
import Time
import WebGL.Texture as Texture


type Msg
    = Heard String


main : Program () String Msg
main =
    Browser.element
        { init = \_ -> ( "", Cmd.batch [ %s ] )
        , update = \(Heard word) model -> ( model ++ word ++ ",", Cmd.none )
        , view = \model -> node "p" [] [ text model ]
        , subscriptions = \_ -> Sub.batch [ %s ]
        }
|}
    (String.concat ", " init) (String.concat ", " subscriptions)

let agrees ~wanted ~program ~stub =
  let actual = Dartea_test_delivery.printed_by ~program ~stub in
  if String.equal wanted actual then true else Test.fail_reportf "expected:\n%s\nbut got:\n%s" wanted actual

let law_every_subscription_hears =
  let program listeners =
    heard_by ~init:[]
      ~subscriptions:
        (List.mapi
           (fun at (source, route) ->
             let heard =
               match source with
               | `Event event -> Printf.sprintf "Events.%s (D.succeed (Heard \"%d\"))" event at
               | `Clock -> Printf.sprintf "Time.every 5 (\\_ -> Heard \"%d\")" at
             in
             match route with
             | `Direct -> heard
             | `Mapped -> Printf.sprintf "Sub.map (\\(Heard word) -> Heard (word ++ \"m\")) (%s)" heard)
           listeners)
  in
  let sources = [ `Event "onKeyDown"; `Event "onKeyUp"; `Clock ] in
  Test.make ~name:"every subscription of every application on the page hears its event" ~count:40 ~print:program
    (Gen.list_size (Gen.int_range 1 6) (Gen.pair (Gen.oneof_list sources) (Gen.oneof_list [ `Direct; `Mapped ])))
    (fun listeners ->
      let key source = match source with `Event event -> event | `Clock -> "tick" in
      let heard source =
        let words =
          List.mapi (fun at (held, route) -> (held, string_of_int at ^ match route with `Direct -> "," | `Mapped -> "m,")) listeners
          |> List.filter_map (fun (held, word) -> if String.equal (key held) (key source) then Some word else None)
        in
        String.concat "" (match source with `Clock -> words | `Event _ -> List.rev words)
      in
      let shown = String.concat "" (List.map heard sources) in
      let stub =
        Sample.dom
        ^ {|const hub = new Map();
document.addEventListener = (type, handler) => hub.set(type, [...(hub.get(type) ?? []), handler]);
document.removeEventListener = () => {};
const clocks = [];
globalThis.setInterval = (ring) => clocks.push(ring);
const one = await mounted();
const two = make("div");
globalThis.Dartea.Main.init({ node: two });
for (const type of ["keydown", "keyup"]) for (const handler of hub.get(type) ?? []) handler({ type });
for (const ring of clocks) ring();
await new Promise((settle) => setTimeout(settle, 40));
console.log([one, two].map(shown).join("|") + ".");
|}
      in
      agrees ~wanted:(shown ^ "|" ^ shown ^ ".") ~program:(program listeners) ~stub)

let law_a_clock_tells_the_time =
  let program routes =
    heard_by ~init:[]
      ~subscriptions:
        (List.map
           (fun route ->
             let heard = "Time.every 5 (\\at -> Heard (String.fromInt (Time.posixToMillis at)))" in
             match route with
             | `Direct -> heard
             | `Mapped -> Printf.sprintf "Sub.map (\\(Heard word) -> Heard (word ++ \"m\")) (%s)" heard)
           routes)
  in
  Test.make ~name:"every tick of a clock tells the time it rang at" ~count:40
    ~print:(fun (routes, times) -> program routes ^ String.concat " " (List.map string_of_int times))
    Gen.(
      pair
        (list_size (int_range 1 4) (oneof_list [ `Direct; `Mapped ]))
        (list_size (int_range 1 4) (int_range 0 4_000_000_000_000)))
    (fun (routes, times) ->
      let wanted =
        List.concat_map
          (fun time -> List.map (fun route -> string_of_int time ^ match route with `Direct -> "," | `Mapped -> "m,") routes)
          times
        |> String.concat ""
      in
      let stub =
        Sample.dom
        ^ Printf.sprintf
            {|const clocks = [];
globalThis.setInterval = (ring) => clocks.push(ring);
const host = await mounted();
for (const time of [%s]) {
  Date.now = () => time;
  for (const ring of clocks) ring();
}
await new Promise((settle) => setTimeout(settle, 40));
console.log(shown(host) + ".");
|}
            (String.concat ", " (List.map string_of_int times))
      in
      agrees ~wanted:(wanted ^ ".") ~program:(program routes) ~stub)

let law_a_batch_waits_for_nobody =
  let program commands =
    heard_by ~subscriptions:[]
      ~init:
        (List.mapi
           (fun at command ->
             match command with
             | `Now -> Printf.sprintf "Task.perform (\\_ -> Heard \"%d\") (Task.succeed ())" at
             | `After delay -> Printf.sprintf "Task.attempt (\\_ -> Heard \"%d\") (Texture.load \"%d\")" at delay)
           commands)
  in
  Test.make ~name:"commands of a batch answer in order at once and by their own time later" ~count:40 ~print:program
    (Gen.list_size (Gen.int_range 1 7)
       (Gen.oneof [ Gen.return `Now; Gen.map (fun delay -> `After delay) (Gen.int_range 1 5) ]))
    (fun commands ->
      let due = function `Now -> 0 | `After delay -> delay in
      let wanted =
        List.mapi (fun at command -> (due command, at)) commands
        |> List.sort (fun (one, first) (other, second) ->
               match Int.compare one other with 0 -> Int.compare first second | order -> order)
        |> List.map (fun (_, at) -> string_of_int at ^ ",")
        |> String.concat ""
      in
      let stub =
        Sample.dom
        ^ {|const later = [];
globalThis.Image = class {
  set src(address) { later.push({ due: Number(address), image: this }); }
};
const host = await mounted();
const paused = () => new Promise((settle) => setTimeout(settle, 5));
await paused();
for (const { image } of later.toSorted((one, other) => one.due - other.due)) {
  image.onerror();
  await paused();
}
await new Promise((settle) => setTimeout(settle, 40));
console.log(shown(host) + ".");
|}
      in
      agrees ~wanted:(wanted ^ ".") ~program:(program commands) ~stub)

let suite =
  Dartea_test_page_laws.against_elm
    [
      ("an application hears what Elm's application hears", `Paced, gen_scenario);
      ("two applications on a page hear what Elm's two hear", `Twice, gen_scenario);
    ]
  |> List.append [ law_every_subscription_hears; law_a_clock_tells_the_time; law_a_batch_waits_for_nobody ]
  |> QCheck_ounit.to_ounit2_test_list
