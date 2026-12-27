open QCheck2

type touch = { place : int; event : string; settle : [ `Wait | `Hurry ] }
type scenario = { source : string; touches : touch list }

let gen_word = Gen.oneof_list [ "\"\""; "\"ab\""; "\"a b\""; "\"é<&\\\"\""; "model.word"; "String.fromInt model.n" ]

let gen_condition =
  Gen.oneof
    [
      Gen.map (Printf.sprintf "model.n > %d") (Gen.int_range 0 6);
      Gen.map2 (Printf.sprintf "modBy %d model.n == %d") (Gen.int_range 2 4) (Gen.int_range 0 2);
      Gen.map (Printf.sprintf "model.word == %s") (Gen.oneof_list [ "\"ab\""; "\"\"" ]);
      Gen.oneof_list [ "True"; "False"; "model.open" ];
    ]

let rec gen_message size =
  let plain =
    Gen.oneof
      [
        Gen.map (Printf.sprintf "(Add %d)") (Gen.int_range 1 5);
        Gen.map (Printf.sprintf "(Word (%s))") gen_word;
        Gen.oneof_list [ "Flip"; "(Add model.n)" ];
      ]
  in
  if size <= 0 then plain
  else Gen.oneof_weighted [ (4, plain); (1, Gen.map (Printf.sprintf "(Wrap %s)") (gen_message (size - 1))) ]

let gen_attribute ~classes =
  let message = gen_message 1 in
  let event = Gen.oneof_list [ "click"; "input"; "mousedown"; "ping" ] in
  let named name gen = Gen.map (Printf.sprintf "%s %s" name) gen in
  let asked name = Gen.map (Printf.sprintf "%s (%s)" name) gen_condition in
  let property =
    Gen.oneof
      [
        begin
          match classes with
          | `Property ->
              Gen.oneof
                [
                  named "A.class" (Gen.map (Printf.sprintf "(%s)") gen_word);
                  Gen.map2 (Printf.sprintf "A.classList [ ( \"x\", %s ), ( \"y z\", %s ) ]") gen_condition gen_condition;
                ]
          | `Attribute -> named "A.attribute \"class\"" (Gen.map (Printf.sprintf "(%s)") gen_word)
        end;
        named "A.id" (Gen.map (Printf.sprintf "(%s)") gen_word);
        named "A.title" (Gen.map (Printf.sprintf "(%s)") gen_word);
        named "A.value" (Gen.map (Printf.sprintf "(%s)") gen_word);
        named "A.placeholder" (Gen.map (Printf.sprintf "(%s)") gen_word);
        named "A.href" (Gen.oneof [ Gen.map (Printf.sprintf "(%s)") gen_word; Gen.return "\"javascript:alert(1)\"" ]);
        Gen.map2 (Printf.sprintf "A.style \"%s\" (if %s then \"red\" else \"\")") (Gen.oneof_list [ "color"; "background-color" ]) gen_condition;
        Gen.map2 (Printf.sprintf "A.attribute \"%s\" (%s)") (Gen.oneof_list [ "data-x"; "aria-label" ]) gen_word;
        Gen.map (Printf.sprintf "A.property \"title\" (E.string (%s))") gen_word;
        asked "A.checked"; asked "A.disabled"; asked "A.hidden"; asked "A.selected"; asked "A.readonly";
        Gen.map (Printf.sprintf "A.tabindex %s") (Gen.oneof_list [ "0"; "model.n" ]);
        Gen.map (Printf.sprintf "A.maxlength %s") (Gen.oneof_list [ "3"; "(model.n + 1)" ]);
      ]
  in
  let listener =
    Gen.oneof
      [
        named "onClick" message;
        named "onMouseDown" message;
        Gen.oneof_list [ "onInput Word"; "onInput (Word >> Wrap)"; "onCheck (\\on -> if on then Flip else Add 1)" ];
        Gen.map2 (Printf.sprintf "on \"%s\" (D.succeed %s)") event message;
        Gen.map (fun event -> Printf.sprintf "on \"%s\" (D.map Word (D.at [ \"target\", \"tagName\" ] D.string))" event) event;
        Gen.map (fun event -> Printf.sprintf "on \"%s\" (D.map Add (D.field \"missing\" D.int))" event) event;
        Gen.map3 (Printf.sprintf "stopPropagationOn \"%s\" (D.succeed ( %s, %s ))") event message gen_condition;
        Gen.map3 (Printf.sprintf "preventDefaultOn \"%s\" (D.succeed ( %s, %s ))") event message gen_condition;
        Gen.map3
          (fun event message (stop, prevent) ->
            Printf.sprintf "custom \"%s\" (D.succeed { message = %s, stopPropagation = %s, preventDefault = %s })"
              event message stop prevent)
          event message (Gen.pair gen_condition gen_condition);
      ]
  in
  let one = Gen.oneof [ property; listener ] in
  Gen.oneof_weighted [ (8, one); (1, Gen.map (Printf.sprintf "A.map Wrap (%s)") one) ]

let gen_attributes =
  Gen.bind (Gen.oneof_list [ `Property; `Attribute ]) @@ fun classes ->
  let some low high =
    Gen.map (fun all -> "[ " ^ String.concat ", " all ^ " ]") (Gen.list_size (Gen.int_range low high) (gen_attribute ~classes))
  in
  Gen.oneof_weighted
    [
      (5, some 0 3);
      (1, Gen.map3 (Printf.sprintf "(%s ++ (if %s then %s else []))") (some 0 2) gen_condition (some 1 2));
    ]

let gen_items =
  Gen.oneof_list
    [
      "(List.range 1 (modBy 5 model.n))"; "(List.reverse (List.range 1 (modBy 4 model.n)))"; "[ 3, 1, 2 ]";
      "(List.filter (\\each -> modBy 3 (each + model.n) /= 0) [ 1, 2, 3, 4, 5 ])";
      "(List.sortBy (\\each -> modBy 5 (each * (model.n + 1))) [ 1, 2, 3, 4 ])";
    ]

let gen_tag = Gen.oneof_list [ "div"; "p"; "span"; "button"; "input"; "a"; "ul"; "li"; "textarea"; "option"; "label" ]

let rec gen_html ~helpers size =
  let self size = Gen.delay (fun () -> gen_html ~helpers size) in
  let text = Gen.map (Printf.sprintf "text (%s)") gen_word in
  let half = size / 2 in
  if size <= 0 then text
  else
    let children high =
      Gen.map (fun all -> "[ " ^ String.concat ", " all ^ " ]") (Gen.list_size (Gen.int_range 0 high) (self (size / 3)))
    in
    let item = Printf.sprintf "item%d" size in
    let row =
      Gen.return (Printf.sprintf "node \"li\" [ onClick (Add %s) ] [ text (String.fromInt %s) ]" item item)
    in
    let holding tag attributes =
      let sets_value = List.exists (String.ends_with ~suffix:"A.value") (String.split_on_char ' ' attributes) in
      if String.equal tag "textarea" && sets_value then "p" else tag
    in
    let whole =
      [
        (2, text);
        (6, Gen.map3 (fun tag attributes -> Printf.sprintf "node \"%s\" %s %s" (holding tag attributes) attributes) gen_tag gen_attributes (children 3));
        (2, Gen.map3 (Printf.sprintf "(if %s then %s else %s)") gen_condition (self half) (self half));
        (1, Gen.map (Printf.sprintf "Html.map Wrap (%s)") (self half));
        (1, Gen.map (Printf.sprintf "Html.map (\\inner -> if model.open then inner else Wrap inner) (%s)") (self half));
        (2, Gen.map3 (fun tag items inside -> Printf.sprintf "node \"%s\" [] (List.map (\\%s -> %s) %s)" tag item inside items) gen_tag gen_items
             (Gen.oneof [ self half; row ]));
        (2, Gen.map3
             (fun tag items (attributes, inside) ->
               Printf.sprintf "Keyed.node \"%s\" %s (List.map (\\%s -> ( String.fromInt %s, %s )) %s)" (holding tag attributes) attributes item item inside items)
             gen_tag gen_items
             (Gen.pair gen_attributes
                (Gen.oneof [ self half; row ])));
      ]
      @ List.init helpers (fun at -> (1, Gen.oneof_list [ Printf.sprintf "helper%d model" at; Printf.sprintf "lazy helper%d model" at; Printf.sprintf "lazy2 short%d model.n model.open" at ]))
    in
    Gen.oneof_weighted whole

let gen_scenario =
  let helper at body = Printf.sprintf "helper%d : Model -> Html Msg\nhelper%d model =\n    %s\n\n\nshort%d : Int -> Bool -> Html Msg\nshort%d n open =\n    helper%d { n = n, open = open, word = \"ab\", log = [] }\n" at at body at at at in
  let source helpers view =
    Printf.sprintf
      {|module Main exposing (main)

import Browser
import Html exposing (Html, node, text)
import Html.Attributes as A
import Html.Events exposing (..)
import Html.Keyed as Keyed
import Html.Lazy exposing (lazy, lazy2)
import Json.Decode as D
import Json.Encode as E


type alias Model =
    { n : Int, open : Bool, word : String, log : List String }


type Msg
    = Add Int
    | Word String
    | Flip
    | Wrap Msg


update : Msg -> Model -> Model
update msg model =
    case msg of
        Add by ->
            { model | n = modBy 50 (model.n + by), log = ("+" ++ String.fromInt by) :: model.log }

        Word word ->
            { model | word = String.left 9 word, log = ("w" ++ word) :: model.log }

        Flip ->
            { model | open = not model.open, log = "f" :: model.log }

        Wrap inner ->
            update inner { model | log = "(" :: model.log }


%s

view : Model -> Html Msg
view model =
    node "main" [] [ node "pre" [] [ text (String.join "," model.log) ], %s ]


main : Program () Model Msg
main =
    Browser.element
        { init = \_ -> ( { n = 2, open = False, word = "ab", log = [] }, Cmd.none )
        , update = \msg model -> ( update msg model, Cmd.none )
        , view = view
        , subscriptions = \_ -> Sub.none
        }
|}
      (String.concat "\n\n" helpers) view
  in
  Gen.map2
    (fun source touches -> { source; touches })
    (Gen.map3
       (fun one two view -> source [ helper 0 one; helper 1 two ] view)
       (gen_html ~helpers:0 6) (gen_html ~helpers:1 6) (gen_html ~helpers:2 20))
    (Gen.list_size (Gen.int_range 1 8)
       (Gen.map3
          (fun place event settle -> { place; event; settle })
          (Gen.int_range 0 60)
          (Gen.oneof_list [ "click"; "click"; "click"; "input"; "mousedown"; "ping"; "change" ])
          (Gen.oneof_list [ `Wait; `Wait; `Hurry ])))

let harness =
  {|console.warn = () => {};
const { JSDOM } = require(process.argv[2]);
const { readFileSync } = require("node:fs");
const touches = JSON.parse(process.argv[3]);
const serial = (node) => {
  if (node.nodeType === 3) return node.data.replaceAll("<", "&lt;");
  if (node.nodeType !== 1) return "";
  const attributes = [...node.attributes].map(({ name, value }) => ` ${name}=${JSON.stringify(value)}`).sort().join("");
  const live = ["value", "checked", "disabled", "selected"].filter((key) => typeof node[key] !== "undefined" && node.localName !== "li" && node.localName !== "button").map((key) => ` .${key}=${JSON.stringify(node[key])}`).join("");
  return `<${node.localName}${attributes}${live}>${[...node.childNodes].map(serial).join("")}</${node.localName}>`;
};
const played = async (file, start) => {
  const { window } = new JSDOM("<!DOCTYPE html><body><div id=host></div></body>", { runScripts: "outside-only", pretendToBeVisual: true });
  window.requestAnimationFrame = (callback) => setImmediate(() => callback(window.performance.now()));
  const faults = [];
  window.addEventListener("error", (event) => { faults.push(String(event.message)); });
  window.console.warn = () => {};
  window.eval(readFileSync(file, "utf8"));
  start(window, window.document.getElementById("host"));
  const settled = async () => { for (let turn = 0; turn < 6; turn++) await new Promise(setImmediate); };
  await settled();
  const root = () => window.document.querySelector("main");
  const seen = [serial(root())];
  for (const { place, event, wait } of touches) {
    const all = [...root().querySelectorAll("*")].filter((node) => node.localName !== "pre");
    if (all.length === 0) continue;
    const node = all[place % all.length];
    if (event === "input" && ["input", "textarea"].includes(node.localName)) node.value = "t" + place;
    const fired = new window.Event(event, { bubbles: true, cancelable: true });
    node.dispatchEvent(fired);
    if (wait) await settled();
    seen.push(`${node.localName} ${event} ${fired.defaultPrevented} ${wait ? serial(root()) : ""}`);
  }
  await settled();
  seen.push(serial(root()), ...faults);
  window.close();
  return seen;
};
(async () => {
  const elm = await played("elm.js", (window, node) => window.Elm.Main.init({ node }));
  const dartea = await played("dartea.js", (window, node) => window.Dartea.Main.init({ node }));
  const at = elm.findIndex((shown, index) => shown !== dartea[index]);
  console.log(at === -1 && elm.length === dartea.length ? "same" : `step ${at} of ${elm.length}/${dartea.length}\nbefore: ${elm[at - 1]}\nelm:    ${elm[at]}\ndartea: ${dartea[at]}`);
})().catch((error) => console.log(String(error.stack)));
|}

let count = Option.fold ~none:30 ~some:int_of_string (Sys.getenv_opt "DARTEA_PAGE_LAWS")

let law ~elm ~jsdom =
  let steps touches =
    Printf.sprintf "[%s]"
      (String.concat ","
         (List.map
            (fun { place; event; settle } ->
              Printf.sprintf {|{"place":%d,"event":"%s","wait":%b}|} place event (settle = `Wait))
            touches))
  in
  let folder =
    lazy
      (let folder = Sample.folder () in
       Sample.written ~folder ~path:"elm.json"
         {|{ "type": "application", "source-directories": ["src"], "elm-version": "0.19.1",
  "dependencies": { "direct": { "elm/browser": "1.0.2", "elm/core": "1.0.5", "elm/html": "1.0.0", "elm/json": "1.1.3" },
    "indirect": { "elm/time": "1.0.0", "elm/url": "1.0.0", "elm/virtual-dom": "1.0.3" } },
  "test-dependencies": { "direct": {}, "indirect": {} } }|};
       Unix.mkdir (Filename.concat folder "src") 0o755;
       Sample.written ~folder ~path:"run.cjs" harness;
       folder)
  in
  Test.make ~name:"a page shows what Elm's page shows after every event" ~count
    ~print:(fun { source; touches } -> source ^ "\n" ^ steps touches)
    gen_scenario
    (fun { source; touches } ->
      let folder = Lazy.force folder in
      let here command =
        let channel = Unix.open_process_in (Printf.sprintf "cd %s && %s 2>&1" (Filename.quote folder) command) in
        let text = Node_runner.read_all channel in
        match Unix.close_process_in channel with
        | WEXITED 0 -> text
        | WEXITED _ | WSIGNALED _ | WSTOPPED _ -> Test.fail_reportf "%s" text
      in
      Sample.written ~folder ~path:"src/Main.elm" source;
      let (_ : string) = here (Filename.quote elm ^ " make src/Main.elm --optimize --output=elm.js") in
      List.iter (Dartea_test_delivery.written folder)
        (Dartea_test_delivery.delivered ~delivery:Dartea_test_delivery.script ~output:"dartea.js"
           (Dartea_test_delivery.outcome_of ~entry:(Some "Main") source));
      let verdict =
        String.trim
          (here
             (Printf.sprintf "node run.cjs %s %s" (Filename.quote jsdom) (Filename.quote (steps touches))))
      in
      if String.equal verdict "same" then true else Test.fail_reportf "%s" verdict)

type sending = Plain | Stopping | Mapped of sending | Helped | Twice of sending
type box = { sending : sending option; boxes : box list }

let law_events_climb_in_order =
  let rec gen_sending size =
    if size <= 0 then Gen.oneof_list [ Plain; Stopping; Helped ]
    else
      Gen.oneof_weighted
        [
          (3, gen_sending 0);
          (1, Gen.map (fun inner -> Mapped inner) (gen_sending (size - 1)));
          (1, Gen.map (fun inner -> Twice inner) (gen_sending (size - 1)));
        ]
  in
  let rec gen_box size =
    Gen.map2
      (fun sending boxes -> { sending; boxes })
      (Gen.option ~ratio:0.7 (gen_sending 2))
      (if size <= 0 then Gen.return [] else Gen.list_size (Gen.int_range 1 2) (gen_box (size - 1)))
  in
  let rec written at box =
    let rec attributes sending =
      match sending with
      | Plain -> [ Printf.sprintf "onClick (Told \"%s\")" at ]
      | Stopping -> [ Printf.sprintf "stopPropagationOn \"click\" (D.succeed ( Told \"%s\", True ))" at ]
      | Mapped inner -> List.map (Printf.sprintf "A.map Wrap (%s)") (attributes inner)
      | Helped -> [ Printf.sprintf "helped \"%s\"" at ]
      | Twice inner -> "onClick (Told \"never\")" :: attributes inner
    in
    Printf.sprintf "button [ %s ] [ %s ]"
      (String.concat ", " (Option.fold ~none:[] ~some:attributes box.sending))
      (String.concat ", " (List.mapi (fun index inner -> written (at ^ string_of_int index) inner) box.boxes))
  in
  let source box =
    Printf.sprintf
      {|module Main exposing (main)

import Browser
import Html exposing (button, div, text)
import Html.Attributes as A
import Html.Events exposing (onClick, stopPropagationOn)
import Json.Decode as D


type Msg
    = Told String
    | Wrap Msg


helped word =
    let
        message =
            Told word
    in
    stopPropagationOn "click" (D.succeed ( message, False ))


update msg model =
    case msg of
        Told word ->
            model ++ word ++ ","

        Wrap inner ->
            "(" ++ update inner model


view model =
    div [] [ div [] [ text model ], %s ]


main : Program () String Msg
main =
    Browser.sandbox { init = "", update = update, view = view }
|}
      (written "b" box)
  in
  let stub =
    Sample.dom
    ^ {|const host = await mounted();
const all = tagged(host, "button").length;
for (let at = 0; at < all; at += 1) {
  fired(tagged(host, "button")[at], "click");
  await new Promise((settle) => setTimeout(settle, 1));
}
console.log(tagged(host, "div")[1].childNodes.map((node) => node.text ?? node.data).join(""));
|}
  in
  let rec paths above at box =
    let above = (at, box.sending) :: above in
    above :: List.concat (List.mapi (fun index inner -> paths above (at ^ string_of_int index) inner) box.boxes)
  in
  let rec told log path =
    match path with
    | [] -> log
    | (_, None) :: rest -> told log rest
    | (at, Some sending) :: rest ->
        let rec outcome sending =
          match sending with
          | Plain | Helped -> (log ^ at ^ ",", rest)
          | Stopping -> (log ^ at ^ ",", [])
          | Twice inner -> outcome inner
          | Mapped inner ->
              let log, rest = outcome inner in
              ("(" ^ log, rest)
        in
        let log, rest = outcome sending in
        told log rest
  in
  Test.make ~name:"an event tells every listener from the inside out until one stops it" ~count:60 ~print:source (gen_box 3)
    (fun box ->
      let wanted = List.fold_left told "" (paths [] "b" box) in
      let actual = Dartea_test_delivery.printed_by ~program:(source box) ~stub in
      if String.equal wanted actual then true else Test.fail_reportf "expected:\n%s\nbut got:\n%s" wanted actual)

let law_a_field_shows_the_model =
  let gen_shape = Gen.oneof_list [ `Alone; `In_a_row; `In_a_keyed_row; `Beside_an_unknown ] in
  let field shape =
    let input = "input [ value word, onInput Typed ] []" in
    match shape with
    | `Alone -> input
    | `In_a_row -> Printf.sprintf "ul [] (List.map (\\word -> li [] [ %s ]) [ model ])" input
    | `In_a_keyed_row -> Printf.sprintf "Keyed.ul [] (List.map (\\word -> ( \"k\", li [] [ %s ] )) [ model ])" input
    | `Beside_an_unknown -> "input [ value word, if word == \"1\" then title \"one\" else class \"other\", onInput Typed ] []"
  in
  let source shape =
    Printf.sprintf
      {|module Main exposing (main)

import Browser
import Html exposing (Html, div, input, li, ul)
import Html.Attributes exposing (class, title, value)
import Html.Events exposing (onInput)
import Html.Keyed as Keyed


type Msg
    = Typed String


update (Typed word) model =
    if String.all Char.isDigit word then
        word

    else
        model


view model =
    let
        word =
            model
    in
    div [] [ %s ]


main : Program () String Msg
main =
    Browser.sandbox { init = "7", update = update, view = view }
|}
      (field shape)
  in
  Test.make ~name:"a field shows the model even when the model refuses the typed text" ~count:40
    ~print:(fun (shape, typed) -> source shape ^ String.concat " " typed)
    (Gen.pair gen_shape
       (Gen.list_size (Gen.int_range 1 6)
          (Gen.string_size ~gen:(Gen.oneof_list [ '1'; '2'; '3'; 'a' ]) (Gen.int_range 0 3))))
    (fun (shape, typed) ->
      let _, wanted =
        List.fold_left
          (fun (model, seen) word ->
            let model = if String.contains word 'a' then model else word in
            (model, model :: seen))
          ("7", []) typed
      in
      let stub =
        Sample.dom
        ^ Printf.sprintf
            {|const host = await mounted();
const fields = [];
for (const word of [%s]) {
  const field = found(host, "input");
  field.value = word;
  fired(field, "input", { target: field });
  await new Promise((settle) => setTimeout(settle, 1));
  fields.push(found(host, "input").value);
}
console.log(fields.join("|") + ".");
|}
            (String.concat "," (List.map (Printf.sprintf "%S") typed))
      in
      let wanted = String.concat "|" (List.rev wanted) ^ "." in
      let actual = Dartea_test_delivery.printed_by ~program:(source shape) ~stub in
      if String.equal wanted actual then true else Test.fail_reportf "expected:\n%s\nbut got:\n%s" wanted actual)

let suite =
  Option.bind (Sys.getenv_opt "DARTEA_ELM") (fun elm ->
      Option.map (fun jsdom -> law ~elm ~jsdom) (Sys.getenv_opt "DARTEA_JSDOM"))
  |> Option.to_list
  |> List.append [ law_events_climb_in_order; law_a_field_shows_the_model ]
  |> QCheck_ounit.to_ounit2_test_list
