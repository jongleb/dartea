open QCheck2

type touch = { place : int; event : string; settle : [ `Wait | `Hurry ] }
type scenario = { source : string; touches : touch list }

let gen_word = Gen.oneof_list [ "\"\""; "\"ab\""; "\"a b\""; "\"é<&\\\"\""; "model.word"; "String.fromInt model.n" ]

(** Whether a part of the page goes through a type with one constructor and one field. *)
type passage = Direct | Unboxed | Matched | Opened_by_lambda [@@deriving enumerate]

let through_box gen =
  let passed passage written =
    match passage with
    | Direct -> written
    | Unboxed -> Printf.sprintf "(unbox (Box (%s)))" written
    | Matched -> Printf.sprintf "(case Box (%s) of Box held -> held)" written
    | Opened_by_lambda -> Printf.sprintf "((\\(Box held) -> held) (Box (%s)))" written
  in
  Gen.map2 passed (Gen.oneof_weighted [ (6, Gen.return Direct); (1, Gen.oneof_list all_of_passage) ]) gen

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
  let message = through_box (gen_message 1) in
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
  through_box (Gen.oneof_weighted [ (8, one); (1, Gen.map (Printf.sprintf "A.map Wrap (%s)") one) ])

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
    through_box (Gen.oneof_weighted whole)

let page helpers view =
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


type Box a
    = Box a


unbox : Box a -> a
unbox (Box held) =
    held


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

let gen_scenario =
  let helper at body = Printf.sprintf "helper%d : Model -> Html Msg\nhelper%d model =\n    %s\n\n\nshort%d : Int -> Bool -> Html Msg\nshort%d n open =\n    helper%d { n = n, open = open, word = \"ab\", log = [] }\n" at at body at at at in
  Gen.map2
    (fun source touches -> { source; touches })
    (Gen.map3
       (fun one two view -> page [ helper 0 one; helper 1 two ] view)
       (gen_html ~helpers:0 6) (gen_html ~helpers:1 6) (gen_html ~helpers:2 20))
    (Gen.list_size (Gen.int_range 1 8)
       (Gen.map3
          (fun place event settle -> { place; event; settle })
          (Gen.int_range 0 60)
          (Gen.oneof_list [ "click"; "click"; "click"; "input"; "mousedown"; "ping"; "change" ])
          (Gen.oneof_list [ `Wait; `Wait; `Hurry ])))

let gen_addresses =
  let gen_address =
    let blank = Gen.oneof_list [ " "; "\\t"; "\\n"; "\\u{00A0}"; "\\u{2003}"; "\\u{FEFF}" ] in
    let gap = Gen.oneof_weighted [ (60, Gen.return ""); (6, blank); (1, Gen.oneof_list [ "\\u{200B}"; "x" ]) ] in
    let cased letter = Gen.map (function true -> Char.uppercase_ascii letter | false -> letter) Gen.bool in
    let loosened word =
      let spaced letter = Gen.map2 (fun gap letter -> gap ^ String.make 1 letter) gap (cased letter) in
      Gen.map (String.concat "") (Gen.flatten_list (List.map spaced (List.of_seq (String.to_seq word))))
    in
    Gen.bind
      (Gen.oneof_weighted
         [
           (3, Gen.oneof_list [ "javascript:a"; "data:text/html,a"; "data:text/html;a" ]);
           (1, Gen.oneof_list [ "data:text/html"; "data:text/plain,a"; "/javascript:a"; "javascript" ]);
         ])
      loosened
  in
  let gen_written =
    Gen.map2 (fun shape address -> shape address) (Gen.oneof_list [ Printf.sprintf "\"%s\""; Printf.sprintf "(if model.open then \"%s\" else model.word)" ]) gen_address
  in
  let gen_set =
    Gen.oneof
      [
        Gen.oneof_list [ "A.href"; "A.src"; "A.action"; "A.title"; "A.value"; "A.cite" ];
        Gen.map (Printf.sprintf "A.attribute \"%s\"") (Gen.oneof_list [ "href"; "src"; "title"; "onclick"; "ONx"; "formaction"; "formAction"; "form" ]);
        Gen.map (Printf.sprintf "A.attribute (model.word ++ \"%s\")") (Gen.oneof_list [ "x"; "y" ]);
        Gen.map (Printf.sprintf "(\\held -> A.property \"%s\" (E.string held))") (Gen.oneof_list [ "href"; "src"; "title"; "action"; "value"; "innerHTML"; "formAction" ]);
      ]
  in
  let gen_element =
    let tag = Gen.oneof_list [ "a"; "img"; "form"; "input"; "button"; "script"; "Script"; "SCRIPT"; "blockquote"; "x-own" ] in
    let usual = Gen.oneof_list [ ("a", "A.href"); ("img", "A.src"); ("form", "A.action"); ("blockquote", "A.cite") ] in
    let make = Gen.oneof_list [ Printf.sprintf "node \"%s\" [ %s %s ] []"; Printf.sprintf "Keyed.node \"%s\" [ %s %s ] []" ] in
    Gen.map3 (fun make (tag, set) written -> make tag set written) make (Gen.oneof [ usual; Gen.pair tag gen_set ]) gen_written
  in
  Gen.map2
    (fun elements touches ->
      { source = page [] (String.concat ", " ("node \"button\" [ onClick Flip ] []" :: elements)); touches })
    (Gen.list_size (Gen.int_range 4 20) gen_element)
    (Gen.list_size (Gen.int_range 1 3) (Gen.return { place = 0; event = "click"; settle = `Wait }))

let gen_navigation =
  let gen_url =
    Gen.oneof_list
      [
        "/a"; "/a/b?q=1#w"; "?q=2"; "#part"; "#"; "/caf\xc3\xa9 x"; "https://site.test/start"; "//site.test/p"; "/";
        "https://site.test:443/q"; "https://site.test:8080/p"; "http://site.test/"; "https://other.test/x"; "mailto:a@b.c"; "";
      ]
  in
  let gen_own_url = Gen.oneof_list [ "/a"; "/a/b?q=1#w"; "?q=2"; "#part"; "/caf\xc3\xa9 x"; "/"; "https://site.test/start" ] in
  let gen_command =
    Gen.oneof
      [
        Gen.map (Printf.sprintf "Nav.pushUrl model.key \"%s\"") gen_own_url;
        Gen.map (Printf.sprintf "Nav.replaceUrl model.key \"%s\"") gen_own_url;
        Gen.map (Printf.sprintf "Nav.back model.key %d") (Gen.int_range 0 3);
        Gen.map (Printf.sprintf "Nav.forward model.key %d") (Gen.int_range 0 3);
        Gen.return "Cmd.none";
      ]
  in
  let gen_attribute =
    Gen.oneof_weighted
      [
        (6, Gen.map (Printf.sprintf "A.href \"%s\"") gen_url);
        (1, Gen.oneof_list [ "A.target \"_blank\""; "A.target \"\""; "A.download \"\""; "A.class \"c\"" ]);
        (2, Gen.map (Printf.sprintf "onClick (Told %d)") (Gen.int_range 0 3));
        (1, Gen.map2 (Printf.sprintf "stopPropagationOn \"click\" (D.succeed ( Told %d, %s ))") (Gen.int_range 0 3) (Gen.oneof_list [ "True"; "False" ]));
        (1, Gen.map2 (Printf.sprintf "preventDefaultOn \"click\" (D.succeed ( Told %d, %s ))") (Gen.int_range 0 3) (Gen.oneof_list [ "True"; "False" ]));
      ]
  in
  let rec gen_node size =
    let attributes = Gen.map (String.concat ", ") (Gen.list_size (Gen.int_range 0 3) gen_attribute) in
    let children =
      if size <= 0 then Gen.return "text \"x\""
      else Gen.map (String.concat ", ") (Gen.list_size (Gen.int_range 1 3) (Gen.delay (fun () -> gen_node (size - 1))))
    in
    let whole tag = Gen.map2 (Printf.sprintf "node \"%s\" [ %s ] [ %s ]" tag) attributes children in
    let link =
      Gen.map3 (Printf.sprintf "node \"a\" [ A.href \"%s\", %s ] [ %s ]") gen_url
        (Gen.map (String.concat ", ") (Gen.list_size (Gen.int_range 1 3) gen_attribute))
        children
    in
    Gen.oneof_weighted
      [
        (4, link);
        (2, whole "span");
        (1, Gen.map (Printf.sprintf "(if List.length model.log > 2 then %s else text \"y\")") link);
        (1, Gen.map (Printf.sprintf "Html.map identity (%s)") link);
      ]
  in
  let source (told, asked) nodes =
    let arms = List.mapi (fun at command -> Printf.sprintf "                %d ->\n                    %s\n" at command) told in
    Printf.sprintf
      {|module Main exposing (main)

import Browser
import Browser.Navigation as Nav
import Html exposing (Html, node, text)
import Html.Attributes as A
import Html.Events exposing (..)
import Json.Decode as D
import Url exposing (Url)


type alias Model =
    { key : Nav.Key, url : Url, log : List String }


type Msg
    = Asked Browser.UrlRequest
    | Moved Url
    | Told Int


init : () -> Url -> Nav.Key -> ( Model, Cmd Msg )
init _ url key =
    ( { key = key, url = url, log = [] }, Cmd.none )


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Asked (Browser.Internal url) ->
            ( { model | log = ("in " ++ Url.toString url) :: model.log }, %s )

        Asked (Browser.External href) ->
            ( { model | log = ("out " ++ href) :: model.log }, Cmd.none )

        Moved url ->
            ( { model | url = url, log = ("at " ++ Url.toString url) :: model.log }, Cmd.none )

        Told which ->
            ( { model | log = ("told " ++ String.fromInt which) :: model.log }
            , case which of
%s
                _ ->
                    Cmd.none
            )


view : Model -> Browser.Document Msg
view model =
    { title = Url.toString model.url
    , body = [ node "main" [] [ node "pre" [] [ text (String.join ", " model.log) ], %s ] ]
    }


main : Program () Model Msg
main =
    Browser.application
        { init = init
        , update = update
        , view = view
        , subscriptions = \_ -> Sub.none
        , onUrlChange = Moved
        , onUrlRequest = Asked
        }
|}
      asked (String.concat "\n" arms) (String.concat ", " nodes)
  in
  Gen.map2
    (fun source touches -> { source; touches })
    (Gen.map2 source
       (Gen.pair (Gen.list_size (Gen.return 4) gen_command)
          (Gen.oneof_weighted [ (4, Gen.return "Nav.pushUrl model.key (Url.toString url)"); (1, gen_command) ]))
       (Gen.list_size (Gen.int_range 1 4) (gen_node 2)))
    (Gen.list_size (Gen.int_range 1 10)
       (Gen.map2
          (fun place event -> { place; event; settle = `Wait })
          (Gen.int_range 0 60)
          (Gen.oneof_weighted [ (12, Gen.return "click"); (1, Gen.return "ctrl"); (1, Gen.return "middle"); (2, Gen.return "back"); (2, Gen.return "forward") ])))

let harness =
  {|console.warn = () => {};
const { JSDOM, VirtualConsole } = require(process.argv[2]);
const { readFileSync } = require("node:fs");
const touches = JSON.parse(process.argv[3]);
const paced = process.argv[4] === "paced" || process.argv[4] === "twice";
const twice = process.argv[4] === "twice";
const { runInThisContext } = require("node:vm");
const timed = (work) => {
  globalThis.work = work;
  return runInThisContext("work()", { timeout: 3000 });
};
const serial = (node) => {
  if (node.nodeType === 3) return node.data.replaceAll("<", "&lt;");
  if (node.nodeType !== 1) return "";
  const attributes = [...node.attributes].map(({ name, value, namespaceURI }) => ` ${namespaceURI === null ? "" : `{${namespaceURI}}`}${name}=${JSON.stringify(value)}`).sort().join("");
  const live = ["value", "checked", "disabled", "selected"].filter((key) => typeof node[key] !== "undefined" && node.localName !== "li" && node.localName !== "button").map((key) => ` .${key}=${JSON.stringify(node[key])}`).join("");
  const home = node.namespaceURI === "http://www.w3.org/1999/xhtml" ? "" : `{${node.namespaceURI}}`;
  return `<${home}${node.localName}${attributes}${live}>${[...node.childNodes].map(serial).join("")}</${node.localName}>`;
};
const numbered = (name) => {
  const known = { FLOAT: 5126, INT: 5124, FLOAT_VEC2: 35664, FLOAT_VEC3: 35665, FLOAT_VEC4: 35666, FLOAT_MAT4: 35676, SAMPLER_2D: 35678, BOOL: 35670 };
  return known[name] ?? [...name].reduce((sum, letter) => (sum * 31 + letter.charCodeAt(0)) % 1000003, 7);
};
const painter = (calls, options) => {
  const kinds = { float: "FLOAT", int: "INT", vec2: "FLOAT_VEC2", vec3: "FLOAT_VEC3", vec4: "FLOAT_VEC4", mat4: "FLOAT_MAT4", sampler2D: "SAMPLER_2D" };
  const made = {};
  const told = (value) =>
    ArrayBuffer.isView(value) ? `${value.constructor.name}[${[...value]}]`
      : value === null || typeof value !== "object" ? `${typeof value}:${String(value)}`
        : value.known ?? `image:${value.address}:${value.crossOrigin}`;
  const active = (program, word) => [...new Map(program.shaders.flatMap(({ source }) =>
    [...source.matchAll(new RegExp(`${word}\\s+(\\w+)\\s+(\\w+)\\s*;`, "g"))].map(([, kind, name]) => [name, { name, type: numbered(kinds[kind]), size: 1 }]))).values()];
  const answers = {
    shaderSource: (shader, source) => { shader.source = source; },
    attachShader: (program, shader) => { (program.shaders ??= []).push(shader); },
    getProgramParameter: (program, asked) =>
      asked === numbered("ACTIVE_UNIFORMS") ? active(program, "uniform").length : asked === numbered("ACTIVE_ATTRIBUTES") ? active(program, "attribute").length : true,
    getActiveUniform: (program, at) => active(program, "uniform")[at],
    getActiveAttrib: (program, at) => active(program, "attribute")[at],
    getUniformLocation: (program, name) => ({ known: `${program.known}.${name}` }),
    getAttribLocation: (program, name) => active(program, "attribute").findIndex((held) => held.name === name) * 4,
    getParameter: () => 4294967295,
  };
  calls.push("context " + JSON.stringify(Object.entries(options ?? {}).sort()));
  return new Proxy({ drawingBufferWidth: 300, drawingBufferHeight: 150 }, {
    get: (held, name) => {
      if (name in held) return held[name];
      if (typeof name !== "string") return undefined;
      if (name === name.toUpperCase()) return numbered(name);
      return (...given) => {
        calls.push(`${name}(${given.map(told).join(", ")})`);
        if (name.startsWith("create")) {
          made[name] = (made[name] ?? 0) + 1;
          return { known: name.slice(6) + made[name] };
        }
        return answers[name]?.(...given);
      };
    },
  });
};
const played = async (file, start) => {
  const { window } = new JSDOM("<!DOCTYPE html><body><div id=host></div><div id=other></div></body>", { url: "https://site.test/start", virtualConsole: new VirtualConsole(), runScripts: "outside-only", pretendToBeVisual: true });
  window.requestAnimationFrame = (callback) => setImmediate(() => timed(() => callback(window.performance.now())));
  const faults = [];
  const calls = [];
  const later = [];
  let clock = 0;
  const drawn = () => calls.splice(0).map((call) => "\n  " + call).join("");
  window.HTMLCanvasElement.prototype.getContext = (kind, options) => painter(calls, options);
  window.Image = class {
    set src(address) {
      this.address = address;
      const [, width, height, , delay] = address.match(/(\d+)x(\d+)(@(\d+))?/) ?? [];
      Object.assign(this, { width: Number(width), height: Number(height) });
      const answer = () => (width === undefined ? this.onerror() : this.onload());
      if (delay === undefined) setImmediate(answer);
      else later.push({ due: clock + Number(delay), answer });
    }
  };
  window.addEventListener("error", (event) => { faults.push(String(event.message)); });
  window.console.warn = () => {};
  let turns = 0;
  window.Math.random = () => (turns = (turns * 5 + 3) % 16) / 16;
  window.hljs = { listLanguages: () => ["js"], highlight: (language, code) => ({ value: code.includes("a") ? `<i>${language}</i>${code.length}` : code }) };
  const clocks = new Map();
  window.setInterval = (ring, interval) => {
    clocks.set(clocks.size + 1, { ring, interval });
    return clocks.size;
  };
  window.clearInterval = (id) => { clocks.get(id).interval = undefined; };
  window.eval(readFileSync(file, "utf8"));
  timed(() => start(window, window.document.getElementById("host")));
  if (twice) timed(() => start(window, window.document.getElementById("other")));
  const settled = async () => { for (let turn = 0; turn < 6; turn++) { await new Promise(setImmediate); if (paced) await new Promise((next) => setTimeout(next, 1)); } };
  await settled();
  const passed = async (span) => {
    clock += span;
    for (;;) {
      const next = later.filter(({ due }) => due <= clock).sort((one, other) => one.due - other.due)[0];
      if (next === undefined) return;
      later.splice(later.indexOf(next), 1);
      next.answer();
      await settled();
    }
  };
  const root = () => window.document.querySelector("main");
  const page = () => [...window.document.querySelectorAll("main")].map(serial).join("");
  const seen = [page() + drawn()];
  for (const { place, event, wait } of touches) {
    if (later.length > 0) await passed(10);
    else clock += 10;
    if (event.startsWith("tick")) {
      for (const { ring, interval } of [...clocks.values()]) if (`tick${interval}` === event) ring();
      await settled();
      seen.push(event + page());
      continue;
    }
    const all = [...root().querySelectorAll("*")].filter((node) => node.localName !== "pre");
    if (all.length === 0) continue;
    const node = all[place % all.length];
    if (event === "input" && ["input", "textarea"].includes(node.localName)) node.value = "t" + place;
    if (event === "back" || event === "forward") {
      window.history[event]();
      await settled();
      seen.push(`${event} ${window.location.href} ${window.document.title} ${page()}${drawn()}`);
      continue;
    }
    const options = { bubbles: true, cancelable: true, ctrlKey: event === "ctrl", button: event === "middle" ? 1 : 0 };
    const fired = ["click", "ctrl", "middle", "mousedown"].includes(event)
      ? new window.MouseEvent(event === "mousedown" ? event : "click", options)
      : new window.Event(event, options);
    timed(() => (event === "resize" ? window : event === "visibilitychange" ? window.document : node).dispatchEvent(fired));
    if (wait) await settled();
    seen.push(`${node.localName} ${event} ${fired.defaultPrevented} ${wait ? `${window.location.href} ${window.document.title} ${page()}${drawn()}` : ""}`);
  }
  await settled();
  await passed(1000);
  seen.push(page() + drawn(), ...faults);
  window.close();
  return seen;
};
let breaks = "elm breaks";
process.on("uncaughtException", (error) => { console.log(breaks || `dartea breaks ${error.stack}`); process.exit(0); });
(async () => {
  const elm = await played("elm.js", (window, node) => window.Elm.Main.init({ node }));
  breaks = undefined;
  const dartea = await played("dartea.js", (window, node) => window.Dartea.Main.init({ node }));
  const worn = (shown, index) => (process.argv[4] === "worn" && index > 0 ? shown?.replace(/ [\w:.-]+=""/g, "").replace(/ \{[^}]*\}[\w:.-]+="(?:[^"\\]|\\.)*"/g, "") : shown);
  const at = elm.findIndex((shown, index) => worn(shown, index) !== worn(dartea[index], index));
  console.log(at === -1 && elm.length === dartea.length ? "same" : `step ${at} of ${elm.length}/${dartea.length}\nbefore: ${elm[at - 1]}\nelm:    ${elm[at]}\ndartea: ${dartea[at]}`);
})().catch((error) => console.log(breaks || `dartea breaks ${error.stack}`));
|}

let count = Sample.setting "DARTEA_PAGE_LAWS" ~default:30

let elm_json =
  {|{ "type": "application", "source-directories": ["src"], "elm-version": "0.19.1",
  "dependencies": { "direct": { "elm/core": "1.0.5", "elm/json": "1.1.3", "elm/parser": "1.1.0", "elm/random": "1.0.0",
    "elm/regex": "1.0.0", "elm/bytes": "1.0.8", "elm/url": "1.0.0", "elm/time": "1.0.0", "elm/html": "1.0.0", "elm/svg": "1.0.1",
    "elm/file": "1.0.5", "elm/http": "2.0.0", "elm/browser": "1.0.2", "elm/virtual-dom": "1.0.3",
    "elm-explorations/linear-algebra": "1.0.3", "elm-explorations/webgl": "1.1.3",
    "elm-explorations/markdown": "1.0.0" }, "indirect": {} },
  "test-dependencies": { "direct": {}, "indirect": {} } }|}

let law ~elm ~jsdom (name, pace, scenarios) =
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
       Sample.written ~folder ~path:"elm.json" elm_json;
       Unix.mkdir (Filename.concat folder "src") 0o755;
       Sample.written ~folder ~path:"run.cjs" harness;
       folder)
  in
  Test.make ~name ~count
    ~print:(fun { source; touches } -> source ^ "\n" ^ steps touches)
    scenarios
    (fun { source; touches } ->
      let folder = Lazy.force folder in
      let here command =
        let channel = Unix.open_process_in (Printf.sprintf "cd %s && %s 2>&1" (Filename.quote folder) command) in
        let text = Node_runner.read_all channel in
        match Unix.close_process_in channel with
        | WEXITED 0 -> text
        | WEXITED code when code > 128 -> "out of memory"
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
             (Printf.sprintf "node run.cjs %s %s %s" (Filename.quote jsdom) (Filename.quote (steps touches))
                (match pace with `Paced -> "paced" | `Twice -> "twice" | `Prompt -> "prompt" | `Worn -> "worn")))
      in
      if List.mem verdict [ "same"; "elm breaks"; "out of memory" ] then true else Test.fail_reportf "%s" verdict)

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

type letter = A [@rename "a"] | B [@rename "b"] [@@deriving enumerate, to_string]

(** What stands around a button, one inside another. The letter goes to the message together with the turn that the layer sees. *)
type layer =
  | Mapping of letter
  | Mapping_on_even_turns of letter
  | Behind_lazy
  | Behind_still_lazy  (** Sees the first turn only. *)
  | In_a_box
  | In_a_row
[@@deriving enumerate]

let law_a_message_passes_every_map =
  let source layers =
    let written at layer =
      let inside = Printf.sprintf "layer%d turn" (at + 1) in
      let mapped letter = Printf.sprintf "Html.map (told \"%s\" turn) (%s)" (string_of_letter letter) inside in
      let shown =
        match layer with
        | Mapping letter -> mapped letter
        | Mapping_on_even_turns letter -> Printf.sprintf "if modBy 2 turn == 0 then %s else %s" (mapped letter) inside
        | Behind_lazy -> Printf.sprintf "lazy layer%d turn" (at + 1)
        | Behind_still_lazy -> Printf.sprintf "lazy layer%d 0" (at + 1)
        | In_a_box -> Printf.sprintf "div [] [ %s ]" inside
        | In_a_row -> Printf.sprintf "div [] (List.map (\\_ -> %s) [ () ])" inside
      in
      Printf.sprintf "layer%d : Int -> Html Msg\nlayer%d turn =\n    %s\n" at at shown
    in
    let last = List.length layers in
    Printf.sprintf
      {|module Main exposing (main)

import Browser
import Html exposing (Html, b, div, pre, text)
import Html.Events exposing (onClick)
import Html.Lazy exposing (lazy)


type Msg
    = Said String


told : String -> Int -> Msg -> Msg
told letter turn (Said words) =
    Said (words ++ letter ++ String.fromInt turn)


%s

layer%d : Int -> Html Msg
layer%d turn =
    b [ onClick (Said "") ] []


main : Program () { turn : Int, words : String } Msg
main =
    Browser.sandbox
        { init = { turn = 0, words = "" }
        , update = \(Said words) model -> { turn = model.turn + 1, words = words }
        , view = \model -> div [] [ pre [] [ text model.words ], layer0 model.turn ]
        }
|}
      (String.concat "\n\n" (List.mapi written layers))
      last last
  in
  let rec said turn layers =
    match layers with
    | [] -> ""
    | Mapping letter :: rest -> Printf.sprintf "%s%s%d" (said turn rest) (string_of_letter letter) turn
    | Mapping_on_even_turns letter :: rest when Int.equal (turn mod 2) 0 -> Printf.sprintf "%s%s%d" (said turn rest) (string_of_letter letter) turn
    | Behind_still_lazy :: rest -> said 0 rest
    | (Mapping_on_even_turns _ | Behind_lazy | In_a_box | In_a_row) :: rest -> said turn rest
  in
  let turns = 5 in
  let stub =
    Sample.dom
    ^ Printf.sprintf
        {|const host = await mounted();
for (let turn = 0; turn < %d; turn += 1) {
  fired(found(host, "b"), "click");
  await new Promise((settle) => setTimeout(settle, 20));
  console.log(found(host, "pre").childNodes.map(({ text }) => text).join("") + ".");
}
|}
        turns
  in
  Test.make ~name:"a message passes every map around its button, with the function of the last view" ~count:60 ~print:source
    Gen.(list_size (int_range 1 7) (oneof_list all_of_layer))
    (fun layers ->
      let wanted = String.concat "\n" (List.init turns (fun turn -> said turn layers ^ ".")) in
      let actual = String.trim (Dartea_test_delivery.printed_by ~program:(source layers) ~stub) in
      if String.equal wanted actual then true else Test.fail_reportf "expected:\n%s\nbut got:\n%s" wanted actual)

let law_a_field_shows_the_model =
  let gen_shape = Gen.oneof_list [ `Alone; `In_a_row; `In_a_keyed_row; `Beside_an_unknown ] in
  let field shape =
    let input = Printf.sprintf "input [ value %s, onInput Typed ] []" in
    match shape with
    | `Alone -> input "word"
    | `In_a_row -> Printf.sprintf "ul [] (List.map (\\row -> li [] [ %s ]) [ model ])" (input "row")
    | `In_a_keyed_row -> Printf.sprintf "Keyed.ul [] (List.map (\\row -> ( \"k\", li [] [ %s ] )) [ model ])" (input "row")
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

let law_a_link_asks_before_it_tells =
  let source layers =
    let written at (kind, listener) inner =
      Printf.sprintf "node \"%s\" [ %s ] [ %s ]"
        (match kind with `Link -> "a" | `Plain -> "span")
        (String.concat ", "
           (List.filter_map Fun.id
              [
                (match kind with
                 | `Link -> Some (Printf.sprintf "A.href \"https://site.test/%d\"" at)
                 | `Plain -> None);
                (match listener with
                 | `Quiet -> None
                 | `Tells -> Some (Printf.sprintf "onClick (Told %d)" at)
                 | `Halts -> Some (Printf.sprintf "stopPropagationOn \"click\" (D.succeed ( Told %d, True ))" at));
              ]))
        inner
    in
    Printf.sprintf
      {|module Main exposing (main)

import Browser
import Html exposing (node, text)
import Html.Attributes as A
import Html.Events exposing (onClick, stopPropagationOn)
import Json.Decode as D


type Msg
    = Asked Browser.UrlRequest
    | Moved
    | Told Int


update msg model =
    ( case msg of
        Asked (Browser.Internal url) ->
            model ++ "ask" ++ String.dropLeft 1 url.path ++ ","

        Asked (Browser.External _) ->
            model ++ "out,"

        Moved ->
            model ++ "moved,"

        Told at ->
            model ++ "tell" ++ String.fromInt at ++ ","
    , Cmd.none
    )


main : Program () String Msg
main =
    Browser.application
        { init = \_ _ _ -> ( "", Cmd.none )
        , update = update
        , view = \model -> { title = "", body = [ node "pre" [] [ text model ], %s ] }
        , subscriptions = \_ -> Sub.none
        , onUrlChange = \_ -> Moved
        , onUrlRequest = Asked
        }
|}
      (List.fold_right (fun (at, layer) inner -> written at layer inner)
         (List.mapi (fun at layer -> (at, layer)) layers) "node \"b\" [] []")
  in
  let gen_layer = Gen.pair (Gen.oneof_list [ `Link; `Plain ]) (Gen.oneof_list [ `Quiet; `Quiet; `Tells; `Halts ]) in
  Test.make ~name:"a link asks before its own listener is told, and a listener inside can stop it" ~count:60 ~print:source
    (Gen.list_size (Gen.int_range 1 5) gen_layer)
    (fun layers ->
      let rec heard path =
        match path with
        | [] -> []
        | (at, (kind, listener)) :: outer ->
            let asks = match kind with `Link -> [ Printf.sprintf "ask%d," at ] | `Plain -> [] in
            let told = Printf.sprintf "tell%d," at in
            asks @ (match listener with `Quiet -> heard outer | `Tells -> told :: heard outer | `Halts -> [ told ])
      in
      let wanted = String.concat "" (heard (List.rev (List.mapi (fun at layer -> (at, layer)) layers))) ^ "." in
      let stub =
        Sample.dom
        ^ {|Object.defineProperty(Made.prototype, "localName", { get() { return this.tag; } });
Made.prototype.hasAttribute = function (name) { return name in this.attributes; };
globalThis.window = { addEventListener: () => {} };
globalThis.location = { href: "https://site.test/start" };
const host = await mounted();
fired(found(host, "b"), "click", { button: 0 });
await new Promise((settle) => setTimeout(settle, 1));
console.log(shown(found(host, "pre")) + ".");
|}
      in
      let actual = Dartea_test_delivery.printed_by ~program:(source layers) ~stub in
      if String.equal wanted actual then true else Test.fail_reportf "expected:\n%s\nbut got:\n%s" wanted actual)

let against_elm laws =
  Option.bind (Sys.getenv_opt "DARTEA_ELM") (fun elm ->
      Option.map (fun jsdom -> List.map (law ~elm ~jsdom) laws) (Sys.getenv_opt "DARTEA_JSDOM"))
  |> Option.value ~default:[]

let suite =
  against_elm
    [
      ("a page shows what Elm's page shows after every event", `Prompt, gen_scenario);
      ("an application goes where Elm's application goes", `Paced, gen_navigation);
      ("an address is let through exactly when Elm lets it through", `Prompt, gen_addresses);
    ]
  |> List.append [ law_events_climb_in_order; law_a_message_passes_every_map; law_a_field_shows_the_model; law_a_link_asks_before_it_tells ]
  |> QCheck_ounit.to_ounit2_test_list
