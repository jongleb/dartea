open OUnit2

let playground_root = Filename.concat ".." "playgrounds"

let playgrounds =
  Sys.readdir playground_root |> Array.to_list
  |> List.filter (fun entry ->
         let path = Filename.concat playground_root entry in
         Sys.is_directory path
         && Array.exists
              (fun file ->
                Filename.check_suffix file Project.Elm_file.extension)
              (Sys.readdir path))
  |> List.sort String.compare

let refused sources errors =
  assert_failure
    (String.concat "\n"
       (List.map
          (fun error ->
            Reporting.Report.to_string ~colours:false
              (Reporting.Sources.report sources error))
          errors))

let shaken ~roots (outcome : Dartea.Compiler.outcome) =
  match outcome.errors with
  | [] ->
      List.map
        (fun (compiled : Dartea.Compiler.artifact) ->
          (compiled.module_name, compiled.source))
        (Dartea.Compiler.link ~roots outcome)
  | errors -> refused (Reporting.Sources.of_list outcome.sources) errors

let emitted outcome = shaken ~roots:(Dartea.Compiler.everything outcome) outcome

let delivered ~delivery outcome =
  let module Delivery = (val delivery : Dartea.Delivery.S) in
  shaken ~roots:(Delivery.roots outcome) outcome

let compiled_in ~entry folder =
  match
    Project.Sources.load ~provided:Prelude.packages
      (Fpath.v folder)
  with
  | Ok sources -> Dartea.Compiler.compile_modules ~entry sources
  | Error failure ->
      refused Reporting.Sources.empty [ Reporting.Error.of_failure failure ]

let folder () =
  let made = Filename.temp_dir "dartea" "" in
  let maker = Unix.getpid () in
  let rec removed path =
    match (Unix.lstat path).st_kind with
    | S_DIR ->
        Array.iter (fun entry -> removed (Filename.concat path entry)) (Sys.readdir path);
        Unix.rmdir path
    | S_REG | S_LNK | S_CHR | S_BLK | S_FIFO | S_SOCK -> Unix.unlink path
  in
  at_exit (fun () -> if Int.equal maker (Unix.getpid ()) then try removed made with Unix.Unix_error _ | Sys_error _ -> ());
  made

let read path = In_channel.with_open_bin path In_channel.input_all

let rec ensured directory =
  if not (Sys.file_exists directory) then begin
    ensured (Filename.dirname directory);
    Sys.mkdir directory 0o755
  end

let written ~folder ~path content =
  let file = Filename.concat folder path in
  ensured (Filename.dirname file);
  Out_channel.with_open_bin file (fun out ->
      Out_channel.output_string out content)

let names spelled = String.concat ", " spelled
let sorted spelled = List.sort String.compare spelled

let rendered seen (error : Reporting.Error.t) =
  Reporting.Report.to_string ~colours:false
    (Reporting.Sources.report seen error)

let starter = {|module Main exposing (main)

import Html exposing (Html, text)


main : Html msg
main =
    text (String.fromInt (2 + 3) ++ " from dartea")
|}

let program = {|module Main exposing (main)

import Browser
import Html exposing (Html, button, div, text)
import Html.Events exposing (onClick)


type Msg
    = Bumped


update : Msg -> Int -> Int
update msg model =
    case msg of
        Bumped ->
            model + 1


view : Int -> Html Msg
view model =
    div []
        [ button [ onClick Bumped ] [ text "+" ]
        , text (String.fromInt model)
        ]


main : Program () Int Msg
main =
    Browser.sandbox { init = 0, update = update, view = view }
|}

let dom = {|let created = 0;
globalThis.queueMicrotask = (run) => run();
globalThis.requestAnimationFrame = (draw) => {
  draw(0);
  return 0;
};
let replaced = 0;
let started = 0;
const timers = new Map();

globalThis.setInterval = (fire, _wait) => {
  started += 1;
  timers.set(started, fire);
  return started;
};

globalThis.clearInterval = (id) => {
  timers.delete(id);
};

const ticked = () => {
  for (const fire of [...timers.values()]) fire();
};
let styled = 0;
let attributed = 0;
let erased = 0;
let written = 0;
let stopped = 0;
let prevented = 0;

class Linked {
  constructor() {
    this.childNodes = [];
    this.parentNode = null;
  }
  get firstChild() { return this.childNodes[0] ?? null; }
  get nextSibling() {
    const kids = this.parentNode.childNodes;
    return kids[kids.findIndex((kept) => kept === this) + 1] ?? null;
  }
  replaceWith(next) { this.parentNode.replaceChild(next, this); }
  adopt(child) { child.parentNode = this; return child; }
  appendChild(child) { this.childNodes.push(this.adopt(child)); return child; }
  append(...children) { this.childNodes.push(...children.map((child) => this.adopt(child))); }
  replaceChildren(...children) { this.childNodes = children.map((child) => this.adopt(child)); }
  prepend(...children) { this.childNodes.unshift(...children.map((child) => this.adopt(child))); }
  get isConnected() {
    for (let node = this; node !== null && node !== undefined; node = node.parentNode) {
      if (node === document.body) return true;
    }
    return false;
  }
  insertBefore(child, before) {
    const arriving = child.fragment === true ? child.childNodes.splice(0) : [child];
    this.childNodes = this.childNodes.filter((kept) => !arriving.includes(kept));
    const at =
      before === null ? this.childNodes.length : this.childNodes.indexOf(before);
    this.childNodes.splice(at, 0, ...arriving.map((node) => this.adopt(node)));
    return child;
  }
  removeChild(child) {
    this.childNodes = this.childNodes.filter((kept) => kept !== child);
    child.parentNode = null;
  }
  replaceChild(next, previous) {
    replaced += 1;
    this.childNodes = this.childNodes.map((kept) =>
      kept === previous ? this.adopt(next) : kept,
    );
    previous.parentNode = null;
  }
  set textContent(_) { this.childNodes = []; }
  get textContent() { return ""; }
}

class Text extends Linked {
  constructor(text) {
    super();
    this.held = text;
  }
  get text() { return this.held; }
  get data() { return this.held; }
  set data(next) { written += 1; this.held = next; }
  get nodeValue() { return this.held; }
  set nodeValue(next) { this.data = next; }
  cloneNode() { return new Text(this.held); }
}

class Made extends Linked {
  constructor(tag) {
    super();
    this.tag = tag;
    this.listeners = {};
    this.attributes = {};
    this.namespaces = {};
    this.style = { setProperty() { styled += 1; }, removeProperty() {} };
  }
  contains(other) {
    for (let node = other; node !== null && node !== undefined; node = node.parentNode) {
      if (node === this) return true;
    }
    return false;
  }
  setAttribute(key, value) { attributed += 1; this.attributes[key] = value; }
  setAttributeNS(namespace, key, value) {
    this.attributes[key] = value;
    this.namespaces[key] = namespace;
  }
  removeAttributeNS(namespace, key) { delete this.attributes[key]; }
  removeAttribute(key) { erased += 1; delete this.attributes[key]; }
  addEventListener(event, handler, options) {
    const capture = options?.capture === true;
    const held = (this.listeners[event] ??= []);
    if (!held.some((kept) => kept.handler === handler && kept.capture === capture)) {
      held.push({ handler, capture, once: options?.once === true });
    }
  }
  removeEventListener(event, handler, options) {
    const capture = options?.capture === true;
    this.listeners[event] = (this.listeners[event] ?? []).filter(
      (kept) => kept.handler !== handler || kept.capture !== capture,
    );
  }
  cloneNode(deep) {
    const copy =
      this.namespace === undefined
        ? document.createElement(this.tag)
        : document.createElementNS(this.namespace, this.tag);
    copy.attributes = { ...this.attributes };
    if (deep) copy.append(...this.childNodes.map((child) => child.cloneNode(true)));
    return copy;
  }
}

const reflected = {
  className: "class", htmlFor: "for", id: "id", title: "title", lang: "lang", dir: "dir",
  type: "type", name: "name", placeholder: "placeholder", href: "href", src: "src", alt: "alt",
  target: "target", rel: "rel", action: "action", method: "method", pattern: "pattern",
  label: "label", scope: "scope", cite: "cite",
};
for (const [property, attribute] of Object.entries(reflected)) {
  Object.defineProperty(Made.prototype, property, {
    get() { return this.attributes[attribute]; },
    set(value) { this.attributes[attribute] = value; },
  });
}

const make = (tag) => {
  const made = new Made(tag);
  if (tag === "template") made.content = new Linked();
  return made;
};

class Shadow extends Linked {
  constructor(host) {
    super();
    this.host = host;
    this.listeners = {};
    host.shadowRoot = this;
  }
}

class Fragment extends Linked {
  constructor() {
    super();
    this.fragment = true;
  }
}

globalThis.document = {
  getElementById: () => undefined,
  createDocumentFragment: () => new Fragment(),
  createElement: (tag) => { created += 1; return make(tag); },
  createElementNS: (namespace, tag) => {
    created += 1;
    const node = make(tag);
    node.namespace = namespace;
    return node;
  },
  createTextNode: (text) => new Text(text),
};

const shown = (node) =>
  node.nodeValue !== undefined
    ? node.nodeValue
    : node.text !== undefined
      ? node.text
      : node.childNodes.map(shown).join("");

const tagged = (node, tag, into = []) => {
  if (node.tag === tag) into.push(node);
  for (const child of node.childNodes ?? []) tagged(child, tag, into);
  return into;
};

const found = (node, tag) => tagged(node, tag)[0];

const walked = (root, path) => {
  let node = root;
  for (const index of path) {
    node = node.firstChild;
    for (let step = 0; step < index; step += 1) node = node.nextSibling;
  }
  return node;
};

const handles = (node, type) => {
  for (let held = node; held !== null && held !== undefined; held = held.parentNode) {
    const on = held.$$on?.[type];
    if (on !== undefined && (on.b !== undefined || on.attribute !== undefined)) return true;
    const b = held.$$block;
    if (b !== undefined) {
      const root = held;
      const hit = b.form.holes.some((hole) => {
        if (hole.kind !== "event" || hole.event !== type) return false;
        const at = walked(root, hole.path);
        return at === node || at.contains(node);
      });
      if (hit) return true;
    }
  }
  return false;
};

const fired = (node, type, extra = {}) => {
  const bubbles = type !== "blur" && type !== "focus";
  const path = [];
  for (let at = node, seen = node; at !== null && at !== undefined; ) {
    path.push({ at, seen });
    if (at.parentNode === null && at.host !== undefined) {
      at = at.host;
      seen = at;
    } else {
      at = at.parentNode;
    }
  }
  let current = node;
  let halted = false;
  let heard = false;
  const happened = {
    ...extra,
    type,
    bubbles,
    get target() { return current; },
    get cancelBubble() { return halted; },
    stopPropagation() { stopped += 1; halted = true; },
    preventDefault() { prevented += 1; },
  };
  const run = ({ at, seen }, capture) => {
    current = seen;
    for (const listener of [...(at.listeners?.[type] ?? [])]) {
      if (listener.capture !== capture) continue;
      heard = true;
      if (listener.once) at.removeEventListener(type, listener.handler, { capture });
      listener.handler(happened);
    }
  };
  for (const step of [...path].reverse()) if (!halted) run(step, true);
  for (const step of path) {
    if (!halted && (bubbles || step.at === step.seen)) run(step, false);
  }
  return heard;
};

const typed = (node, written) => {
  node.value = written;
  fired(node, "input");
};

const launched = async (flags) => {
  await import("./main.js");
  const host = make("body");
  document.body = host;
  globalThis.Dartea.Main.init({ node: host, flags });
  await new Promise((settle) => setTimeout(settle));
  return host;
};

const mounted = () => launched(undefined);
|}

let dom_stub = dom ^ {|const clicked = (node) => {
  if (handles(node, "click")) return fired(node, "click");
  for (const child of node.childNodes ?? []) if (clicked(child)) return true;
  return false;
};

const listening = (node) => {
  if (handles(node, "click")) return node;
  for (const child of node.childNodes ?? []) {
    const inside = listening(child);
    if (inside) return inside;
  }
  return undefined;
};

const host = await mounted();
const first = shown(host);
const button = listening(host);
created = 0;
replaced = 0;
clicked(host);
clicked(host);
console.log(
  first +
    " -> " +
    shown(host) +
    " (created " +
    created +
    ", replaced " +
    replaced +
    ", same node " +
    (listening(host) === button) +
    ")",
);
|}

let typing_program = {|module Main exposing (main)

import Browser
import Html exposing (Html, div, form, input, text)
import Html.Attributes exposing (value)
import Html.Events exposing (onInput, onSubmit)


type Msg
    = Typed String
    | Sent


update : Msg -> String -> String
update msg model =
    case msg of
        Typed given ->
            given

        Sent ->
            model ++ "!"


view : String -> Html Msg
view model =
    form [ onSubmit Sent ]
        [ input [ value model, onInput Typed ] []
        , div [] [ text ("<" ++ model ++ ">") ]
        ]


main : Program () String Msg
main =
    Browser.sandbox { init = "", update = update, view = view }
|}

let typing_stub = dom ^ {|const host = await mounted();
typed(found(host, "input"), "ok");
const shownTyped = shown(found(host, "div"));
fired(found(host, "form"), "submit");
console.log(
  shownTyped +
    " -> " +
    shown(found(host, "div")) +
    " (stopped " +
    stopped +
    ", prevented " +
    prevented +
    ", value " +
    JSON.stringify(found(host, "input").value) +
    ")",
);
|}

let mapped_program = {|module Main exposing (main)

import Browser
import Html exposing (Html, button, div, text)
import Html.Attributes
import Html.Events exposing (onClick)


type Inner
    = Poked


type Middle
    = Wrapped Inner


type Deep
    = Deep Inner


type Msg
    = Left Int Middle
    | Right Inner
    | Third Deep


poker : Html Inner
poker =
    button [ onClick Poked ] [ text "poke" ]


mapped : Html Deep
mapped =
    button [ Html.Attributes.map Deep (onClick Poked) ] [ text "attr" ]


update : Msg -> String -> String
update msg model =
    case msg of
        Left depth (Wrapped Poked) ->
            model ++ "L" ++ String.fromInt depth

        Right Poked ->
            model ++ "R"

        Third (Deep Poked) ->
            model ++ "A"


view : String -> Html Msg
view model =
    div []
        [ Html.map (Left (String.length model)) (Html.map Wrapped poker)
        , Html.map Right poker
        , Html.map Third mapped
        , div [] [ text ("[" ++ model ++ "]") ]
        ]


main : Program () String Msg
main =
    Browser.sandbox { init = "", update = update, view = view }
|}

let mapped_stub = dom ^ {|const host = await mounted();
const [left, right, third] = tagged(host, "button");
created = 0;
for (const which of [left, right, third, left]) fired(which, "click");
console.log(
  shown(host),
  "(created",
  created,
  ", same buttons",
  tagged(host, "button")[0] === left,
  ")",
);
|}

let field_program = {|module Main exposing (main)

import Browser
import Html exposing (Html, div, input)
import Html.Attributes exposing (class, type_, value)


type Msg
    = Bumped


update : Msg -> Int -> Int
update _ model =
    model + 1


view : Int -> Html Msg
view model =
    div [ class "wrap" ]
        [ input [ type_ "text", value (String.fromInt model) ] [] ]


main : Program () Int Msg
main =
    Browser.sandbox { init = 3, update = update, view = view }
|}

let property_stub = dom ^ {|const host = await mounted();
const field = found(host, "input");
console.log(
  "property " +
    JSON.stringify(field.value) +
    ", attribute " +
    JSON.stringify(field.attributes.value) +
    ", class " +
    JSON.stringify(found(host, "div").className),
);
|}

let counted_program = {|module Main exposing (main)

import Browser
import Html exposing (Html, button, div, text)
import Html.Attributes exposing (style)
import Html.Events exposing (onClick)
import VirtualDom


type Msg
    = Bumped
    | Painted
    | Stripped


type alias Model =
    { count : Int, colour : String, marked : Bool }


update : Msg -> Model -> Model
update msg model =
    case msg of
        Bumped ->
            { model | count = model.count + 1 }

        Painted ->
            { model | colour = "green" }

        Stripped ->
            { model | marked = False }


mark : Model -> List (Html.Attribute Msg)
mark model =
    if model.marked then
        [ VirtualDom.attribute "data-mark" "yes" ]

    else
        []


nest : Int -> Model -> Html Msg
nest depth model =
    if depth == 0 then
        div
            (VirtualDom.attribute "data-level" "leaf"
                :: style "color" model.colour
                :: mark model
            )
            [ text (String.fromInt model.count) ]

    else
        div
            [ VirtualDom.attribute "data-level" (String.fromInt depth)
            , style "color" "blue"
            ]
            [ nest (depth - 1) model ]


view : Model -> Html Msg
view model =
    div []
        [ button [ onClick Bumped ] [ text "b" ]
        , button [ onClick Painted ] [ text "p" ]
        , button [ onClick Stripped ] [ text "s" ]
        , nest 6 model
        ]


main : Program () Model Msg
main =
    Browser.sandbox
        { init = { count = 0, colour = "red", marked = True }
        , update = update
        , view = view
        }
|}

let counted_stub = dom ^ {|const host = await mounted();
const [bump, paint, strip] = tagged(host, "button");
const counted = (which) => {
  attributed = 0;
  styled = 0;
  erased = 0;
  written = 0;
  fired(which, "click");
  return [attributed, styled, erased, written].join("/");
};
console.log(
  "bump " +
    counted(bump) +
    " | paint " +
    counted(paint) +
    " | strip " +
    counted(strip) +
    " | " +
    JSON.stringify(shown(host)),
);
|}

let task_program = {|module Main exposing (main)

import Browser
import Html exposing (Html, div, text)
import Task exposing (Task)


type Msg
    = Told String


update : Msg -> String -> ( String, Cmd Msg )
update msg model =
    case msg of
        Told written ->
            ( model ++ written, Cmd.none )


chained : Task String String
chained =
    Task.succeed "a"
        |> Task.andThen (\one -> Task.succeed (one ++ "b"))
        |> Task.andThen (\two -> Task.fail (two ++ "!"))
        |> Task.onError (\reason -> Task.succeed (reason ++ "recovered"))


skipped : Task String String
skipped =
    Task.fail "boom"
        |> Task.andThen (\_ -> Task.succeed "NOT")


listed : Task String String
listed =
    Task.sequence [ Task.succeed "1", Task.succeed "2", Task.succeed "3" ]
        |> Task.map (String.join "")


shown : Result String String -> Msg
shown outcome =
    case outcome of
        Ok value ->
            Told ("ok:" ++ value ++ " ")

        Err reason ->
            Told ("err:" ++ reason ++ " ")


view : String -> Browser.Document Msg
view model =
    { title = "tasks", body = [ div [] [ text model ] ] }


main : Program () String Msg
main =
    Browser.document
        { init =
            \_ ->
                ( ""
                , Cmd.batch
                    [ Task.attempt shown chained
                    , Task.attempt shown skipped
                    , Task.attempt shown listed
                    ]
                )
        , view = view
        , update = update
        , subscriptions = \_ -> Sub.none
        }
|}

let task_stub = dom ^ {|const host = await launched(null);
console.log(shown(host).trim());
|}

let mapped_command_program = {|module Main exposing (main)

import Browser
import Html exposing (Html, div, text)
import Task exposing (Task)


type Inner
    = Reported String


type Msg
    = Wrapped Inner


update : Msg -> String -> ( String, Cmd Msg )
update msg model =
    case msg of
        Wrapped (Reported written) ->
            ( model ++ written, Cmd.none )


inner : Cmd Inner
inner =
    Cmd.batch
        [ Task.attempt told (Task.succeed "one")
        , Task.attempt told (Task.fail "two")
        ]


told : Result String String -> Inner
told outcome =
    case outcome of
        Ok value ->
            Reported ("ok:" ++ value ++ " ")

        Err reason ->
            Reported ("err:" ++ reason ++ " ")


view : String -> Browser.Document Msg
view model =
    { title = "mapped", body = [ div [] [ text model ] ] }


main : Program () String Msg
main =
    Browser.document
        { init = \_ -> ( "", Cmd.map Wrapped inner )
        , view = view
        , update = update
        , subscriptions = \_ -> Sub.none
        }
|}

let ticking_program = {|module Main exposing (main)

import Browser
import Html exposing (Html, button, div, text)
import Html.Events exposing (onClick)
import Time


type Msg
    = Ticked Time.Posix
    | Stopped


type alias Model =
    { ticks : Int, watching : Bool }


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Ticked _ ->
            ( { model | ticks = model.ticks + 1 }, Cmd.none )

        Stopped ->
            ( { model | watching = False }, Cmd.none )


view : Model -> Browser.Document Msg
view model =
    { title = "ticks"
    , body =
        [ div [] [ button [ onClick Stopped ] [ text "stop" ] ]
        , div [] [ text (String.fromInt model.ticks) ]
        ]
    }


main : Program () Model Msg
main =
    Browser.document
        { init = \_ -> ( { ticks = 0, watching = True }, Cmd.none )
        , view = view
        , update = update
        , subscriptions =
            \model ->
                if model.watching then
                    Time.every 1000 Ticked

                else
                    Sub.none
        }
|}

let ticking_stub = dom ^ {|const host = await launched(null);
const counted = () => shown(host.childNodes[1]);
const opening = timers.size;
ticked();
ticked();
const beating = counted();
const kept = timers.size;
fired(tagged(host, "button")[0], "click");
const cleared = timers.size;
ticked();
console.log(
  "timers " +
    opening +
    " | ticks " +
    beating +
    " | still " +
    kept +
    " | after stop " +
    cleared +
    " | silent " +
    counted(),
);
|}

let port_program = {|port module Main exposing (main)

import Browser
import Html exposing (Html, button, div, text)
import Html.Events exposing (onClick)
import Json.Decode exposing (Value)


port saved : String -> Cmd msg


port arrived : (String -> msg) -> Sub msg


type Msg
    = Sent
    | Got String


update : Msg -> String -> ( String, Cmd Msg )
update msg model =
    case msg of
        Sent ->
            ( model, saved ("out:" ++ model) )

        Got written ->
            ( model ++ written, Cmd.none )


view : String -> Browser.Document Msg
view model =
    { title = "ports"
    , body = [ div [] [ button [ onClick Sent ] [ text "send" ], text model ] ]
    }


main : Program () String Msg
main =
    Browser.document
        { init = \_ -> ( "", Cmd.none )
        , view = view
        , update = update
        , subscriptions = \_ -> arrived Got
        }
|}

let port_stub = dom ^ {|const host = make("body");
await import("./main.js");
document.body = host;
const app = globalThis.Dartea.Main.init({ node: host, flags: null });
const heard = [];
app.ports.saved.subscribe((value) => heard.push(value));
app.ports.arrived.send("fromJs");
fired(tagged(host, "button")[0], "click");
app.ports.arrived.send("more");
await new Promise((settle) => setTimeout(settle));
console.log(shown(host) + " | outgoing " + JSON.stringify(heard));
|}

let guarded_program = {|module Main exposing (main)

import Browser
import Html exposing (Html)
import Html.Attributes exposing (href)
import Json.Encode
import VirtualDom


type Msg
    = Ignored


update : Msg -> Int -> Int
update _ model =
    model


link : String -> Html Msg
link written =
    VirtualDom.node "a" [ href written ] []


view : Int -> Html Msg
view _ =
    VirtualDom.node "div"
        []
        [ VirtualDom.node "script" [] []
        , VirtualDom.nodeNS "http://www.w3.org/2000/svg"
            "svg"
            [ VirtualDom.attributeNS "http://www.w3.org/1999/xlink"
                "xlink:href"
                "#icon"
            , VirtualDom.attribute "viewBox" "0 0 10 10"
            ]
            []
        , link "javascript:alert(1)"
        , link "   JaVaScRiPt:alert(2)"
        , link "java\tscript:alert(3)"
        , link "data:text/html,<b>"
        , link "/safe"
        , VirtualDom.node "b" [ VirtualDom.attribute "onclick" "boom()" ] []
        , VirtualDom.node "i"
            [ VirtualDom.property "innerHTML" (Json.Encode.string "<b>") ]
            []
        ]


main : Program () Int Msg
main =
    Browser.sandbox { init = 0, update = update, view = view }
|}

let guarded_stub = dom ^ {|const host = await mounted();
const kids = host.childNodes[0].childNodes;
const svg = kids[1];
console.log(
  [
    "script " + kids[0].tag,
    "svg " + svg.namespace,
    "xlink " + svg.namespaces["xlink:href"] + " " + svg.attributes["xlink:href"],
    "viewBox " + svg.namespaces.viewBox,
    "hrefs " + JSON.stringify(kids.slice(2, 7).map((node) => node.href)),
    "onclick " + JSON.stringify(kids[7].attributes),
    "innerHTML " + JSON.stringify(kids[8]["data-innerHTML"]),
  ].join(" | "),
);
|}

let lazy_program = {|module Main exposing (main)

import Browser
import Html exposing (Html, button, div, text)
import Html.Attributes exposing (style)
import Html.Events exposing (onClick)
import Html.Lazy


type Msg
    = Bumped
    | Renamed


type alias Model =
    { count : Int, label : String }


update : Msg -> Model -> Model
update msg model =
    case msg of
        Bumped ->
            { model | count = model.count + 1 }

        Renamed ->
            { model | label = model.label ++ "!" }


tile : String -> Html Msg
tile written =
    div [ style "color" written ] [ text written ]


v1 : String -> Html Msg
v1 a =
    tile (a)


v2 : String -> String -> Html Msg
v2 a b =
    tile (a ++ b)


v3 : String -> String -> String -> Html Msg
v3 a b c =
    tile (a ++ b ++ c)


v4 : String -> String -> String -> String -> Html Msg
v4 a b c d =
    tile (a ++ b ++ c ++ d)


v5 : String -> String -> String -> String -> String -> Html Msg
v5 a b c d e =
    tile (a ++ b ++ c ++ d ++ e)


v6 : String -> String -> String -> String -> String -> String -> Html Msg
v6 a b c d e f =
    tile (a ++ b ++ c ++ d ++ e ++ f)


v7 : String -> String -> String -> String -> String -> String -> String -> Html Msg
v7 a b c d e f g =
    tile (a ++ b ++ c ++ d ++ e ++ f ++ g)


v8 : String -> String -> String -> String -> String -> String -> String -> String -> Html Msg
v8 a b c d e f g h =
    tile (a ++ b ++ c ++ d ++ e ++ f ++ g ++ h)


view : Model -> Html Msg
view model =
    div []
        [ button [ onClick Bumped ] [ text "b" ]
        , button [ onClick Renamed ] [ text "r" ]
        , div [] [ text (String.fromInt model.count) ]
        , Html.Lazy.lazy v1 model.label
        , Html.Lazy.lazy2 v2 model.label "2"
        , Html.Lazy.lazy3 v3 model.label "2" "3"
        , Html.Lazy.lazy4 v4 model.label "2" "3" "4"
        , Html.Lazy.lazy5 v5 model.label "2" "3" "4" "5"
        , Html.Lazy.lazy6 v6 model.label "2" "3" "4" "5" "6"
        , Html.Lazy.lazy7 v7 model.label "2" "3" "4" "5" "6" "7"
        , Html.Lazy.lazy8 v8 model.label "2" "3" "4" "5" "6" "7" "8"
        ]


main : Program () Model Msg
main =
    Browser.sandbox
        { init = { count = 0, label = "-" }, update = update, view = view }
|}

let lazy_stub = dom ^ {|const host = await mounted();
const [bump, rename] = tagged(host, "button");
styled = 0;
fired(bump, "click");
const quiet = styled;
styled = 0;
fired(rename, "click");
console.log(
  shown(host) +
    " (skipped " +
    quiet +
    ", recomputed " +
    styled +
    ")",
);
|}

let reshaped_program = {|module Main exposing (main)

import Browser
import Html exposing (Html, button, div, text)
import Html.Events exposing (onClick)


type Inner
    = Poked


type Msg
    = Flipped
    | Wrapped Inner


type alias Model =
    { flipped : Bool, log : String }


update : Msg -> Model -> Model
update msg model =
    case msg of
        Flipped ->
            { model | flipped = not model.flipped }

        Wrapped Poked ->
            { model | log = model.log ++ "P" }


inner : Bool -> Html Inner
inner flipped =
    if flipped then
        div [ onClick Poked ] [ text "block" ]

    else
        text "flat"


view : Model -> Html Msg
view model =
    div []
        [ button [ onClick Flipped ] [ text "flip" ]
        , Html.map Wrapped (inner model.flipped)
        , div [] [ text ("[" ++ model.log ++ "]") ]
        ]


main : Program () Model Msg
main =
    Browser.sandbox
        { init = { flipped = False, log = "" }, update = update, view = view }
|}

let reshaped_stub = dom ^ {|const host = await mounted();
const flip = tagged(host, "button")[0];
const listening = () => tagged(host, "div").find((node) => handles(node, "click"));
fired(flip, "click");
fired(listening(), "click");
fired(flip, "click");
fired(flip, "click");
fired(listening(), "click");
console.log(shown(host));
|}

let keyed_program = {|module Main exposing (main)

import Browser
import Html exposing (Html, button, div, li, text)
import Html.Events exposing (onClick)
import Html.Keyed


type Msg
    = Prepended
    | Reversed


update : Msg -> List Int -> List Int
update msg model =
    case msg of
        Prepended ->
            (0 - List.length model) :: model

        Reversed ->
            List.reverse model


row : Int -> ( String, Html Msg )
row n =
    ( String.fromInt n, li [] [ text (String.fromInt n) ] )


view : List Int -> Html Msg
view model =
    div []
        [ button [ onClick Prepended ] [ text "add" ]
        , button [ onClick Reversed ] [ text "flip" ]
        , Html.Keyed.ul [] (List.map row model)
        ]


main : Program () (List Int) Msg
main =
    Browser.sandbox { init = List.range 1 10, update = update, view = view }
|}

let keyed_stub = dom ^ {|const host = await mounted();
const list = found(host, "ul");
const kept = list.childNodes[0];
const rows = () => list.childNodes.map(shown).join(",");
const [prepend, flip] = tagged(host, "button");
created = 0;
fired(prepend, "click");
const inserted = rows() + " (created " + created + ", kept " + (list.childNodes[1] === kept) + ")";
created = 0;
fired(flip, "click");
console.log(
  inserted +
    " -> " +
    rows() +
    " (created " +
    created +
    ", kept " +
    (list.childNodes[9] === kept) +
    ")",
);
|}

let todomvc_stub = dom ^ {|const host = await launched(null);
const listed = () => tagged(host, "li").slice(0, 2).map(shown).join(" / ");
const field = tagged(host, "input").find((node) => node.className === "new-todo");
typed(field, "milk");
fired(field, "keydown", { keyCode: 13 });
typed(field, "cat");
fired(field, "keydown", { keyCode: 13 });
const added = listed();
fired(tagged(host, "label").find((node) => handles(node, "dblclick")), "dblclick");
const editing = tagged(host, "input").find((node) => node.className === "edit");
typed(editing, "kefir");
fired(editing, "blur");
const edited = listed();
fired(tagged(host, "input").filter((node) => node.className === "toggle")[0], "click");
fired(tagged(host, "button").filter((node) => node.className === "destroy")[0], "click");
console.log(
  document.title +
    " | added " +
    added +
    " | edited " +
    edited +
    " | left " +
    listed() +
    " | " +
    tagged(host, "span").map(shown).join(" "),
);
|}

let forms_program = {|module Main exposing (main)

import Browser
import Html exposing (Html, button, div, span, text)
import Html.Attributes exposing (class)
import Html.Events exposing (onClick)


type Status
    = Running
    | Queued
    | Done
    | NeedsYou
    | Failed


type alias Node =
    { id : Int, status : Status }


type Msg
    = Advanced


next : Status -> Status
next status =
    case status of
        Running ->
            Queued

        Queued ->
            Done

        Done ->
            NeedsYou

        NeedsYou ->
            Failed

        Failed ->
            Running


update : Msg -> List Node -> List Node
update msg nodes =
    case msg of
        Advanced ->
            List.map (\node -> { node | status = next node.status }) nodes


viewNode : Node -> Html Msg
viewNode node =
    case node.status of
        Failed ->
            div [] [ span [] [ text "down" ], span [] [ text (String.fromInt node.id) ] ]

        _ ->
            let
                ( name, word ) =
                    case node.status of
                        Running ->
                            ( "running", "работает" )

                        Queued ->
                            ( "queued", "в очереди" )

                        Done ->
                            ( "done", "готово" )

                        _ ->
                            ( "needs-you", "ждёт тебя" )
            in
            div [ class ("node " ++ name) ]
                [ span [] [ text ("agent-" ++ String.fromInt node.id) ]
                , span [] [ text word ]
                ]


view : List Node -> Html Msg
view nodes =
    div []
        [ button [ onClick Advanced ] [ text "next" ]
        , div [] (List.map viewNode nodes)
        ]


main : Program () (List Node) Msg
main =
    Browser.sandbox
        { init = [ { id = 1, status = Running }, { id = 2, status = NeedsYou } ]
        , update = update
        , view = view
        }
|}

let forms_stub = dom ^ {|const host = await mounted();
const list = tagged(host, "div")[1];
const rows = [...list.childNodes];
const spans = rows.flatMap((row) => row.childNodes);
const seen = () => rows.map((row) => (row.className ?? "-") + ":" + shown(row)).join(",");
const steps = [seen()];
replaced = 0;
for (let step = 0; step < 5; step += 1) {
  fired(tagged(host, "button")[0], "click");
  steps.push(seen());
}
const kept =
  list.childNodes.every((row, at) => row === rows[at]) &&
  rows.flatMap((row) => row.childNodes).every((span, at) => span === spans[at]);
console.log(steps.join(" | ") + " (replaced " + replaced + ", kept " + kept + ")");
|}

let latest_program = {|module Main exposing (main)

import Browser
import Browser.Events
import Html exposing (button, div, text)
import Html.Events exposing (onClick)
import Json.Decode as Decode
import Time


type alias Model =
    { step : Int, total : Int }


type Msg
    = Stepped
    | Added Int


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Stepped ->
            ( { model | step = model.step * 10 }, Cmd.none )

        Added amount ->
            ( { model | total = model.total + amount }, Cmd.none )


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ Time.every 1000 (\_ -> Added model.step)
        , Sub.map Added
            (Browser.Events.onKeyDown
                (Decode.map (\code -> model.step * code) (Decode.field "keyCode" Decode.int))
            )
        ]


main : Program () Model Msg
main =
    Browser.document
        { init = \_ -> ( { step = 1, total = 0 }, Cmd.none )
        , view =
            \model ->
                { title = "latest"
                , body = [ div [] [ button [ onClick Stepped ] [ text "step" ], text (String.fromInt model.total) ] ]
                }
        , update = update
        , subscriptions = subscriptions
        }
|}

let latest_stub = dom ^ {|const pressed = new Map();
document.addEventListener = (type, listener) => pressed.set(type, listener);
document.removeEventListener = (type) => pressed.delete(type);
const host = await launched(null);
const totals = [];
const total = () => totals.push(shown(host.childNodes[0].childNodes[1]));
ticked();
total();
pressed.get("keydown")({ keyCode: 2 });
total();
fired(tagged(host, "button")[0], "click");
ticked();
total();
pressed.get("keydown")({ keyCode: 2 });
total();
console.log(totals.join(" ") + " | timers " + timers.size + " | keys " + pressed.size);
|}

let shadowed_program = {|module Main exposing (main)

import Browser
import Html exposing (Html, div, node, text)
import Html.Attributes exposing (property)
import Html.Events exposing (on, stopPropagationOn)
import Json.Decode as Decode
import Json.Encode as Encode


type Msg
    = Drafted String
    | Pressed


type alias Model =
    { draft : String, pressed : Int }


update : Msg -> Model -> Model
update msg model =
    case msg of
        Drafted draft ->
            { model | draft = draft }

        Pressed ->
            { model | pressed = model.pressed + 1 }


drafted : Decode.Decoder Msg
drafted =
    Decode.map Drafted (Decode.at [ "target", "value" ] Decode.string)


view : Model -> Html Msg
view model =
    div []
        [ node "x-field"
            [ property "value" (Encode.string model.draft)
            , on "input" drafted
            , on "focus" drafted
            , stopPropagationOn "keydown" (Decode.succeed ( Pressed, True ))
            ]
            []
        , div [] [ text (model.draft ++ " " ++ String.fromInt model.pressed) ]
        ]


main : Program () Model Msg
main =
    Browser.sandbox { init = { draft = "", pressed = 0 }, update = update, view = view }
|}

let shadowed_stub = dom ^ {|const host = await mounted();
const outside = make("html");
outside.appendChild(host);
let escaped = 0;
outside.addEventListener("keydown", () => { escaped += 1; });
const field = found(host, "x-field");
const inner = new Shadow(field).appendChild(make("input"));
let heard = 0;
inner.addEventListener("input", () => { field.value = inner.value; });
inner.addEventListener("focus", () => { field.value = "focused"; });
inner.addEventListener("keydown", () => { heard += 1; });
const steps = [];
const seen = () => steps.push(shown(tagged(host, "div")[1]));
typed(inner, "тест");
seen();
fired(inner, "focus");
seen();
fired(inner, "keydown");
seen();
console.log(steps.join(" | ") + " (heard " + heard + ", escaped " + escaped + ", stopped " + stopped + ")");
|}

let setting name ~default = Option.fold ~none:default ~some:int_of_string (Sys.getenv_opt name)

let indented margin = List.map (fun line -> if String.equal line "" then line else String.make margin ' ' ^ line)

let runs_of ~look =
  dom
  ^ Printf.sprintf
      {|const print = console.log;
let runs = 0;
console.log = () => { runs += 1; };
const seats = new Map();
const host = await mounted();
const look = () => {
  print(%s);
  runs = 0;
};
look();
for (const button of tagged(host, "button")) {
  fired(button, "click");
  await new Promise((settle) => setTimeout(settle));
  look();
}
|}
      look

let seeded = QCheck_ounit.to_ounit2_test_list ~rand:(Random.State.make [| setting "DARTEA_SEED" ~default:0 |])
