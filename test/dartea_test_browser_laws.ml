open QCheck2

let gen_worker name =
  let words = Printf.sprintf in
  let gen_id = Gen.map (words "\"%s\"") (Gen.oneof_list [ "one"; "two"; "late"; "never" ]) in
  let gen_place = Gen.map (words "%d.5") (Gen.int_range 0 300) in
  let gen_time = Gen.map (fun micros -> words "%d.%03d" (micros / 1000) (micros mod 1000)) (Gen.int_range 1000 60000) in
  let gen_touch = Gen.map2 (fun verb -> words "done \"%s\" (Dom.%s %s)" verb verb) (Gen.oneof_list [ "focus"; "blur" ]) gen_id in
  let gen_dom =
    Gen.oneof
      [
        gen_touch;
        Gen.return "Task.map viewport Dom.getViewport";
        Gen.map (words "Task.map viewport (Dom.getViewportOf %s)") gen_id;
        Gen.map (words "Task.map element (Dom.getElement %s)") gen_id;
        Gen.map2 (words "done \"scroll\" (Dom.setViewport %s %s)") gen_place gen_place;
        Gen.map3 (words "done \"scroll\" (Dom.setViewportOf %s %s %s)") gen_id gen_place gen_place;
      ]
  in
  let rec gen_task gen_leaf size =
    if size = 0 then gen_leaf
    else
      let gen_inner = gen_task gen_leaf (size / 2) in
      Gen.oneof_weighted
        [
          (2, gen_leaf);
          (3, Gen.map2 (words "Task.map2 (++) (%s) (%s)") gen_inner gen_inner);
          (2, Gen.map2 (words "((%s) |> Task.onError (\\_ -> %s))") gen_inner gen_inner);
          (2, Gen.map2 (words "(Process.sleep %s |> Task.andThen (\\_ -> %s))") gen_time gen_inner);
          (1, Gen.map2 (words "(Process.spawn (%s) |> Task.andThen (\\_ -> %s))") (gen_task gen_touch (size / 2)) gen_inner);
        ]
  in
  let gen_command gen_leaf = Gen.map (words "Task.attempt Did (%s)") (Gen.bind (Gen.int_range 0 6) (gen_task gen_leaf)) in
  let gen_watch =
    let gen_frames =
      Gen.map2
        (fun wrap frames -> words wrap frames)
        (Gen.oneof_list [ format_of_string "%s"; "Sub.map identity (%s)" ])
        (Gen.oneof_list [ "Events.onAnimationFrame Frame"; "Events.onAnimationFrameDelta Delta" ])
    in
    Gen.map
      (fun all -> words "Sub.batch [ %s ]" (String.concat ", " all))
      (Gen.list_size (Gen.int_range 0 3)
         (Gen.map3
            (words "if modBy %d model.n < %d then %s else Sub.none")
            (Gen.int_range 2 5) (Gen.int_range 1 4) gen_frames))
  in
  let gen_program =
    Gen.map3
      (fun (opening, later) watched (at, time) ->
        words
          {|module %s exposing (main)

import Browser.Dom as Dom
import Browser.Events as Events
import Process
import Task exposing (Task)
import Time


type Msg
    = Did (Result Dom.Error String)
    | Frame Time.Posix
    | Delta Float
    | Poke


type alias Model =
    { name : String, n : Int }


say : Model -> String -> Model
say model text =
    let
        _ =
            Debug.log ("%s " ++ model.name) text
    in
    model


count : Model -> Model
count model =
    { model | n = model.n + 1 }


done : String -> Task x () -> Task x String
done word =
    Task.map (\_ -> word)


numbers : List Float -> String
numbers all =
    String.join "," (List.map String.fromFloat all)


viewport : Dom.Viewport -> String
viewport found =
    numbers [ found.scene.width, found.scene.height, found.viewport.x, found.viewport.y, found.viewport.width, found.viewport.height ]


element : Dom.Element -> String
element found =
    numbers
        [ found.scene.width, found.scene.height, found.viewport.x, found.viewport.y, found.viewport.width, found.viewport.height
        , found.element.x, found.element.y, found.element.width, found.element.height
        ]


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Did (Ok text) ->
            ( say model text, Cmd.none )

        Did (Err (Dom.NotFound id)) ->
            ( say model ("no " ++ id), Cmd.none )

        Frame time ->
            ( count (say model ("frame " ++ String.fromInt (Time.posixToMillis time))), if model.n == %d then %s else Cmd.none )

        Delta span ->
            ( count (say model ("delta " ++ String.fromFloat span)), Cmd.none )

        Poke ->
            ( count (say model "poke"), Cmd.none )


main : Program String Model Msg
main =
    Platform.worker
        { init =
            \name ->
                ( { name = name, n = 0 }
                , Cmd.batch [ %s, Task.perform (\_ -> Poke) (Process.sleep %s), Task.perform (\_ -> Poke) (Process.sleep 120.25) ]
                )
        , update = update
        , subscriptions = \model -> %s
        }
|}
          name name at later opening time watched)
      (Gen.pair (gen_command gen_dom) (gen_command gen_touch))
      gen_watch
      (Gen.pair (Gen.int_range 0 6) gen_time)
  in
  let gen_script =
    let gen_node id =
      Gen.map
        (fun sizes -> words "%s: node(\"%s\", [%s])" id id (String.concat ", " (List.map string_of_int sizes)))
        (Gen.list_size (Gen.return 8) (Gen.int_range 0 400))
    in
    Gen.map3
      (fun nodes page (later, appears) ->
        words
          {|await clock.alone(async () => {
  clock.hear("%s");
  const late = { %s };
  furnish({ %s }, [%s]);
  await clock.pass(%d);
  Program.init({ flags: "a" });
  await clock.pass(%d);
  Object.assign(nodes, late);
  await clock.pass(300);
  heard.push(clock.told());
});
|}
            name (List.nth nodes 2)
            (String.concat ", " (List.filteri (fun at _ -> at < 2) nodes))
            (String.concat ", " (List.map string_of_int page))
            later appears)
      (Gen.flatten_list (List.map gen_node [ "one"; "two"; "late" ]))
      (Gen.list_size (Gen.return 10) (Gen.int_range 0 900))
      (Gen.pair (Gen.int_range 1 40) (Gen.int_range 1 80))
  in
  Gen.map2 (fun program script -> { Dartea_test_worker_laws.program; script }) gen_program gen_script

let suite =
  let page =
    {|
const sizes = ["scrollWidth", "scrollHeight", "offsetWidth", "offsetHeight", "clientWidth", "clientHeight"];
const sized = (given) => Object.fromEntries(sizes.map((name, at) => [name, given[at]]));
let nodes = {};
const node = (id, given) => ({
  ...sized(given),
  scrollLeft: 0,
  scrollTop: 0,
  focus: () => clock.say("focus " + id),
  blur: () => clock.say("blur " + id),
  getBoundingClientRect: () => ({ left: given[6] - window.pageXOffset, top: given[7] - window.pageYOffset, width: given[2], height: given[3] }),
});
const furnish = (made, given) => {
  nodes = made;
  Object.assign(document.body, sized(given));
  Object.assign(document.documentElement, sized(given.slice(4)));
  window.pageXOffset = 0;
  window.pageYOffset = 0;
};
globalThis.document = {
  body: {},
  documentElement: {},
  location: {},
  getElementById: (id) => nodes[id] ?? null,
  addEventListener: () => {},
  removeEventListener: () => {},
};
globalThis.window = {
  document,
  addEventListener: () => {},
  removeEventListener: () => {},
  scroll: (x, y) => {
    clock.say("scroll " + x + " " + y);
    Object.assign(window, { pageXOffset: x, pageYOffset: y });
  },
};|}
  in
  let ground =
    {
      Dartea_test_worker_laws.packages = [ ("elm/browser", "1.0.2"); ("elm/time", "1.0.0") ];
      indirect = [ ("elm/html", "1.0.0"); ("elm/url", "1.0.0"); ("elm/virtual-dom", "1.0.3") ];
      opening = Dartea_test_process_laws.clock ^ page;
      pause = 1;
    }
  in
  let by_dartea size = Dartea_test_worker_laws.by_dartea ~size ~ground in
  let agree = Dartea_test_worker_laws.agree ~gen_worker in
  Sample.seeded
    (agree ~name:"frames and the page answer the same when minified" (by_dartea Readable) (by_dartea Minified)
    :: Option.fold ~none:[]
         ~some:(fun elm ->
           [ agree ~name:"frames and the page answer as Elm's do" (Dartea_test_worker_laws.by_elm ~elm ~ground) (by_dartea Readable) ])
         (Sys.getenv_opt "DARTEA_ELM"))
