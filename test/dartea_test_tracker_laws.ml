open QCheck2

(** Whether a program shows its progress while a request is on its way. *)
type sight = Midway | Afterwards

let gen_worker sight name =
  let words = Printf.sprintf in
  let gen_text = Gen.string_size ~gen:(Gen.oneof_list [ 'a'; '7'; ' ' ]) (Gen.int_range 0 6) in
  let gen_wide = Gen.map2 (fun text wide -> text ^ wide) gen_text (Gen.oneof_list [ ""; "é"; "😀" ]) in
  let gen_program =
    let gen_watch =
      Gen.map
        (fun trackers -> String.concat ", " (List.map (fun tracker -> words "Http.track \"%s\" (Moved \"%s\")" tracker tracker) trackers))
        (Gen.oneof_list [ [ "one"; "two" ]; [ "two" ]; [ "one"; "two" ]; [] ])
    in
    Gen.map2
      (fun body watched ->
        words
          {|port module %s exposing (main)

import Dict exposing (Dict)
import Http


port go%s : ({ path : String, tracker : Maybe String } -> msg) -> Sub msg


port stop%s : (String -> msg) -> Sub msg


port peek%s : (Int -> msg) -> Sub msg


port said%s : String -> Cmd msg


type alias Model =
    { base : String, sent : Dict String String, got : Dict String String }


type Msg
    = Go { path : String, tracker : Maybe String }
    | Stop String
    | Peek Int
    | Moved String Http.Progress
    | Told String String (Result Http.Error String)


body : Maybe String -> Http.Body
body tracker =
    if tracker == Just "one" then
        Http.stringBody "text/plain" "%s"

    else
        Http.emptyBody


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Go { path, tracker } ->
            let
                key =
                    Maybe.withDefault "none" tracker
            in
            ( { model | sent = Dict.remove key model.sent, got = Dict.remove key model.got }
            , Http.request
                { method = "POST"
                , headers = []
                , url = model.base ++ path
                , body = body tracker
                , expect = Http.expectString (Told path key)
                , timeout =
                    if String.startsWith "/late" path then
                        Just 120

                    else
                        Nothing
                , tracker = tracker
                }
            )

        Stop tracker ->
            ( model, Http.cancel tracker )

        Peek _ ->
            ( model, said%s (String.join "," (List.concatMap (\( key, value ) -> [ key, value ]) (Dict.toList model.sent ++ Dict.toList model.got))) )

        Moved key (Http.Sending { sent, size }) ->
            ( { model | sent = Dict.insert key (String.fromInt sent ++ "/" ++ String.fromInt size) model.sent }, Cmd.none )

        Moved key (Http.Receiving { received, size }) ->
            ( { model | got = Dict.insert key (String.fromInt received ++ "/" ++ Maybe.withDefault "?" (Maybe.map String.fromInt size)) model.got }, Cmd.none )

        Told path key result ->
            ( model
            , said%s
                (String.join ","
                    [ path
                    , case result of
                        Ok text ->
                            text

                        Err (Http.BadStatus code) ->
                            String.fromInt code

                        Err Http.Timeout ->
                            "timeout"

                        Err Http.NetworkError ->
                            "network"

                        Err _ ->
                            "other"
                    , Maybe.withDefault "-" (Dict.get key model.sent)
                    , Maybe.withDefault "-" (Dict.get key model.got)
                    ]
                )
            )


main : Program String Model Msg
main =
    Platform.worker
        { init = \base -> ( { base = base, sent = Dict.empty, got = Dict.empty }, Cmd.none )
        , update = update
        , subscriptions = \_ -> Sub.batch [ go%s Go, stop%s Stop, peek%s Peek, %s ]
        }
|}
          name name name name name body name name name name name
          (if String.equal watched "" then "Sub.none" else watched))
      (Gen.map (fun text -> "b" ^ text) gen_wide)
      gen_watch
  in
  let gen_script =
    let gen_app = Gen.oneof_list [ "a"; "b" ] in
    let speeds, peek =
      match sight with
      | Midway ->
          ( [ "held"; "held"; "late"; "soon" ],
            words "a.ports.peek%s.send(0);\nb.ports.peek%s.send(0);\n" name name )
      | Afterwards -> ([ "held"; "held"; "soon" ], "")
    in
    let gen_act =
      Gen.oneof_weighted
        [
          ( 5,
            Gen.map3
              (fun app (tracker, speed) (code, length, text) ->
                words "go(%s, \"%s\", %s, { speed: \"%s\", code: %d, sized: %s, text: \"%s\" });" app app tracker speed code length text)
              gen_app
              (Gen.pair (Gen.oneof_list [ "\"one\""; "\"one\""; "\"two\""; "null" ]) (Gen.oneof_list speeds))
              (Gen.triple (Gen.oneof_list [ 200; 200; 201; 404; 0 ]) (Gen.oneof_list [ "true"; "false" ]) gen_wide) );
          (2, Gen.map2 (fun app -> words "stop(%s, \"%s\", \"%s\");" app app) gen_app (Gen.oneof_list [ "one"; "two" ]));
          (3, Gen.map (words "await release(%d);") (Gen.int_range 0 9));
        ]
    in
    Gen.map
      (fun acts ->
        words
          {|const kept = [];
let opened = 0;
const last = new Map();
const cancelled = new Set();
let awaited;
const go = (app, name, tracker, answer) => {
  const path = "/" + answer.speed + "/%s/" + name + (opened += 1);
  answers.set(path, answer);
  last.set(name + tracker, path);
  if (answer.speed === "held") kept.push(path);
  else awaited = path;
  app.ports.go%s.send({ path, tracker });
};
const stop = (app, name, tracker) => {
  cancelled.add(last.get(name + tracker));
  app.ports.stop%s.send(tracker);
};
const release = async (at) => {
  if (kept.length === 0) return;
  const [path] = kept.splice(at %% kept.length, 1);
  if (cancelled.has(path)) return;
  for (let turn = 0; turn < 20 && !waiting.has(path); turn += 1) await tick();
  waiting.get(path)();
  awaited = path;
};
const answered = async () => {
  const told = () => awaited === undefined || heard.some((text) => text.includes(awaited + ","));
  for (let turn = 0; turn < 20 && !told(); turn += 1) await tick();
  awaited = undefined;
  await settled();
};
const a = Program.init({ flags: base });
const b = Program.init({ flags: base });
a.ports.said%s.subscribe((text) => heard.push("a:" + text));
b.ports.said%s.subscribe((text) => heard.push("b:" + text));
%swhile (kept.length > 0) {
  await answered();
  await release(0);
}
await answered();
|}
          name name name name name
          (String.concat "" (List.map (fun act -> words "await answered();\n%s%s\n" peek act) acts)))
      (Gen.list_size (Gen.int_range 3 9) gen_act)
  in
  Gen.map2 (fun program script -> { Dartea_test_worker_laws.program; script }) gen_program gen_script

let suite =
  let opening ~requester =
    Printf.sprintf
      {|const answers = new Map();
const waiting = new Map();
const server = require("node:http").createServer(async (request, response) => {
  for await (const chunk of request);
  const { speed, code, sized, text } = answers.get(request.url);
  const answer = () => {
    if (code === 0) return request.socket.destroy();
    response.writeHead(code, { "content-type": "text/plain; charset=utf-8", ...(sized ? { "content-length": Buffer.byteLength(text) } : {}) });
    if (!sized) response.flushHeaders();
    response.end(text);
  };
  if (speed === "soon") answer();
  else waiting.set(request.url, answer);
});
await new Promise((settle) => server.listen(0, "127.0.0.1", settle));
const base = "http://127.0.0.1:" + server.address().port;
%s
|}
      requester
  in
  let ground requester =
    {
      Dartea_test_worker_laws.packages = [ ("elm/http", "2.0.0") ];
      indirect = [ ("elm/bytes", "1.0.8"); ("elm/file", "1.0.5"); ("elm/time", "1.0.0") ];
      opening = opening ~requester;
      pause = 250;
    }
  in
  let by_dartea ?(requester = "") size = Dartea_test_worker_laws.by_dartea ~size ~ground:(ground requester) in
  let agree sight = Dartea_test_worker_laws.agree ~gen_worker:(gen_worker sight) in
  let borrowed jsdom =
    Printf.sprintf "const { XMLHttpRequest, ProgressEvent } = new (require(%S).JSDOM)(\"\", { url: base }).window;\nglobalThis.XMLHttpRequest = XMLHttpRequest;" jsdom
  in
  let moving jsdom =
    borrowed jsdom
    ^ {|
const send = XMLHttpRequest.prototype.send;
XMLHttpRequest.prototype.send = function (body) {
  send.call(this, body);
  const total = Buffer.byteLength(body ?? "");
  if (total === 0) return;
  const step = new ProgressEvent("progress", { loaded: 1, total, lengthComputable: true });
  this.upload.dispatchEvent(step);
};|}
  in
  let against_elm elm jsdom =
    agree Midway ~name:"a tracked request moves, ends and is cancelled as Elm's is"
      (Dartea_test_worker_laws.by_elm ~elm ~ground:(ground (moving jsdom)))
      (by_dartea ~requester:(moving jsdom) Readable)
  in
  let either_way jsdom =
    agree Afterwards ~name:"a tracked request ends the same with and without a page around"
      (by_dartea ~requester:(borrowed jsdom) Minified)
      (by_dartea Readable)
  in
  let jsdom = Sys.getenv_opt "DARTEA_JSDOM" in
  Sample.seeded
    (agree Midway ~name:"a tracked request ends the same when minified" (by_dartea Readable) (by_dartea Minified)
    :: List.filter_map Fun.id
         [
           Option.map either_way jsdom;
           Option.bind (Sys.getenv_opt "DARTEA_ELM") (fun elm -> Option.map (against_elm elm) jsdom);
         ])
