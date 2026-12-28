open QCheck2

let gen_worker name =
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


port said%s : String -> Cmd msg


type alias Model =
    { base : String, sent : Dict String String, got : Dict String String }


type Msg
    = Go { path : String, tracker : Maybe String }
    | Stop String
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
                , timeout = Nothing
                , tracker = tracker
                }
            )

        Stop tracker ->
            ( model, Http.cancel tracker )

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

                        Err _ ->
                            "failed"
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
        , subscriptions = \_ -> Sub.batch [ go%s Go, stop%s Stop, %s ]
        }
|}
          name name name name body name name name
          (if String.equal watched "" then "Sub.none" else watched))
      (Gen.map (fun text -> "b" ^ text) gen_wide)
      gen_watch
  in
  let gen_script =
    let gen_app = Gen.oneof_list [ "a"; "b" ] in
    let gen_act =
      Gen.oneof_weighted
        [
          ( 5,
            Gen.map3
              (fun app (tracker, kept) (code, length, text) ->
                words "%s.ports.go%s.send({ path: open(\"%s\", %s, %d, %s, \"%s\"), tracker: %s });" app name app kept code length text
                  tracker)
              gen_app
              (Gen.pair (Gen.oneof_list [ "\"one\""; "\"one\""; "\"two\""; "null" ]) (Gen.oneof_weighted [ (3, Gen.return "true"); (1, Gen.return "false") ]))
              (Gen.triple (Gen.oneof_list [ 200; 200; 201; 404 ]) (Gen.oneof_list [ "true"; "false" ]) gen_wide) );
          (2, Gen.map2 (words "%s.ports.stop%s.send(\"%s\");" |> fun act app -> act app name) gen_app (Gen.oneof_list [ "one"; "two" ]));
          (3, Gen.map (words "await release(%d);") (Gen.int_range 0 9));
        ]
    in
    Gen.map
      (fun acts ->
        words
          {|const kept = [];
let opened = 0;
const open = (app, holds, code, sized, text) => {
  const path = "/%s/" + app + (opened += 1);
  answers.set(path, { holds, code, sized, text });
  if (holds) kept.push(path);
  return path;
};
const release = async (at) => {
  if (kept.length === 0) return;
  const [path] = kept.splice(at %% kept.length, 1);
  for (let turn = 0; turn < 8 && !waiting.has(path); turn += 1) await tick();
  waiting.get(path)?.();
};
const a = Program.init({ flags: base });
const b = Program.init({ flags: base });
a.ports.said%s.subscribe((text) => heard.push("a:" + text));
b.ports.said%s.subscribe((text) => heard.push("b:" + text));
%swhile (kept.length > 0) {
  await settled();
  await release(0);
}
|}
          name name name
          (String.concat "" (List.map (fun act -> words "await settled();\n%s\n" act) acts)))
      (Gen.list_size (Gen.int_range 3 9) gen_act)
  in
  Gen.map2 (fun program script -> { Dartea_test_worker_laws.program; script }) gen_program gen_script

let opening ~requester =
  Printf.sprintf
    {|const answers = new Map();
const waiting = new Map();
const server = require("node:http").createServer(async (request, response) => {
  for await (const chunk of request);
  const { holds, code, sized, text } = answers.get(request.url);
  const answer = () => {
    response.writeHead(code, { "content-type": "text/plain; charset=utf-8", ...(sized ? { "content-length": Buffer.byteLength(text) } : {}) });
    if (!sized) response.flushHeaders();
    response.end(text);
  };
  if (holds) waiting.set(request.url, answer);
  else answer();
});
await new Promise((settle) => server.listen(0, "127.0.0.1", settle));
const base = "http://127.0.0.1:" + server.address().port;
%s
|}
    requester

let suite =
  let ground requester =
    {
      Dartea_test_worker_laws.packages = [ ("elm/http", "2.0.0") ];
      indirect = [ ("elm/bytes", "1.0.8"); ("elm/file", "1.0.5"); ("elm/time", "1.0.0") ];
      opening = opening ~requester;
      pause = 250;
    }
  in
  let by_dartea size = Dartea_test_worker_laws.by_dartea ~size ~ground:(ground "") in
  let agree = Dartea_test_worker_laws.agree ~gen_worker in
  let against_elm elm jsdom =
    let borrowed = Printf.sprintf "globalThis.XMLHttpRequest = new (require(%S).JSDOM)(\"\", { url: base }).window.XMLHttpRequest;" jsdom in
    agree ~name:"a tracked request moves, ends and is cancelled as Elm's is"
      (Dartea_test_worker_laws.by_elm ~elm ~ground:(ground borrowed))
      (by_dartea Readable)
  in
  Sample.seeded
    (agree ~name:"a tracked request ends the same when minified" (by_dartea Readable) (by_dartea Minified)
    :: Option.to_list
         (Option.bind (Sys.getenv_opt "DARTEA_ELM") (fun elm -> Option.map (against_elm elm) (Sys.getenv_opt "DARTEA_JSDOM"))))
