open QCheck2

type body =
  | Empty
  | Text of string * string
  | Json of int
  | Parts of (string * string) list

type answer = Status of int | Drop | Hold | Nowhere

type limit = Endless | Limited
type expect = Whole | Number | Whatever

type request = {
  verb : string;
  headers : (string * string) list;
  body : body;
  answer : answer;
  expect : expect;
  limit : limit;
  tracker : string option;
}

type scenario = { requests : request list; cancels : string list }

let gen_word = Gen.string_size ~gen:(Gen.oneof_list [ 'a'; 'b'; '7'; ' '; '+'; '&'; '=' ]) (Gen.int_range 1 5)
let gen_tidy = Gen.string_size ~gen:(Gen.oneof_list [ 'a'; 'b'; '7'; '-' ]) (Gen.int_range 1 5)
let trackers = [ "one"; "two" ]

let gen_request =
  let gen_body =
    Gen.oneof
      [
        Gen.return Empty;
        Gen.map2 (fun mime text -> Text (mime, text)) (Gen.oneof_list [ "text/plain"; "application/x-odd" ]) gen_word;
        Gen.map (fun number -> Json number) (Gen.int_range (-9) 99);
        Gen.map (fun parts -> Parts parts) (Gen.list_size (Gen.int_range 1 3) (Gen.pair gen_tidy gen_word));
      ]
  in
  let gen_answer =
    Gen.oneof_weighted
      [
        (6, Gen.map (fun code -> Status code) (Gen.oneof_list [ 200; 201; 299; 400; 404; 500; 503 ]));
        (1, Gen.return Drop);
        (3, Gen.return Hold);
        (1, Gen.return Nowhere);
      ]
  in
  Gen.map3
    (fun (verb, headers) (body, answer) (expect, limit, tracker) ->
      { verb; headers; body; answer; expect; limit; tracker })
    (Gen.pair
       (Gen.oneof_list [ "GET"; "POST"; "PUT"; "DELETE"; "PATCH" ])
       (Gen.map2
          (fun one other -> List.filteri (fun at _ -> at < 2) (one @ other))
          (Gen.oneof [ Gen.return []; Gen.map (fun value -> [ ("X-One", value) ]) gen_tidy ])
          (Gen.oneof [ Gen.return []; Gen.map (fun value -> [ ("X-Two", value) ]) gen_tidy ])))
    (Gen.pair gen_body gen_answer)
    (Gen.triple
       (Gen.oneof_list [ Whole; Number; Whatever ])
       (Gen.oneof_list [ Endless; Endless; Limited ])
       (Gen.oneof (Gen.return None :: List.map (fun name -> Gen.return (Some name)) trackers)))

let program { requests; _ } =
  let request index { verb; headers; body; answer; expect; limit; tracker } =
    Printf.sprintf
      {|Http.request
                    { method = "%s"
                    , headers = [ %s ]
                    , url = %s
                    , body = %s
                    , expect = %s
                    , timeout = %s
                    , tracker = %s
                    }|}
      verb
      (String.concat ", "
         (List.map (fun (name, value) -> Printf.sprintf "Http.header %S %S" name value) headers))
      (match answer with
      | Status code -> Printf.sprintf "base ++ \"/%d%s\"" code (match expect with Number -> "/number" | Whole | Whatever -> "")
      | Drop -> "base ++ \"/drop\""
      | Hold -> "base ++ \"/hold\""
      | Nowhere -> "\"http://\"")
      (match body with
      | Empty -> "Http.emptyBody"
      | Text (mime, text) -> Printf.sprintf "Http.stringBody %S %S" mime text
      | Json number -> Printf.sprintf "Http.jsonBody (Encode.int (%d))" number
      | Parts parts ->
          Printf.sprintf "Http.multipartBody [ %s ]"
            (String.concat ", "
               (List.map (fun (name, value) -> Printf.sprintf "Http.stringPart %S %S" name value) parts)))
      (match expect with
      | Whole -> Printf.sprintf "Http.expectString (told %d identity)" index
      | Number -> Printf.sprintf "Http.expectJson (told %d String.fromInt) Decode.int" index
      | Whatever -> Printf.sprintf "Http.expectWhatever (told %d (\\_ -> \"done\"))" index)
      (match (limit, answer) with
      | Endless, _ -> "Nothing"
      | Limited, Hold -> "(Just 40)"
      | Limited, (Status _ | Drop | Nowhere) -> "(Just 60000)")
      (Option.fold ~none:"Nothing" ~some:(Printf.sprintf "(Just %S)") tracker)
  in
  Printf.sprintf
    {|port module Main exposing (main)

import Browser
import Html exposing (Html, div, p, text)
import Http
import Json.Decode as Decode
import Json.Encode as Encode


port stop : (String -> msg) -> Sub msg


type Msg
    = Told String
    | Stop String


told : Int -> (a -> String) -> Result Http.Error a -> Msg
told index shown result =
    Told
        (String.fromInt index
            ++ ":"
            ++ (case result of
                    Ok value ->
                        shown value

                    Err (Http.BadUrl _) ->
                        "bad url"

                    Err Http.Timeout ->
                        "timeout"

                    Err Http.NetworkError ->
                        "network"

                    Err (Http.BadStatus code) ->
                        "status " ++ String.fromInt code

                    Err (Http.BadBody _) ->
                        "bad body"
               )
        )


update : Msg -> List String -> ( List String, Cmd Msg )
update msg model =
    case msg of
        Told word ->
            ( word :: model, Cmd.none )

        Stop tracker ->
            ( model, Http.cancel tracker )


main : Program String (List String) Msg
main =
    Browser.element
        { init =
            \base ->
                ( []
                , Cmd.batch
                    [ %s
                    ]
                )
        , view = \model -> div [] (List.map (\word -> p [] [ text word ]) model)
        , update = update
        , subscriptions = \_ -> stop Stop
        }
|}
    (String.concat "\n                    , " (List.mapi request requests))

let held request =
  match (request.answer, request.limit) with
  | Hold, Endless -> true
  | Hold, Limited | (Status _ | Drop | Nowhere), _ -> false

let expected { requests; cancels } =
  let last_of tracker =
    List.fold_left
      (fun found (index, request) -> if request.tracker = Some tracker then Some index else found)
      None
      (List.mapi (fun index request -> (index, request)) requests)
  in
  let cancelled = List.filter_map last_of cancels in
  let echo { verb; headers; body; _ } =
    let value name = Option.value ~default:"-" (List.assoc_opt name headers) in
    let sent =
      match (verb, body) with
      | "GET", _ | _, Empty -> "nothing"
      | _, Text (mime, text) -> mime ^ "," ^ text
      | _, Json number -> "application/json," ^ string_of_int number
      | _, Parts parts ->
          "parts," ^ String.concat ";" (List.map (fun (name, value) -> name ^ "=" ^ value) parts)
    in
    String.concat "/" [ verb; value "X-One"; value "X-Two"; sent ]
  in
  List.mapi (fun index request -> (index, request)) requests
  |> List.filter_map (fun (index, request) ->
         let told word = Some (Printf.sprintf "%d:%s" index word) in
         match (request.answer, request.expect) with
         | Hold, _ when held request && List.mem index cancelled -> None
         | Hold, _ when not (held request) -> told "timeout"
         | Nowhere, _ -> told "bad url"
         | Drop, _ -> told "network"
         | Status code, _ when code >= 300 -> told ("status " ^ string_of_int code)
         | Status _, Number -> told "42"
         | Hold, Number -> told "bad body"
         | (Status _ | Hold), Whole -> told (echo request)
         | (Status _ | Hold), Whatever -> told "done")

let stub ({ requests; cancels } as scenario) =
  let settled = List.length (List.filter (fun request -> not (held request)) requests) in
  Sample.dom
  ^ Printf.sprintf
      {|import { createServer } from "node:http";
const waiting = [];
const server = createServer(async (request, response) => {
  const chunks = [];
  for await (const chunk of request) chunks.push(chunk);
  const content = Buffer.concat(chunks);
  const type = request.headers["content-type"] ?? "";
  const sent = type.startsWith("multipart/form-data")
    ? "parts," + [...(await new Response(content, { headers: { "content-type": type } }).formData())].map((pair) => pair.join("=")).join(";")
    : content.length === 0 ? "nothing" : type + "," + content;
  const echo = [request.method, request.headers["x-one"] ?? "-", request.headers["x-two"] ?? "-", sent].join("/");
  const [, code, number] = request.url.split("/");
  if (code === "drop") return request.socket.destroy();
  const answer = () => {
    response.statusCode = code === "hold" ? 200 : Number(code);
    response.end(number === "number" ? "42" : echo);
  };
  if (code === "hold") waiting.push(answer);
  else answer();
});
await new Promise((settle) => server.listen(0, "127.0.0.1", settle));
const host = make("body");
await import("./main.js");
document.body = host;
const node = make("div");
host.append(node);
const app = globalThis.Dartea.Main.init({ node, flags: "http://127.0.0.1:" + server.address().port });
const words = () => tagged(host, "p").map(shown);
const pause = (wait) => new Promise((settle) => setTimeout(settle, wait));
const until = async (holds) => {
  for (let turn = 0; turn < 100 && !holds(); turn += 1) await pause(5);
};
await until(() => words().length >= %d && waiting.length >= %d);
for (const tracker of %s) app.ports.stop.send(tracker);
await pause(5);
for (const answer of waiting) answer();
await until(() => words().length >= %d);
await pause(15);
console.log(words().sort((one, other) => parseInt(one) - parseInt(other)).join("\n"));
process.exit(0);
|}
      settled
      (List.length (List.filter (fun request -> request.answer = Hold) requests))
      ("[" ^ String.concat ", " (List.map (Printf.sprintf "%S") cancels) ^ "]")
      (List.length (expected scenario))

let law_requests_end_as_the_server_answers =
  Test.make ~name:"requests arrive whole and end as the server answers, time runs out or a cancel says"
    ~count:25
    ~print:(fun scenario -> program scenario ^ "-- cancels " ^ String.concat " " scenario.cancels)
    (Gen.map2
       (fun requests cancels -> { requests; cancels })
       (Gen.list_size (Gen.int_range 1 8) gen_request)
       (Gen.oneof_list [ []; [ "one" ]; [ "two"; "one" ] ]))
    (fun scenario ->
      let wanted = String.concat "\n" (expected scenario) in
      let actual =
        Dartea_test_delivery.printed_by ~program:(program scenario) ~stub:(stub scenario)
      in
      if String.equal wanted actual then true
      else Test.fail_reportf "expected:\n%s\nbut got:\n%s" wanted actual)

let suite = QCheck_ounit.to_ounit2_test_list [ law_requests_end_as_the_server_answers ]
