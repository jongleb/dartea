open QCheck2

(** What carries the requests of a program. *)
type road = Fetch | Fetch_with_progress | Page_with_progress

let gen_worker name =
  let words = Printf.sprintf in
  let quoted text = "\"" ^ text ^ "\"" in
  let gen_mime = Gen.oneof_list [ "text/plain"; "image/png"; "application/x-odd" ] in
  let gen_key = Gen.oneof_list [ "one"; "two words"; "ключ" ] in
  let gen_text = Gen.oneof_list [ ""; "a b"; "x=1&y=2"; "ё, 茶 🍵" ] in
  let gen_bytes =
    let gen_piece =
      Gen.oneof
        [
          Gen.map (words "Encode.unsignedInt8 %d") (Gen.int_range 0 255);
          Gen.map2 (words "Encode.unsignedInt16 Bytes.%s %d") (Gen.oneof_list [ "LE"; "BE" ]) (Gen.int_range 0 65535);
          Gen.map (fun text -> "Encode.string " ^ quoted text) gen_text;
        ]
    in
    Gen.map2
      (fun cut pieces -> words "cut %d (Encode.encode (Encode.sequence [ %s ]))" cut (String.concat ", " pieces))
      (Gen.int_range 0 3)
      (Gen.list_size (Gen.int_range 0 5) gen_piece)
  in
  let gen_body =
    let gen_part =
      Gen.oneof
        [
          Gen.map2 (fun key text -> words "Http.stringPart %s %s" (quoted key) (quoted text)) gen_key gen_text;
          Gen.map (fun key -> words "Http.filePart %s file" (quoted key)) gen_key;
          Gen.map3 (fun key mime bytes -> words "Http.bytesPart %s %s (%s)" (quoted key) (quoted mime) bytes) gen_key gen_mime gen_bytes;
        ]
    in
    Gen.oneof_weighted
      [
        (1, Gen.return "Http.emptyBody");
        (1, Gen.map2 (fun mime text -> words "Http.stringBody %s %s" (quoted mime) (quoted text)) gen_mime gen_text);
        (3, Gen.map2 (fun mime bytes -> words "Http.bytesBody %s (%s)" (quoted mime) bytes) gen_mime gen_bytes);
        (2, Gen.return "Http.fileBody file");
        (3, Gen.map (fun parts -> words "Http.multipartBody [ %s ]" (String.concat ", " parts)) (Gen.list_size (Gen.int_range 0 4) gen_part));
      ]
  in
  let gen_decoder =
    Gen.oneof
      [
        Gen.return "Decode.map String.fromInt Decode.unsignedInt8";
        Gen.return "Decode.map2 (\\one other -> String.fromInt one ++ \"-\" ++ String.fromInt other) (Decode.unsignedInt16 Bytes.LE) (Decode.signedInt16 Bytes.BE)";
        Gen.map (words "Decode.map hex (Decode.bytes %d)") (Gen.int_range 0 6);
        Gen.map (words "Decode.string %d") (Gen.int_range 0 6);
        Gen.return "Decode.fail";
      ]
  in
  let gen_request index =
    let gen_options =
      Gen.map3
        (fun verb body (code, answer) ->
          words "method = \"%s\", headers = [], url = flags.base ++ \"/%d/%d/%s\", body = %s, timeout = Nothing" verb index code
            (if code = 204 then "" else answer)
            body)
        (Gen.oneof_list [ "GET"; "POST"; "PUT" ])
        gen_body
        (Gen.pair
           (Gen.oneof_list [ 200; 200; 201; 204; 404; 500 ])
           (Gen.map (String.concat "") (Gen.list_size (Gen.int_range 0 8) (Gen.map (words "%02x") (Gen.int_range 0 255)))))
    in
    let sent expect options = words "Http.request { %s, tracker = flags.tracker, expect = Http.%s }" options expect in
    let asked resolver options = words "Task.attempt (told %d identity) (Http.task { %s, resolver = Http.%s })" index options resolver in
    Gen.map2 Fun.id
      (Gen.oneof
         [
           Gen.map (fun decoder -> sent (words "expectBytes (told %d identity) (%s)" index decoder)) gen_decoder;
           Gen.oneof_list
             [
               sent (words "expectWhatever (told %d (\\_ -> \"done\"))" index);
               sent (words "expectString (told %d identity)" index);
               sent (words "expectBytesResponse (told %d identity) (seen hex)" index);
               sent (words "expectStringResponse (told %d identity) (seen identity)" index);
               asked "bytesResolver (seen hex)";
               asked "stringResolver (seen identity)";
             ];
         ])
      gen_options
  in
  let gen_program size =
    Gen.map
      (fun requests ->
        words
          {|port module %s exposing (main)

import Bytes exposing (Bytes)
import Bytes.Decode as Decode
import Bytes.Encode as Encode
import File exposing (File)
import Http
import Json.Decode
import Task


port said%s : String -> Cmd msg


type Msg
    = Told String


type alias Flags =
    { base : String, tracker : Maybe String, file : Json.Decode.Value }


hex : Bytes -> String
hex bytes =
    let
        step ( left, all ) =
            if left == 0 then
                Decode.succeed (Decode.Done (String.join "." (List.reverse all)))

            else
                Decode.map (\byte -> Decode.Loop ( left - 1, String.fromInt byte :: all )) Decode.unsignedInt8
    in
    Decode.decode (Decode.loop ( Bytes.width bytes, [] ) step) bytes
        |> Maybe.withDefault "?"


cut : Int -> Bytes -> Bytes
cut skipped bytes =
    Decode.decode (Decode.map2 (\_ rest -> rest) (Decode.bytes skipped) (Decode.bytes (Bytes.width bytes - skipped))) bytes
        |> Maybe.withDefault bytes


seen : (body -> String) -> Http.Response body -> Result Http.Error String
seen show response =
    case response of
        Http.BadUrl_ url ->
            Err (Http.BadUrl url)

        Http.Timeout_ ->
            Err Http.Timeout

        Http.NetworkError_ ->
            Err Http.NetworkError

        Http.BadStatus_ metadata body ->
            Ok ("bad " ++ String.fromInt metadata.statusCode ++ " " ++ show body)

        Http.GoodStatus_ metadata body ->
            Ok ("good " ++ String.fromInt metadata.statusCode ++ " " ++ show body)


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

                    Err (Http.BadBody problem) ->
                        "bad body " ++ problem
               )
        )


start : Flags -> Cmd Msg
start flags =
    case Json.Decode.decodeValue File.decoder flags.file of
        Ok file ->
            Cmd.batch
                [ %s
                ]

        Err problem ->
            said%s (Json.Decode.errorToString problem)


main : Program Flags () Msg
main =
    Platform.worker
        { init = \flags -> ( (), start flags )
        , update = \(Told text) () -> ( (), said%s text )
        , subscriptions = \_ -> Sub.none
        }
|}
          name name
          (String.concat "\n                , " requests)
          name name)
      (Gen.flatten_list (List.init size gen_request))
  in
  let gen_script size =
    Gen.map3
      (fun content file mime ->
        words
          {|const file = new File([Uint8Array.of(%s)], %s, { type: "%s" });
const lines = [];
const app = Program.init({ flags: { base: base + "%s", tracker, file } });
app.ports.said%s.subscribe((text) => lines.push(text));
for (let turn = 0; turn < 400 && lines.length < %d; turn += 1) await new Promise((next) => setTimeout(next, 5));
heard.push([...arrived.get("%s"), ...lines].sort().join("  "));
|}
          (String.concat ", " (List.map string_of_int content))
          file mime
          name name size name)
      (Gen.list_size (Gen.int_range 0 12) (Gen.int_range 0 255))
      (Gen.oneof_list [ {|"a b.txt"|}; {|"чай.png"|}; {|'a"b'|}; {|""|} ])
      (Gen.oneof (Gen.return "" :: [ gen_mime ]))
  in
  Gen.bind (Gen.int_range 1 6) (fun size ->
      Gen.map2 (fun program script -> { Dartea_test_worker_laws.program; script }) (gen_program size) (gen_script size))

let suite =
  let page =
    {|globalThis.XMLHttpRequest = class extends EventTarget {
  upload = new EventTarget();
  responseType = "";
  headers = new Headers();
  open(method, url) {
    this.request = { method, url: new URL(url).href };
  }
  setRequestHeader(name, value) {
    this.headers.append(name, value);
  }
  getAllResponseHeaders() {
    return [...this.answer.headers].map(([name, value]) => name + ": " + value + "\r\n").join("");
  }
  async send(body) {
    const { method, url } = this.request;
    this.answer = await fetch(url, { method, headers: this.headers, body: method === "GET" ? undefined : body });
    const { status, statusText, url: responseURL } = this.answer;
    const response = await (this.responseType === "arraybuffer" ? this.answer.arrayBuffer() : this.answer.text());
    Object.assign(this, { status, statusText, responseURL, response });
    this.dispatchEvent(new Event("load"));
  }
  abort() {}
};|}
  in
  let ground road =
    let tracker, page =
      match road with
      | Fetch -> ("null", "")
      | Fetch_with_progress -> ({|"one"|}, "")
      | Page_with_progress -> ({|"one"|}, page)
    in
    {
      Dartea_test_worker_laws.packages = [ ("elm/http", "2.0.0"); ("elm/bytes", "1.0.8"); ("elm/file", "1.0.5") ];
      indirect = [ ("elm/time", "1.0.0") ];
      opening =
        Printf.sprintf
          {|const { File } = globalThis.File === undefined ? require("node:buffer") : globalThis;
globalThis.File = File;
const tracker = %s;
const arrived = new Map();
const dotted = (bytes) => [...new Uint8Array(bytes)].join(".");
const part = async ([key, held]) =>
  key + "=" + (typeof held === "string" ? held : [held.name, held.type, dotted(await held.arrayBuffer())].join("|"));
const server = require("node:http").createServer(async (request, response) => {
  const chunks = [];
  for await (const chunk of request) chunks.push(chunk);
  const content = Buffer.concat(chunks);
  const [, name, index, code, answer] = request.url.split("/");
  const type = request.headers["content-type"] ?? "none";
  const sent = type.startsWith("multipart/form-data")
    ? "parts " + (await Promise.all([...(await new Response(content, { headers: { "content-type": type } }).formData())].map(part))).join(";")
    : type + " " + dotted(content);
  if (!arrived.has(name)) arrived.set(name, []);
  arrived.get(name).push(index + "<" + request.method + " " + sent);
  response.writeHead(Number(code)).end(Buffer.from(answer, "hex"));
});
await new Promise((settle) => server.listen(0, "127.0.0.1", settle));
const base = "http://127.0.0.1:" + server.address().port + "/";
%s|}
          tracker page;
      pause = 1;
    }
  in
  let by_dartea size road = Dartea_test_worker_laws.by_dartea ~size ~ground:(ground road) in
  let agree name one other = Dartea_test_worker_laws.agree ~name ~gen_worker one other in
  Sample.seeded
    (agree "bytes and files travel the same with progress in a page" (by_dartea Readable Fetch) (by_dartea Minified Page_with_progress)
    :: agree "bytes and files travel the same with progress outside a page" (by_dartea Readable Fetch) (by_dartea Minified Fetch_with_progress)
    :: Option.fold ~none:[]
         ~some:(fun elm ->
           [ agree "bytes and files travel as Elm's do" (Dartea_test_worker_laws.by_elm ~elm ~ground:(ground Page_with_progress)) (by_dartea Readable Fetch) ])
         (Sys.getenv_opt "DARTEA_ELM"))
