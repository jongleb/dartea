open QCheck2

let gen_text =
  let piece =
    Gen.oneof_list
      [
        "a"; "word"; " "; "  "; "    "; "\n"; "\n\n"; "* "; "- "; "+ "; "1. "; "12. "; "# "; "## "; "#"; "==="; "---"; "***"; "> "; "`"; "``";
        "```"; "```js\n"; "~~~"; "~~"; "*"; "**"; "_"; "__"; "["; "]"; "("; ")"; "[a]"; "[a]: http://x.y \"t\"\n"; "[a](b \"c\")"; "![a](b)";
        "[a][a]"; "<"; ">"; "<b>"; "</b>"; "<div>"; "</div>"; "<pre>"; "</pre>"; "<!-- c -->"; "<a href=\"x\">"; "</a>"; "<me@x.y>";
        "<http://a.b>"; "http://a.b/c."; "[x](javascript:1)"; "[x](&#106;avascript&colon;1)"; "[x](java\tscript:1)"; "[x](%zz)"; "[#](#part)"; "|"; " | ";
        "|-|-|\n"; "--|:-:\n"; "a|b\n"; "&"; "&amp;"; "'"; "\""; "..."; "\\"; "\\*"; "\t"; "\r\n"; "\xc2\xa0"; "ё"; "茶"; "🍵"; "!"; ":"; "constructor";
      ]
  in
  Gen.no_shrink (Gen.map (String.concat "") (Gen.list_size (Gen.int_range 1 25) piece))

let gen_page =
  let quoted text =
    let letter = function
      | '"' -> "\\\""
      | '\\' -> "\\\\"
      | '\n' -> "\\n"
      | '\t' -> "\\t"
      | '\r' -> "\\u{000D}"
      | letter -> String.make 1 letter
    in
    "\"" ^ String.concat "" (List.map letter (List.of_seq (String.to_seq text))) ^ "\""
  in
  let gen_bool = Gen.oneof_list [ "True"; "False" ] in
  let gen_options =
    Gen.map3
      (fun flavored lit (sanitize, smart) ->
        Printf.sprintf "{ githubFlavored = %s, defaultHighlighting = %s, sanitize = %s, smartypants = %s }" flavored lit sanitize smart)
      (Gen.oneof_weighted
         [ (1, Gen.return "Nothing"); (4, Gen.map2 (Printf.sprintf "Just { tables = %s, breaks = %s }") gen_bool gen_bool) ])
      (Gen.oneof_list [ "Nothing"; "Just \"js\""; "Just \"elm\"" ])
      (Gen.pair gen_bool gen_bool)
  in
  let gen_shown =
    Gen.map2
      (fun options texts ->
        Printf.sprintf "%s [ A.classList [ ( \"odd\", modBy 2 n == 1 ) ], onClick Next ] (pick n [ %s ])" options (String.concat ", " (List.map quoted texts)))
      (Gen.oneof
         [ Gen.return "Markdown.toHtml"; Gen.oneof_list [ "Markdown.toHtmlWith one"; "Markdown.toHtmlWith other"; "Markdown.toHtmlWith (if modBy 3 n == 0 then one else other)" ] ])
      (Gen.list_size (Gen.int_range 1 3) gen_text)
  in
  let gen_source =
    Gen.map2
      (fun (one, other) shown ->
        Printf.sprintf
          {|module Main exposing (main)

import Browser
import Html exposing (Html, node, text)
import Html.Attributes as A
import Html.Events exposing (onClick)
import Markdown


type Msg
    = Next
    | Skip


one : Markdown.Options
one =
    %s


other : Markdown.Options
other =
    %s


pick : Int -> List String -> String
pick n texts =
    List.drop (modBy (List.length texts) n) texts
        |> List.head
        |> Maybe.withDefault ""


view : Int -> Browser.Document Msg
view n =
    { title = String.fromInt n
    , body = [ node "main" [] [ node "button" [ onClick Next ] [ text (String.fromInt n) ], %s ] ]
    }


main : Program () Int Msg
main =
    Browser.application
        { init = \_ _ _ -> ( 0, Cmd.none )
        , update =
            \msg n ->
                case msg of
                    Next ->
                        ( n + 1, Cmd.none )

                    Skip ->
                        ( n + 10, Cmd.none )
        , view = view
        , subscriptions = \_ -> Sub.none
        , onUrlChange = \_ -> Skip
        , onUrlRequest = \_ -> Skip
        }
|}
          one other (String.concat ", " shown))
      (Gen.pair gen_options gen_options)
      (Gen.list_size (Gen.int_range 1 3) gen_shown)
  in
  let gen_touch =
    Gen.map2
      (fun place event -> { Dartea_test_page_laws.place; event; settle = `Wait })
      (Gen.oneof [ Gen.return 0; Gen.int_range 0 40 ])
      (Gen.oneof_list [ "click"; "click"; "ctrl" ])
  in
  Gen.map2
    (fun source touches -> { Dartea_test_page_laws.source; touches })
    gen_source
    (Gen.list_size (Gen.int_range 1 6) gen_touch)

let gen_texts = Gen.no_shrink (Gen.list_size (Gen.return 400) gen_text)

let json_of texts =
  let letter = function
    | ('"' | '\\') as letter -> Printf.sprintf "\\%c" letter
    | letter when Char.code letter < 32 -> Printf.sprintf "\\u%04x" (Char.code letter)
    | letter -> String.make 1 letter
  in
  let quoted text = "\"" ^ String.concat "" (List.map letter (List.of_seq (String.to_seq text))) ^ "\"" in
  "[" ^ String.concat ", " (List.map quoted texts) ^ "]"

let law_untrusted_text_is_harmless_in_either_size =
  let check =
    {|
const allowed = /^<\/?(p|h[1-6]|hr|br|ul|ol|li|blockquote|pre|code|table|thead|tbody|tr|th|td|strong|em|del|a|img)( (href|title|id|class|style|src|alt)="[^"<>]*")*>/;
const decoded = (href) =>
  href.replace(/&#(x[0-9a-f]+|[0-9]+);?/gi, (_, code) => String.fromCodePoint(Number(code.replace(/^x/i, "0x")))).replace(/&colon;?/g, ":").replace(/&amp;/g, "&");
for (const [at, text] of texts.entries()) {
  const shapes = [undefined, { tables: at % 2 === 0, breaks: at % 3 === 0 }];
  for (const flavored of shapes) {
    const options = { githubFlavored: flavored === undefined ? "Nothing" : { _0: flavored }, defaultHighlighting: "Nothing", sanitize: true, smartypants: at % 5 === 0 };
    const [shown, small] = [readable, minified].map((Markdown) => {
      let turns = 0;
      Math.random = () => (turns = (turns * 5 + 3) % 16) / 16;
      globalThis.document = { createElement: () => ({}) };
      const vnode = Markdown.$$Markdown$toHtml(options, 0, text);
      return vnode.render(vnode.model).innerHTML;
    });
    if (shown !== small) console.log("sizes differ", JSON.stringify([text, shown, small]));
    for (const { index } of shown.matchAll(/</g)) if (!allowed.test(shown.slice(index))) console.log("tag", JSON.stringify([text, shown]));
    for (const [, href] of shown.matchAll(/ href="([^"]*)"/g)) if (/^[\s\0-\x1f]*(javascript|vbscript|data):/i.test(decoded(href))) console.log("link", JSON.stringify([text, shown]));
  }
}
|}
  in
  let source = Codegen_js.Runtime.File.source Markdown in
  Test.make ~name:"untrusted markdown is harmless and reads the same when minified" ~count:3
    ~print:(String.concat "\n--\n")
    gen_texts
    (fun texts ->
      let folder = Sample.folder () in
      Sample.written ~folder ~path:"readable.mjs" source;
      Sample.written ~folder ~path:"minified.mjs" (Codegen_js.Minify.minified Module source);
      Sample.written ~folder ~path:"run.mjs"
        (Printf.sprintf
           "import * as readable from \"./readable.mjs\";\nimport * as minified from \"./minified.mjs\";\nconst texts = %s;%s" (json_of texts) check);
      match Dartea_test_elm_laws.output (Printf.sprintf "cd %s && node run.mjs 2>&1" (Filename.quote folder)) with
      | Ok "" -> true
      | Ok text | Error text -> Test.fail_reportf "%s" text)

let law_every_text_reads_as_elm_reads_it ~elm ~jsdom =
  let program =
    {|module Main exposing (main)

import Browser
import Html
import Markdown


type alias Flags =
    { options : Markdown.Options, text : String }


main : Program Flags Flags ()
main =
    Browser.element
        { init = \flags -> ( flags, Cmd.none )
        , update = \_ model -> ( model, Cmd.none )
        , view = \model -> Html.main_ [] [ Markdown.toHtmlWith model.options [] model.text ]
        , subscriptions = \_ -> Sub.none
        }
|}
  in
  let check =
    {|
const { JSDOM } = require(process.argv[2]);
const { window } = new JSDOM("<!DOCTYPE html><body></body>", { runScripts: "outside-only" });
window.console.warn = () => {};
for (const file of ["elm.js", "dartea.js"]) window.eval(require("node:fs").readFileSync(file, "utf8"));
window.hljs = { listLanguages: () => ["js"], highlight: (language, code) => ({ value: code.includes("a") ? `<i>${language}</i>${code.length}` : code }) };
const shown = (compiler, flags) => {
  let turns = 0;
  window.Math.random = () => (turns = (turns * 5 + 3) % 16) / 16;
  const node = window.document.createElement("div");
  window.document.body.replaceChildren(node);
  window[compiler].Main.init({ node, flags });
  return window.document.querySelector("main").innerHTML;
};
for (const [at, text] of texts.entries()) {
  const chosen = (every) => Math.floor(at / every) % 2 === 1;
  const options = {
    githubFlavored: at % 5 === 0 ? null : { tables: chosen(1), breaks: chosen(2) },
    defaultHighlighting: at % 3 === 0 ? "js" : null,
    sanitize: chosen(4),
    smartypants: chosen(8),
  };
  const [wanted, got] = ["Elm", "Dartea"].map((compiler) => shown(compiler, { options, text }));
  if (wanted !== got) console.log(JSON.stringify({ text, options, wanted, got }));
}
|}
  in
  Test.make ~name:"every markdown text reads as Elm reads it" ~count:3
    ~print:(String.concat "\n--\n")
    gen_texts
    (fun texts ->
      let folder = Sample.folder () in
      Sample.written ~folder ~path:"elm.json" Dartea_test_page_laws.elm_json;
      Sample.written ~folder ~path:"src/Main.elm" program;
      List.iter (Dartea_test_delivery.written folder)
        (Dartea_test_delivery.delivered ~delivery:Dartea_test_delivery.script ~output:"dartea.js"
           (Dartea_test_delivery.outcome_of ~entry:(Some "Main") program));
      Sample.written ~folder ~path:"run.cjs" (Printf.sprintf "const texts = %s;%s" (json_of texts) check);
      match
        Dartea_test_elm_laws.output
          (Printf.sprintf "cd %s && { %s make src/Main.elm --output=elm.js > elm.txt 2>&1 || cat elm.txt; } && node run.cjs %s 2>&1"
             (Filename.quote folder) (Filename.quote elm) (Filename.quote jsdom))
      with
      | Ok "" -> true
      | Ok text | Error text -> Test.fail_reportf "%s" text)

let suite =
  let against_elm =
    Option.bind (Sys.getenv_opt "DARTEA_ELM") (fun elm ->
        Option.map (fun jsdom -> law_every_text_reads_as_elm_reads_it ~elm ~jsdom) (Sys.getenv_opt "DARTEA_JSDOM"))
  in
  Dartea_test_page_laws.against_elm [ ("a page shows the markdown that Elm's page shows", `Paced, gen_page) ]
  |> List.append (law_untrusted_text_is_harmless_in_either_size :: Option.to_list against_elm)
  |> Sample.seeded
