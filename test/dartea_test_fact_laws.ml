open QCheck2

type word = Red | Blue [@@deriving enumerate]
type name = Of_class | Of_title | Of_click [@@deriving enumerate]

(** What makes the node: a template, or a tag known only at run time. *)
type host = Template | Loose [@@deriving enumerate]

type edit = Add of name * word | Drop | Swap | Change of int * word | Again

let fact name word : word Models.Facts.fact =
  match name with Of_class -> Class [ word ] | Of_title -> Title word | Of_click -> Click word

let edited (facts : word Models.Facts.fact list) edit =
  match edit with
  | Add (name, word) -> facts @ [ fact name word ]
  | Drop -> List.drop 1 facts
  | Swap -> List.rev facts
  | Again -> facts
  | Change (at, word) ->
      List.mapi
        (fun index (held : word Models.Facts.fact) : word Models.Facts.fact ->
          match held with
          | held when index <> at -> held
          | Class _ -> Class [ word ]
          | Title _ -> Title word
          | Click _ -> Click word)
        facts

let gen_visit =
  let name = Gen.oneof_list all_of_name in
  let word = Gen.oneof_list all_of_word in
  Gen.triple (Gen.oneof_list all_of_host)
    (Gen.list_size (Gen.int_bound 4) (Gen.map2 fact name word))
    (Gen.list_size (Gen.int_range 1 10)
       (Gen.oneof_weighted
          [
            (2, Gen.map2 (fun name word -> Add (name, word)) name word);
            (1, Gen.return Drop);
            (1, Gen.return Swap);
            (4, Gen.map2 (fun at word -> Change (at, word)) (Gen.int_bound 4) word);
            (2, Gen.return Again);
          ]))

let spelled word = match word with Red -> "red" | Blue -> "blue"
let shows first edits = List.rev (List.fold_left (fun shows edit -> edited (List.hd shows) edit :: shows) [ first ] edits)

let program (host, first, edits) =
  let attribute (fact : word Models.Facts.fact) =
    match fact with
    | Class words -> Printf.sprintf "attribute \"class\" \"%s\"" (String.concat " " (List.map spelled words))
    | Title word -> Printf.sprintf "attribute \"title\" \"%s\"" (spelled word)
    | Click word -> Printf.sprintf "on \"ping\" (D.succeed (Heard \"%s\"))" (spelled word)
  in
  let listed facts = Printf.sprintf "[ %s ]" (String.concat ", " (List.map attribute facts)) in
  Printf.sprintf
    {|module Main exposing (main)

import Browser
import Html exposing (Attribute, Html, button, div, node, p, text)
import Html.Attributes exposing (attribute)
import Html.Events exposing (on, onClick)
import Json.Decode as D


type alias Model =
    { at : Int, heard : String, tag : String }


type Msg
    = Show Int
    | Heard String


update : Msg -> Model -> Model
update msg model =
    case msg of
        Show at ->
            { model | at = at }

        Heard word ->
            { model | heard = word }


facts : Int -> List (Attribute Msg)
facts at =
    case at of
%s
        _ ->
            []


main : Program () Model Msg
main =
    Browser.sandbox
        { init = { at = 0, heard = "", tag = "section" }
        , update = update
        , view = \model -> div [] [ p [] [ text model.heard ], %s, div [] [ %s ] ]
        }
|}
    (String.concat "\n"
       (List.mapi (fun at facts -> Printf.sprintf "        %d ->\n            %s\n" at (listed facts)) (shows first edits)))
    (match host with Template -> "Html.section (facts model.at) []" | Loose -> "node model.tag (facts model.at) []")
    (String.concat ", " (List.mapi (fun at _ -> Printf.sprintf "button [ onClick (Show %d) ] []" (at + 1)) edits))

let stub =
  Sample.dom
  ^ {|const host = await mounted();
const rest = () => new Promise((settle) => setTimeout(settle));
const look = async () => {
  const section = found(host, "section");
  const writes = attributed;
  fired(section, "ping");
  await rest();
  console.log([section.attributes.class ?? "", section.attributes.title ?? "", writes, attributed - writes, shown(found(host, "p"))].join("|"));
};
attributed = 0;
await look();
for (const button of tagged(host, "button")) {
  attributed = 0;
  fired(button, "click");
  await rest();
  await look();
}
|}

let law_attributes_follow_the_model =
  Test.make ~name:"a node gets the attributes and the writes that the model says"
    ~count:(Sample.setting "DARTEA_FACT_LAWS" ~default:80)
    ~print:program gen_visit
    (fun ((_, first, edits) as visit) ->
      let told word = Option.fold ~none:"" ~some:spelled word in
      let look (before, page, heard, lines) after =
        let page = Models.Facts.patch ~before ~after page in
        let again = Models.Facts.patch ~before:after ~after page in
        let heard = Option.fold ~none:heard ~some:spelled page.click in
        let line =
          Printf.sprintf "%s|%s|%d|%d|%s" (String.concat " " (List.map spelled page.classes)) (told page.title) page.writes again.writes heard
        in
        (after, page, heard, line :: lines)
      in
      let drawn = { (Models.Facts.patch ~before:[] ~after:first Models.Facts.blank) with writes = 0 } in
      let _, _, _, lines = List.fold_left look (first, drawn, "", []) (shows first edits) in
      let wanted = String.concat "\n" (List.rev lines) in
      let actual = Dartea_test_delivery.printed_by ~program:(program visit) ~stub in
      if String.equal wanted actual then true else Test.fail_reportf "expected:\n%s\nbut got:\n%s" wanted actual)

let suite = QCheck_ounit.to_ounit2_test_list [ law_attributes_follow_the_model ]
