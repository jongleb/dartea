open QCheck2

type port = Left | Right

type command = Send of port * int | Together of command list

type subscription = At_once | After_the_tick | Never

type listener = Listen | Relay

type scenario = {
  opening : command;
  early : (port * int) list;
  late : (port * int) list;
  left : subscription;
  right : subscription;
  listener : listener;
}

let gen_port = Gen.oneof_list [ Left; Right ]
let gen_sends = Gen.(list_size (int_range 0 4) (pair gen_port (int_range 0 99)))

let gen_command =
  Gen.sized_size (Gen.int_range 0 8)
  @@ Gen.fix (fun self size ->
         let send = Gen.map2 (fun port value -> Send (port, value)) gen_port (Gen.int_range 0 99) in
         if size <= 0 then send
         else
           Gen.oneof
             [
               send;
               Gen.map
                 (fun commands -> Together commands)
                 (Gen.list_size (Gen.int_range 0 4) (self (size / 2)));
             ])

let gen_scenario =
  let gen_subscription = Gen.oneof_weighted [ (4, Gen.return At_once); (2, Gen.return After_the_tick); (1, Gen.return Never) ] in
  Gen.map3
    (fun (opening, early, late) (left, right) listener ->
      { opening; early; late; left; right; listener })
    (Gen.triple gen_command gen_sends gen_sends)
    (Gen.pair gen_subscription gen_subscription)
    (Gen.oneof_list [ Listen; Relay ])

let letter port = match port with Left -> "L" | Right -> "R"
let word (port, value) = letter port ^ string_of_int value

let program { opening; _ } =
  let rec elm command =
    match command with
    | Send (Left, value) -> Printf.sprintf "left \"%s\"" (word (Left, value))
    | Send (Right, value) -> Printf.sprintf "right \"%s\"" (word (Right, value))
    | Together commands ->
        Printf.sprintf "Cmd.batch [ %s ]" (String.concat ", " (List.map elm commands))
  in
  Printf.sprintf
    {|port module Main exposing (main)

import Browser
import Html exposing (Html, text)


port left : String -> Cmd msg


port right : String -> Cmd msg


port poke : (String -> msg) -> Sub msg


update : String -> () -> ( (), Cmd String )
update word model =
    ( model
    , if String.startsWith "L" word then
        left word

      else
        right word
    )


main : Program () () String
main =
    Browser.element
        { init = \_ -> ( (), %s )
        , view = \_ -> text ""
        , update = update
        , subscriptions = \_ -> poke identity
        }
|}
    (elm opening)

let stub { early; late; left; right; listener; _ } =
  let pokes sends =
    String.concat "\n"
      (List.map (fun sent -> Printf.sprintf "app.ports.poke.send(\"%s\");" (word sent)) sends)
  in
  let subscribed moment =
    String.concat "\n"
      ((if left = moment then
          [
            (match listener with
            | Listen -> "app.ports.left.subscribe((word) => heard.push(word));"
            | Relay ->
                "app.ports.left.subscribe((word) => { heard.push(word); app.ports.poke.send(\"R\" + word); });");
          ]
        else [])
      @ if right = moment then [ "app.ports.right.subscribe((word) => heard.push(word));" ] else [])
  in
  Sample.dom
  ^ Printf.sprintf
      {|const host = make("body");
await import("./main.js");
document.body = host;
const app = globalThis.Dartea.Main.init({ node: make("div"), flags: null });
const heard = [];
%s
%s
const before = heard.length;
await new Promise((settle) => setTimeout(settle));
%s
%s
await new Promise((settle) => setTimeout(settle));
console.log(before + " " + heard.join(" "));
|}
      (subscribed At_once) (pokes early) (subscribed After_the_tick) (pokes late)

let expected { opening; early; late; left; right; listener } =
  let rec sends command =
    match command with
    | Send (port, value) -> [ (port, string_of_int value) ]
    | Together commands -> List.concat_map sends commands
  in
  let written = List.map (fun (port, value) -> (port, string_of_int value)) in
  let rec heard hears queue =
    match queue with
    | [] -> []
    | (port, value) :: rest ->
        if hears port then
          let word = letter port ^ value in
          match (port, listener) with
          | Left, Relay -> word :: heard hears (rest @ [ (Right, word) ])
          | Left, Listen | Right, (Listen | Relay) -> word :: heard hears rest
        else heard hears rest
  in
  let subscribed port = match port with Left -> left | Right -> right in
  let opened = heard (fun port -> subscribed port = At_once) (sends opening @ written early) in
  let after =
    List.concat_map (fun sent -> heard (fun port -> subscribed port <> Never) [ sent ]) (written late)
  in
  String.trim ("0 " ^ String.concat " " (opened @ after))

let law_ports_open_after_one_tick =
  Test.make
    ~name:"a port keeps every value in order until the page had a tick to subscribe" ~count:60
    ~print:(fun scenario -> program scenario ^ stub { scenario with opening = Together [] })
    gen_scenario
    (fun scenario ->
      let wanted = expected scenario in
      let actual =
        String.trim
          (Dartea_test_delivery.printed_by ~program:(program scenario) ~stub:(stub scenario))
      in
      if String.equal wanted actual then true
      else Test.fail_reportf "expected:\n%s\nbut got:\n%s" wanted actual)

let suite = QCheck_ounit.to_ounit2_test_list [ law_ports_open_after_one_tick ]
