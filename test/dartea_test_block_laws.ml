open QCheck2

type attribute = Bare | Static_class of string | Dynamic_class

type tree =
  | Element of { tag : string; attribute : attribute; children : tree list }
  | Static of string
  | Dynamic_text
  | Rows
  | Branch of tree * tree
  | Constant of tree  (** Written as a definition of its own. *)

let tags = [ "div"; "span"; "p"; "section"; "b" ]
let words = [ "ab"; "cd"; "ef"; "gh" ]

let gen_word = Gen.oneof_list words

let gen_attribute =
  Gen.oneof
    [ Gen.return Bare; Gen.map (fun word -> Static_class word) gen_word; Gen.return Dynamic_class ]

let gen_tree =
  Gen.sized
  @@ Gen.fix (fun self size ->
         let leaf =
           Gen.oneof
             [
               Gen.map (fun word -> Static word) gen_word;
               Gen.return Dynamic_text;
               Gen.return Rows;
             ]
         in
         if size <= 0 then leaf
         else
           Gen.oneof
             [
               leaf;
               Gen.map3
                 (fun tag attribute children -> Element { tag; attribute; children })
                 (Gen.oneof_list tags) gen_attribute
                 (Gen.list_size (Gen.int_range 0 3) (self (size / 2)));
               Gen.map2 (fun one other -> Branch (one, other)) (self (size / 2)) (self (size / 2));
               Gen.map (fun tree -> Constant tree) (self (size - 1));
             ])

(** Whether constants stay definitions, with their lists, or are written in place. *)
type style = Apart | In_place

let written style tree =
  let apart = ref [] in
  let define typ body =
    let name = Printf.sprintf "constant%d" (List.length !apart) in
    apart := Printf.sprintf "%s : %s\n%s =\n    %s\n\n\n" name typ name body :: !apart;
    name
  in
  let rec depends tree =
    match tree with
    | Element { attribute; children; _ } -> begin
        match attribute with Dynamic_class -> true | Bare | Static_class _ -> List.exists depends children
      end
    | Static _ -> false
    | Dynamic_text | Rows | Branch _ -> true
    | Constant inner -> depends inner
  in
  let rec elm ~within tree =
    let list typ items =
      let body = Printf.sprintf "[ %s ]" (String.concat ", " items) in
      match within with `Constant -> define (Printf.sprintf "List (%s)" typ) body | `View -> body
    in
    match tree with
    | Element { tag; attribute; children } ->
        let attributes =
          match attribute with
          | Bare -> "[]"
          | Static_class word -> list "Html.Attribute Msg" [ Printf.sprintf "class \"%s\"" word ]
          | Dynamic_class -> "[ class (if model > 0 then \"on\" else \"off\") ]"
        in
        Printf.sprintf "%s %s %s" tag attributes (list "Html Msg" (List.map (elm ~within) children))
    | Static word -> Printf.sprintf "text \"%s\"" word
    | Dynamic_text -> "text (String.fromInt model)"
    | Rows -> "ul [] (List.map (\\i -> li [] [ text (String.fromInt i) ]) (List.range 1 model))"
    | Branch (one, other) -> Printf.sprintf "(if model > 0 then %s else %s)" (elm ~within one) (elm ~within other)
    | Constant inner -> begin
        match style with
        | Apart when not (depends inner) -> define "Html Msg" (elm ~within:`Constant inner)
        | Apart | In_place -> elm ~within inner
      end
  in
  let view = elm ~within:`View tree in
  (String.concat "" (List.rev !apart), view)

let program_as style tree =
  let constants, view = written style tree in
  Printf.sprintf
    {|module Main exposing (main)

import Browser
import Html exposing (Html, button, div, li, section, span, p, b, text, ul)
import Html.Attributes exposing (class)
import Html.Events exposing (onClick)


type Msg
    = Bump


%sview : Int -> Html Msg
view model =
    div [] [ button [ onClick Bump ] [], %s ]


main : Program () Int Msg
main =
    Browser.sandbox { init = 0, update = \_ model -> model + 1, view = view }
|}
    constants view

let program tree = program_as Apart tree

let rec expect tree model =
  match tree with
  | Element { tag; attribute; children } ->
      let shown =
        match attribute with
        | Bare -> ""
        | Static_class word -> Printf.sprintf " class=\"%s\"" word
        | Dynamic_class -> Printf.sprintf " class=\"%s\"" (if model > 0 then "on" else "off")
      in
      Printf.sprintf "<%s%s>%s</%s>" tag shown
        (String.concat "" (List.map (fun child -> expect child model) children))
        tag
  | Static word -> word
  | Dynamic_text -> string_of_int model
  | Rows ->
      let rows = List.init model (fun index -> Printf.sprintf "<li>%d</li>" (index + 1)) in
      Printf.sprintf "<ul>%s</ul>" (String.concat "" rows)
  | Branch (one, other) -> expect (if model > 0 then one else other) model
  | Constant inner -> expect inner model

let page tree model = Printf.sprintf "<body><div><button></button>%s</div></body>" (expect tree model)

let stub =
  Sample.dom
  ^ {|const serial = (node) =>
  node.tag === undefined
    ? node.text
    : "<" + node.tag + Object.keys(node.attributes).sort().map((key) => " " + key + "=\"" + node.attributes[key] + "\"").join("") + ">" + node.childNodes.map(serial).join("") + "</" + node.tag + ">";
const host = await mounted();
const before = serial(host);
fired(found(host, "button"), "click");
await new Promise((settle) => setTimeout(settle));
const once = serial(host);
fired(found(host, "button"), "click");
await new Promise((settle) => setTimeout(settle));
console.log(before + "\n" + once + "\n" + serial(host));
|}

let law_blocks_render_like_the_oracle =
  Test.make ~name:"blocks render exactly the oracle, before and after an update" ~count:40
    ~print:(fun tree -> program tree)
    gen_tree
    (fun tree ->
      let expected = page tree 0 ^ "\n" ^ page tree 1 ^ "\n" ^ page tree 2 in
      let actual = Dartea_test_delivery.printed_by ~program:(program tree) ~stub in
      if String.equal expected actual then true
      else Test.fail_reportf "expected:\n%s\nbut got:\n%s" expected actual)

let emitted program =
  Node_runner.output_of
    (Dartea.Compiler.compile_modules ~entry:(Some "Main") (Project.Sources.of_list [ Node_runner.source "Main.elm" program ]))
  |> Dartea.Delivery.Esm_folder.files ~entry:None ~output:"." ~size:Readable ~chunks:[]
  |> List.map (fun (file : Dartea.Delivery.file) -> file.content)
  |> String.concat "\n"

let law_constants_leave_no_trace =
  let rec in_template tree =
    let rec plain tree =
      match tree with
      | Constant inner -> plain inner
      | Element element -> Element { element with children = List.map plain element.children }
      | Branch (one, other) -> Branch (plain one, plain other)
      | Static _ | Dynamic_text | Rows -> tree
    in
    match tree with
    | Branch _ -> plain tree
    | Constant inner -> Constant (in_template inner)
    | Element element -> Element { element with children = List.map in_template element.children }
    | Static _ | Dynamic_text | Rows -> tree
  in
  Test.make ~name:"markup in constants gives the very JavaScript that it gives in place" ~count:200 ~print:program
    (Gen.map in_template gen_tree)
    (fun tree ->
      let apart = emitted (program_as Apart tree) in
      let in_place = emitted (program_as In_place tree) in
      if String.equal apart in_place then true
      else Test.fail_reportf "in constants:\n%s\nin place:\n%s" apart in_place)

type layer = Plain | Keyed_child | Attribute_apart [@@deriving enumerate]

exception Too_long

let at_once work =
  let before = Sys.signal Sys.sigvtalrm (Signal_handle (fun _ -> raise Too_long)) in
  let limit it_value = ignore (Unix.setitimer ITIMER_VIRTUAL { it_value; it_interval = 0. }) in
  let settle () =
    limit 0.;
    Sys.set_signal Sys.sigvtalrm before
  in
  limit 10.;
  match Fun.protect ~finally:settle work with
  | found -> found
  | exception Too_long -> Test.fail_report "more than ten seconds"

let law_depth_costs_no_time =
  let program layers =
    let wrap inside layer =
      match layer with
      | Plain -> Printf.sprintf "div [] [ %s ]" inside
      | Keyed_child -> Printf.sprintf "Keyed.node \"div\" [] [ ( \"key\", %s ) ]" inside
      | Attribute_apart -> Printf.sprintf "div attributes [ %s ]" inside
    in
    Printf.sprintf
      {|module Main exposing (main)

import Browser
import Html exposing (Attribute, Html, div, text)
import Html.Attributes exposing (class)
import Html.Keyed as Keyed


attributes : List (Attribute msg)
attributes =
    [ class "deep" ]


view : Int -> Html ()
view _ =
    %s


main : Program () Int ()
main =
    Browser.sandbox { init = 0, update = \_ model -> model, view = view }
|}
      (List.fold_left wrap {|text "x"|} layers)
  in
  Test.make ~name:"markup inside markup compiles at once, however deep it is" ~count:20 ~print:program
    (Gen.list_size (Gen.int_range 30 60) (Gen.oneof_list all_of_layer))
    (fun layers ->
      let (_ : string) = at_once (fun () -> emitted (program layers)) in
      true)

(** What every layer writes again. *)
type echo =
  | Constants
  | Row_functions
  | Row_functions_of_themselves
  | Row_functions_that_only_they_call
  | Choices
[@@deriving enumerate]

let law_echoes_keep_a_program_small =
  let program (echo, depth) =
    let layers write = String.concat "\n\n\n" (List.init depth (fun at -> write at (at + 1))) in
    let declarations, children =
      match echo with
      | Constants ->
          ( "echo0 =\n    text \"x\"\n\n\n" ^ layers (fun at next -> Printf.sprintf "echo%d =\n    div [] [ echo%d, echo%d ]" next at at),
            Printf.sprintf "[ echo%d ]" depth )
      | Row_functions ->
          ( "echo0 item rest =\n    li [] [ text item ] :: rest\n\n\n"
            ^ layers (fun at next ->
                  Printf.sprintf
                    "echo%d item rest =\n    li [] [ ul [] (List.foldr echo%d [] [ item ]), ol [] (List.foldr echo%d [] [ item ]) ] :: rest"
                    next at at),
            Printf.sprintf "(List.foldr echo%d [] [ model ])" depth )
      | Row_functions_of_themselves ->
          ( layers (fun _ at ->
                Printf.sprintf
                  "echo%d item rest =\n    li [] [ ul [] (List.foldr echo%d [] (shorter item)), ol [] (List.foldr echo%d [] (shorter item)) ] :: rest"
                  at at at),
            Printf.sprintf "(List.foldr echo%d [] [ model ])" depth )
      | Row_functions_that_only_they_call ->
          ( layers (fun _ at ->
                Printf.sprintf "echo%d item rest =\n    li [] [ ul [] (List.foldr echo%d [] (shorter item)) ] :: rest" at at),
            "[]" )
      | Choices ->
          let choice at _ =
            Printf.sprintf
              "        ( one%d, other%d ) =\n            case model of\n                \"\" ->\n                    ( \"a\", model )\n\n                _ ->\n                    ( model, \"b\" )"
              at at
          in
          ( Printf.sprintf "chosen model =\n    let\n%s\n    in\n    [ %s ]" (layers choice)
              (String.concat ", " (List.init depth (fun at -> Printf.sprintf "text (one%d ++ other%d)" at at))),
            "(chosen model)" )
    in
    Printf.sprintf
      {|module Main exposing (main)

import Browser
import Html exposing (Html, div, li, ol, text, ul)


%s


shorter : String -> List String
shorter item =
    if item == "" then
        []

    else
        [ String.dropLeft 1 item ]


view : String -> Html ()
view model =
    div [] %s


main : Program () String ()
main =
    Browser.sandbox { init = "abc", update = \_ model -> model, view = view }
|}
      declarations children
  in
  let size scenario = String.length (at_once (fun () -> emitted (program scenario))) in
  Test.make ~name:"what is written again at every layer grows a program by the layer, not by the power" ~count:24 ~print:program
    (Gen.pair (Gen.oneof_list all_of_echo) (Gen.int_range 8 24))
    (fun (echo, depth) ->
      let grown = size (echo, depth) - size (echo, 1) in
      if grown <= 4000 * depth then true else Test.fail_reportf "%d layers add %d characters" depth grown)

type edit = Swap of int * int | Remove of int | Insert of int | Reverse | Fresh of int list | Rotate | Surround

let gen_ids = Gen.(map (List.sort_uniq Int.compare) (list_size (int_range 0 12) (int_range 0 30)) >>= shuffle_list)

let gen_edit =
  Gen.oneof
    [
      Gen.map2 (fun one other -> Swap (one, other)) Gen.nat_small Gen.nat_small;
      Gen.map (fun at -> Remove at) Gen.nat_small;
      Gen.map (fun at -> Insert at) Gen.nat_small;
      Gen.return Reverse;
      Gen.map (fun ids -> Fresh ids) gen_ids;
      Gen.return Rotate;
      Gen.return Surround;
    ]

let applied ids edit =
  let size = List.length ids in
  match edit with
  | Swap (one, other) when size > 0 ->
      let one = one mod size and other = other mod size in
      List.mapi
        (fun at id ->
          if at = one then List.nth ids other else if at = other then List.nth ids one else id)
        ids
  | Remove at when size > 0 -> List.filteri (fun index _ -> index <> at mod size) ids
  | Insert at ->
      let fresh = 1 + List.fold_left max 30 ids in
      let at = at mod (size + 1) in
      List.filteri (fun index _ -> index < at) ids @ (fresh :: List.filteri (fun index _ -> index >= at) ids)
  | Reverse -> List.rev ids
  | Fresh ids -> ids
  | Rotate when size > 0 -> List.tl ids @ [ List.hd ids ]
  | Surround ->
      let fresh = 1 + List.fold_left max 30 ids in
      (fresh :: ids) @ [ fresh + 1 ]
  | Swap _ | Remove _ | Rotate -> ids

let gen_states =
  Gen.(
    map3
      (fun first one other ->
        let second = applied first one in
        [ first; second; applied second other ])
      gen_ids gen_edit gen_edit)

let keyed_program states =
  let shown ids = "[ " ^ String.concat ", " (List.map string_of_int ids) ^ " ]" in
  Printf.sprintf
    {|module Main exposing (main)

import Browser
import Html exposing (Html, button, div, li, text)
import Html.Events exposing (onClick)
import Html.Keyed


type Msg
    = Bump


row : Int -> ( String, Html Msg )
row id =
    ( String.fromInt id, li [] [ text (String.fromInt id) ] )


states : Int -> List Int
states model =
    case model of
        0 ->
            %s

        1 ->
            %s

        _ ->
            %s


view : Int -> Html Msg
view model =
    div [] [ button [ onClick Bump ] [], Html.Keyed.node "ul" [] (List.map row (states model)) ]


main : Program () Int Msg
main =
    Browser.sandbox { init = 0, update = \_ model -> model + 1, view = view }
|}
    (shown (List.nth states 0)) (shown (List.nth states 1)) (shown (List.nth states 2))

let keyed_stub =
  Sample.dom
  ^ {|const serial = (node) =>
  node.tag === undefined
    ? node.text
    : "<" + node.tag + Object.keys(node.attributes).sort().map((key) => " " + key + "=\"" + node.attributes[key] + "\"").join("") + ">" + node.childNodes.map(serial).join("") + "</" + node.tag + ">";
const host = await mounted();
const rows = () => tagged(host, "li");
const pages = [serial(host)];
const keeps = [];
for (const _ of [1, 2]) {
  const marked = new Map(rows().map((row) => [shown(row), row]));
  fired(found(host, "button"), "click");
  await new Promise((settle) => setTimeout(settle));
  pages.push(serial(host));
  keeps.push(rows().map((row) => (marked.get(shown(row)) === row ? "=" : "+") + shown(row)).join(" "));
}
console.log([...pages, ...keeps].join("\n"));
|}

let keyed_verdict states =
  let page ids =
    Printf.sprintf "<body><div><button></button><ul>%s</ul></div></body>"
      (String.concat "" (List.map (fun id -> Printf.sprintf "<li>%d</li>" id) ids))
  in
  let keep before after =
    String.concat " "
      (List.map (fun id -> (if List.mem id before then "=" else "+") ^ string_of_int id) after)
  in
  let expected =
    String.concat "\n"
      (List.map page states
      @ [ keep (List.nth states 0) (List.nth states 1); keep (List.nth states 1) (List.nth states 2) ])
  in
  let actual = Dartea_test_delivery.printed_by ~program:(keyed_program states) ~stub:keyed_stub in
  if String.equal expected actual then true
  else Test.fail_reportf "expected:\n%s\nbut got:\n%s" expected actual

let law_keyed_rows_follow_every_edit =
  Test.make
    ~name:"keyed rows render exactly the oracle and keep the node of every surviving key, like elm/virtual-dom"
    ~count:60 ~print:keyed_program gen_states keyed_verdict

let law_keyed_rows_survive_growth_at_both_ends =
  Test.make ~name:"a key in the middle keeps its node when new keys arrive at both ends" ~count:1
    ~print:keyed_program (Gen.return [ [ 3; 11 ]; [ 1; 3; 21 ]; [ 0; 1; 3; 21; 40 ] ]) keyed_verdict

type toggle = On | Off

type class_atom = Named of string | Listed of (string * toggle) list

type bucket = Class_property | Class_attribute

type written = Branched | Spliced | Zipped

type class_case = { bucket : bucket; written : written; first : class_atom list; second : class_atom list }

let gen_class_case =
  let open Gen in
  let gen_atoms bucket =
    let listed = map (fun pairs -> Listed pairs) (list_size (int_range 0 3) (pair gen_word (oneof_list [ On; Off ]))) in
    let named = map (fun word -> Named word) gen_word in
    list_size (int_range 0 4)
      (match bucket with Class_property -> oneof [ named; listed ] | Class_attribute -> named)
  in
  oneof_list [ Class_property; Class_attribute ] >>= fun bucket ->
  map3
    (fun written first second -> { bucket; written; first; second })
    (oneof_list [ Branched; Spliced; Zipped ])
    (gen_atoms bucket) (gen_atoms bucket)

let padded case =
  let blank = Named "" in
  let width = max (List.length case.first) (List.length case.second) in
  let pad atoms = atoms @ List.init (width - List.length atoms) (fun _ -> blank) in
  match case.written with
  | Zipped -> (pad case.first, pad case.second)
  | Branched | Spliced -> (case.first, case.second)

let class_elm bucket atom =
  match (bucket, atom) with
  | Class_property, Named word -> Printf.sprintf "class \"%s\"" word
  | Class_attribute, Named word -> Printf.sprintf "attribute \"class\" \"%s\"" word
  | (Class_property | Class_attribute), Listed pairs ->
      let pair (word, toggle) =
        Printf.sprintf "( \"%s\", %s )" word (match toggle with On -> "True" | Off -> "False")
      in
      Printf.sprintf "classList [ %s ]" (String.concat ", " (List.map pair pairs))

let class_case_elm case =
  let first, second = padded case in
  let listed atoms = "[ " ^ String.concat ", " (List.map (class_elm case.bucket) atoms) ^ " ]" in
  match case.written with
  | Branched ->
      Printf.sprintf "(if model == 1 then p %s [] else p %s [])" (listed second) (listed first)
  | Spliced -> Printf.sprintf "p (if model == 1 then %s else %s) []" (listed second) (listed first)
  | Zipped ->
      let zipped one other =
        match (one, other) with
        | Named word, Named other_word when String.equal word other_word -> class_elm case.bucket one
        | Named word, Named other_word ->
            let chosen = Printf.sprintf "(if model == 1 then \"%s\" else \"%s\")" other_word word in
            begin match case.bucket with
            | Class_property -> "class " ^ chosen
            | Class_attribute -> "attribute \"class\" " ^ chosen
            end
        | (Named _ | Listed _), (Named _ | Listed _) ->
            Printf.sprintf "(if model == 1 then %s else %s)" (class_elm case.bucket other)
              (class_elm case.bucket one)
      in
      Printf.sprintf "p [ %s ] []" (String.concat ", " (List.map2 zipped first second))

let class_program cases =
  Printf.sprintf
    {|module Main exposing (main)

import Browser
import Html exposing (Html, button, div, p)
import Html.Attributes exposing (attribute, class, classList)
import Html.Events exposing (onClick)


type Msg
    = Bump


view : Int -> Html Msg
view model =
    div [] [ button [ onClick Bump ] [], %s ]


main : Program () Int Msg
main =
    Browser.sandbox { init = 0, update = \_ model -> model + 1, view = view }
|}
    (String.concat ", " (List.map class_case_elm cases))

let classes_of atoms =
  let shown atom =
    match atom with
    | Named word -> word
    | Listed pairs ->
        String.concat " "
          (List.filter_map (fun (word, toggle) -> match toggle with On -> Some word | Off -> None) pairs)
  in
  List.fold_left
    (fun held atom -> if String.equal held "" then shown atom else held ^ " " ^ shown atom)
    "" atoms

let class_stub =
  Sample.dom
  ^ {|const seen = (host) => tagged(host, "p").map((node) => JSON.stringify(node.attributes.class ?? "")).join(" ");
const host = await mounted();
const steps = [seen(host)];
for (let step = 0; step < 2; step += 1) {
  fired(found(host, "button"), "click");
  await new Promise((settle) => setTimeout(settle));
  steps.push(seen(host));
}
console.log(steps.join("\n"));
|}

let law_class_attributes_join_like_elm =
  Test.make ~name:"class attributes join like elm/virtual-dom on render and through every patch"
    ~count:40 ~print:class_program
    (Gen.list_size (Gen.int_range 1 4) gen_class_case)
    (fun cases ->
      let step pick =
        String.concat " "
          (List.map (fun case -> Printf.sprintf "%S" (classes_of (pick (padded case)))) cases)
      in
      let expected = String.concat "\n" [ step fst; step snd; step fst ] in
      let actual = Dartea_test_delivery.printed_by ~program:(class_program cases) ~stub:class_stub in
      if String.equal expected actual then true
      else Test.fail_reportf "expected:\n%s\nbut got:\n%s" expected actual)

let suite =
  QCheck_ounit.to_ounit2_test_list [
      law_blocks_render_like_the_oracle;
      law_constants_leave_no_trace;
      law_depth_costs_no_time;
      law_echoes_keep_a_program_small;
      law_keyed_rows_follow_every_edit;
      law_keyed_rows_survive_growth_at_both_ends;
      law_class_attributes_join_like_elm;
    ]
