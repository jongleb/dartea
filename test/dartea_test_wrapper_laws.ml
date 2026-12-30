open QCheck2

(** A type of the program. Every declared one takes a parameter, which it may leave unused. *)
type typ =
  | Number
  | Text
  | Parameter
  | Perhaps of typ
  | Many of typ
  | Both of typ * typ
  | Field of typ
  | Answer of typ
  | Kind of int * typ

(** How the module of the type opens a value of it. *)
type opening = By_case | By_argument | By_let | By_lambda | By_alias [@@deriving enumerate]

type access = Open | Opaque [@@deriving enumerate]
type kind = { constructors : typ list list; opening : opening; access : access }

(** How the other module makes a value. *)
type making = Straight | Qualified | Piped | Named | Passed | By_function [@@deriving enumerate]

type value =
  | A_number of int
  | A_text of string
  | A_maybe of value option
  | A_list of value list
  | A_pair of value * value
  | A_record of value
  | A_function of value
  | Made of { kind : int; constructor : int; payload : value list; making : making }

type question = { typ : typ; one : value; other : value }
type program = { kinds : kind list; questions : question list }

let rec filled argument typ =
  let inside = filled argument in
  match typ with
  | Parameter -> argument
  | Number | Text -> typ
  | Perhaps held -> Perhaps (inside held)
  | Many held -> Many (inside held)
  | Both (one, other) -> Both (inside one, inside other)
  | Field held -> Field (inside held)
  | Answer held -> Answer (inside held)
  | Kind (at, held) -> Kind (at, inside held)

let gen_type ~declared ~leaves =
  let rec sized depth =
    let leaf = Gen.oneof_list leaves in
    if depth = 0 then leaf
    else
      let inside = sized (depth - 1) in
      let own = if declared = 0 then leaf else Gen.map2 (fun at held -> Kind (at, held)) (Gen.int_bound (declared - 1)) inside in
      Gen.oneof_weighted
        [
          (3, leaf);
          (4, own);
          (1, Gen.map (fun held -> Perhaps held) inside);
          (1, Gen.map (fun held -> Many held) inside);
          (1, Gen.map (fun held -> Field held) inside);
          (1, Gen.map (fun held -> Answer held) inside);
          (1, Gen.map2 (fun one other -> Both (one, other)) inside inside);
        ]
  in
  sized 2

let gen_kind at =
  let payload = gen_type ~declared:at ~leaves:[ Number; Text; Parameter ] in
  let itself = Gen.return (Perhaps (Kind (at, Parameter))) in
  let payloads count = Gen.list_size (Gen.return count) payload in
  let constructors =
    Gen.oneof_weighted
      [
        (6, Gen.map (fun held -> [ held ]) (payloads 1));
        (1, Gen.map (fun held -> [ [ held ] ]) itself);
        (1, Gen.map (fun held -> [ held ]) (payloads 0));
        (1, Gen.map (fun held -> [ held ]) (payloads 2));
        (2, Gen.list_size (Gen.int_range 2 3) (Gen.bind (Gen.int_bound 2) payloads));
      ]
  in
  Gen.map3
    (fun constructors opening access -> { constructors; opening; access })
    constructors (Gen.oneof_list all_of_opening) (Gen.oneof_list all_of_access)

let rec gen_value ~kinds ~depth typ =
  let inside = gen_value ~kinds ~depth:(depth - 1) in
  match typ with
  | Number | Parameter -> Gen.map (fun number -> A_number number) (Gen.int_bound 2)
  | Text -> Gen.map (fun text -> A_text text) (Gen.oneof_list [ ""; "a"; "b c" ])
  | Perhaps _ when depth <= 0 -> Gen.return (A_maybe None)
  | Perhaps held -> Gen.map (fun held -> A_maybe held) (Gen.option (inside held))
  | Many held -> Gen.map (fun items -> A_list items) (Gen.list_size (Gen.int_bound (if depth <= 0 then 0 else 2)) (inside held))
  | Both (one, other) -> Gen.map2 (fun one other -> A_pair (one, other)) (inside one) (inside other)
  | Field held -> Gen.map (fun held -> A_record held) (inside held)
  | Answer held -> Gen.map (fun held -> A_function held) (inside held)
  | Kind (kind, argument) ->
      let { constructors; access; _ } = List.nth kinds kind in
      let making = match access with Open -> Gen.oneof_list all_of_making | Opaque -> Gen.return By_function in
      Gen.bind (Gen.int_bound (List.length constructors - 1)) @@ fun constructor ->
      Gen.map2
        (fun payload making -> Made { kind; constructor; payload; making })
        (Gen.flatten_list (List.map (fun part -> inside (filled argument part)) (List.nth constructors constructor)))
        making

let gen_program =
  Gen.bind (Gen.int_range 1 5) @@ fun count ->
  Gen.bind (Gen.flatten_list (List.init count gen_kind)) @@ fun kinds ->
  let question =
    Gen.bind (gen_type ~declared:count ~leaves:[ Number; Text ]) @@ fun held ->
    Gen.bind (Gen.int_bound (count - 1)) @@ fun at ->
    let typ = Kind (at, held) in
    let value = gen_value ~kinds ~depth:3 typ in
    Gen.map2 (fun one other -> { typ; one; other }) value value
  in
  Gen.map (fun questions -> { kinds; questions }) (Gen.list_size (Gen.int_range 1 8) question)

let constructor_name kind constructor = Printf.sprintf "K%d_%d" kind constructor
let maker_name kind constructor = Printf.sprintf "make%d_%d" kind constructor

let rec holds_function ~kinds typ =
  let inside = holds_function ~kinds in
  match typ with
  | Answer _ -> true
  | Number | Text | Parameter -> false
  | Perhaps held | Many held | Field held -> inside held
  | Both (one, other) -> inside one || inside other
  | Kind (at, argument) ->
      let itself part = match part with Perhaps (Kind (held, Parameter)) -> Int.equal held at | _ -> false in
      inside argument
      || List.exists (List.exists (fun part -> (not (itself part)) && inside part)) (List.nth kinds at).constructors

let kinds_source kinds =
  let rec written typ =
    match typ with
    | Number -> "Int"
    | Text -> "String"
    | Parameter -> "a"
    | Perhaps held -> Printf.sprintf "(Maybe %s)" (written held)
    | Many held -> Printf.sprintf "(List %s)" (written held)
    | Both (one, other) -> Printf.sprintf "( %s, %s )" (written one) (written other)
    | Field held -> Printf.sprintf "{ held : %s }" (written held)
    | Answer held -> Printf.sprintf "(Int -> %s)" (written held)
    | Kind (at, held) -> Printf.sprintf "(K%d %s)" at (written held)
  in
  let rec teller typ =
    match typ with
    | Number -> "String.fromInt"
    | Text -> "identity"
    | Parameter -> "tellA"
    | Perhaps held -> Printf.sprintf "(tellMaybe %s)" (teller held)
    | Many held -> Printf.sprintf "(tellList %s)" (teller held)
    | Both (one, other) -> Printf.sprintf "(tellPair %s %s)" (teller one) (teller other)
    | Field held -> Printf.sprintf "(tellField %s)" (teller held)
    | Answer held -> Printf.sprintf "(tellAnswer %s)" (teller held)
    | Kind (at, held) -> Printf.sprintf "(tell%d %s)" at (teller held)
  in
  let names payload = List.mapi (fun at _ -> Printf.sprintf "p%d" at) payload in
  let declaration at { constructors; opening; _ } =
    let pattern constructor payload = String.concat " " (constructor_name at constructor :: names payload) in
    let told constructor payload =
      Printf.sprintf "\"%s(\" ++ String.join \",\" [ %s ] ++ \")\"" (constructor_name at constructor)
        (String.concat ", " (List.map2 (fun typ name -> Printf.sprintf "%s %s" (teller typ) name) payload (names payload)))
    in
    let by_case () =
      Printf.sprintf "tell%d tellA whole =\n    case whole of\n%s" at
        (String.concat "\n\n"
           (List.mapi
              (fun constructor payload -> Printf.sprintf "        %s ->\n            %s" (pattern constructor payload) (told constructor payload))
              constructors))
    in
    let teller =
      match (constructors, opening) with
      | [ payload ], By_argument -> Printf.sprintf "tell%d tellA (%s) =\n    %s" at (pattern 0 payload) (told 0 payload)
      | [ payload ], By_let ->
          Printf.sprintf "tell%d tellA whole =\n    let\n        (%s) =\n            whole\n    in\n    %s" at (pattern 0 payload) (told 0 payload)
      | [ payload ], By_lambda -> Printf.sprintf "tell%d tellA =\n    \\(%s) -> %s" at (pattern 0 payload) (told 0 payload)
      | [ payload ], By_alias ->
          Printf.sprintf "tell%d tellA ((%s) as whole) =\n    if List.length [ whole ] == 1 then\n        %s\n\n    else\n        \"\"" at
            (pattern 0 payload) (told 0 payload)
      | _, (By_case | By_argument | By_let | By_lambda | By_alias) -> by_case ()
    in
    let maker constructor payload =
      let given = names payload in
      Printf.sprintf "%s =\n    %s" (String.concat " " (maker_name at constructor :: given))
        (String.concat " " (constructor_name at constructor :: given))
    in
    let annotated constructor payload =
      Printf.sprintf "%s : %s\n%s" (maker_name at constructor)
        (String.concat " -> " (List.map written payload @ [ Printf.sprintf "K%d a" at ]))
        (maker constructor payload)
    in
    String.concat "\n\n\n"
      (Printf.sprintf "type K%d a\n    = %s" at
         (String.concat "\n    | "
            (List.mapi
               (fun constructor payload -> String.concat " " (constructor_name at constructor :: List.map written payload))
               constructors))
      :: Printf.sprintf "tell%d : (a -> String) -> K%d a -> String\n%s" at at teller
      :: List.mapi annotated constructors)
  in
  let exposed at { constructors; access; _ } =
    (match access with Open -> Printf.sprintf "K%d(..)" at | Opaque -> Printf.sprintf "K%d" at)
    :: Printf.sprintf "tell%d" at
    :: List.mapi (fun constructor _ -> maker_name at constructor) constructors
  in
  Printf.sprintf
    {|module Kinds exposing (tellMaybe, tellList, tellPair, tellField, tellAnswer, %s)


tellMaybe tell held =
    Maybe.withDefault "no" (Maybe.map tell held)


tellList tell items =
    "[" ++ String.join "," (List.map tell items) ++ "]"


tellPair tellOne tellOther ( one, other ) =
    tellOne one ++ "&" ++ tellOther other


tellField tell { held } =
    "{" ++ tell held ++ "}"


tellAnswer tell answer =
    "?" ++ tell (answer 0)


%s
|}
    (String.concat ", " (List.concat (List.mapi exposed kinds)))
    (String.concat "\n\n\n" (List.mapi declaration kinds))

let rec teller typ =
  match typ with
  | Number | Parameter -> "String.fromInt"
  | Text -> "identity"
  | Perhaps held -> Printf.sprintf "(tellMaybe %s)" (teller held)
  | Many held -> Printf.sprintf "(tellList %s)" (teller held)
  | Both (one, other) -> Printf.sprintf "(tellPair %s %s)" (teller one) (teller other)
  | Field held -> Printf.sprintf "(tellField %s)" (teller held)
  | Answer held -> Printf.sprintf "(tellAnswer %s)" (teller held)
  | Kind (at, held) -> Printf.sprintf "(tell%d %s)" at (teller held)

let rec elm ?(depth = 0) value =
  let elm = elm ~depth:(depth + 1) in
  match value with
  | A_number number -> string_of_int number
  | A_text text -> Printf.sprintf "%S" text
  | A_maybe held -> Option.fold ~none:"Nothing" ~some:(fun held -> Printf.sprintf "(Just %s)" (elm held)) held
  | A_list items -> Printf.sprintf "[ %s ]" (String.concat ", " (List.map elm items))
  | A_pair (one, other) -> Printf.sprintf "( %s, %s )" (elm one) (elm other)
  | A_record held -> Printf.sprintf "{ held = %s }" (elm held)
  | A_function held -> Printf.sprintf "(\\_ -> %s)" (elm held)
  | Made { kind; constructor; payload; making } -> begin
      let name = constructor_name kind constructor in
      let applied name payload = Printf.sprintf "(%s)" (String.concat " " (name :: List.map elm payload)) in
      match (making, List.rev payload) with
      | By_function, _ -> applied (maker_name kind constructor) payload
      | Qualified, _ -> applied ("Kinds." ^ name) payload
      | Piped, last :: before -> Printf.sprintf "(%s |> %s)" (elm last) (applied name (List.rev before))
      | Named, _ ->
          let own = Printf.sprintf "named%d" depth in
          Printf.sprintf "(let %s = %s in %s)" own name (applied own payload)
      | Passed, _ :: _ -> applied (Printf.sprintf "hand 1 %s" name) payload
      | Straight, _ | (Piped | Passed), [] -> applied name payload
    end

let answers_source { kinds; questions } =
  let answers { typ; one; other } =
    Printf.sprintf "%s %s" (teller typ) (elm one)
    :: Printf.sprintf "Debug.toString %s" (elm one)
    :: (if holds_function ~kinds typ then []
        else [ Printf.sprintf "Debug.toString (%s == %s)" (elm one) (elm other); Printf.sprintf "Debug.toString (%s /= %s)" (elm one) (elm other) ])
  in
  Printf.sprintf
    "module Answers exposing (answers)\n\nimport Kinds exposing (..)\n\n\nhand : Int -> (a -> b) -> a -> b\nhand fuel make given =\n    if fuel == 0 then\n        make given\n\n    else\n        hand (fuel - 1) make given\n\n\nanswers : Int -> String\nanswers _ =\n    String.join \"|\"\n        [ %s\n        ]\n"
    (String.concat "\n        , " (List.concat_map answers questions))

let rec told typ value ~kinds =
  let inside = told ~kinds in
  match (typ, value) with
  | _, A_number number -> string_of_int number
  | _, A_text text -> text
  | Perhaps held, A_maybe value -> Option.fold ~none:"no" ~some:(inside held) value
  | Many held, A_list items -> Printf.sprintf "[%s]" (String.concat "," (List.map (inside held) items))
  | Both (first, second), A_pair (one, other) -> inside first one ^ "&" ^ inside second other
  | Field held, A_record value -> Printf.sprintf "{%s}" (inside held value)
  | Answer held, A_function value -> "?" ^ inside held value
  | Kind (at, argument), Made { constructor; payload; _ } ->
      let parts = List.nth (List.nth kinds at).constructors constructor in
      Printf.sprintf "%s(%s)" (constructor_name at constructor)
        (String.concat "," (List.map2 (fun part value -> inside (filled argument part) value) parts payload))
  | (Number | Text | Parameter | Perhaps _ | Many _ | Both _ | Field _ | Answer _ | Kind _), _ -> assert false

let rec shown value =
  let argument value =
    let text = shown value in
    if String.contains text ' ' && not (List.mem text.[0] [ '{'; '('; '['; '<'; '"' ]) then Printf.sprintf "(%s)" text else text
  in
  match value with
  | A_number number -> string_of_int number
  | A_text text -> Printf.sprintf "%S" text
  | A_maybe held -> Option.fold ~none:"Nothing" ~some:(fun held -> "Just " ^ argument held) held
  | A_list items -> Printf.sprintf "[%s]" (String.concat "," (List.map shown items))
  | A_pair (one, other) -> Printf.sprintf "(%s,%s)" (shown one) (shown other)
  | A_record held -> Printf.sprintf "{ held = %s }" (shown held)
  | A_function _ -> "<function>"
  | Made { kind; constructor; payload; _ } ->
      String.concat " " (constructor_name kind constructor :: List.map argument payload)

let wanted { kinds; questions } =
  let answers { typ; one; other } =
    let same = String.equal (shown one) (shown other) in
    let truth held = if held then "True" else "False" in
    told ~kinds typ one :: shown one :: (if holds_function ~kinds typ then [] else [ truth same; truth (not same) ])
  in
  String.concat "|" (List.concat_map answers questions)

let sources program = [ ("Kinds.elm", kinds_source program.kinds); ("Answers.elm", answers_source program) ]
let written program = String.concat "\n\n" (List.map snd (sources program))

let quoted text =
  let escaped = String.concat "\\\"" (String.split_on_char '"' text) in
  Printf.sprintf "[%s]" (String.concat "," (List.init 3 (fun _ -> "\"" ^ escaped ^ "\"")))

let law_answers ~name by =
  Test.make ~name ~count:(Sample.setting "DARTEA_WRAPPER_LAWS" ~default:40) ~print:written gen_program (fun program ->
      match (by (sources program) : Dartea_test_elm_laws.verdict) with
      | Printed found when String.equal found (quoted (wanted program)) -> true
      | Printed found -> Test.fail_reportf "wanted:\n%s\nfound:\n%s" (quoted (wanted program)) found
      | Refused report -> Test.fail_reportf "refused:\n%s" report
      | Set_apart -> Test.fail_report "the compiler broke")

(** What lies under the wrappers of the watched value. *)
type core = Whole | Words | Pair [@@deriving enumerate]

type change = Same | Other [@@deriving enumerate]

let gen_watch =
  Gen.triple (Gen.int_bound 3) (Gen.oneof_list all_of_core) (Gen.list_size (Gen.int_range 1 6) (Gen.oneof_list all_of_change))

let watch_source (depth, core, changes) =
  let typ, made, read =
    match core with
    | Whole -> ("Int", "number", "String.fromInt held")
    | Words -> ("String", "(String.fromInt number)", "held")
    | Pair -> ("Pair", "(Pair number 0)", "(case held of\n        Pair one _ -> String.fromInt one)")
  in
  let level at = if at = 0 then typ else Printf.sprintf "W%d" at in
  let wrapped inside = List.fold_left (fun inside at -> Printf.sprintf "(W%d %s)" at inside) inside (List.init depth succ) in
  Printf.sprintf
    {|module Main exposing (main)

import Browser
import Html exposing (Html, button, div, p, text)
import Html.Events exposing (onClick)


type Pair
    = Pair Int Int


%s


type alias Model =
    { watched : %s, number : Int }


make : Int -> %s
make number =
    %s


update : Int -> Model -> Model
update step model =
    { model | watched = make (model.number + step), number = model.number + step }


shown : %s -> String
shown %s =
    let
        _ =
            Debug.log "run" ()
    in
    %s


view : Model -> Html Int
view model =
    div [] [ div [] [ %s ], p [] [ text (shown model.watched) ] ]


main : Program () Model Int
main =
    Browser.sandbox { init = { watched = make 1, number = 1 }, update = update, view = view }
|}
    (String.concat "\n\n\n" (List.init depth (fun at -> Printf.sprintf "type W%d\n    = W%d %s" (at + 1) (at + 1) (level at))))
    (level depth) (level depth) (wrapped made) (level depth) (wrapped "held") read
    (String.concat ", "
       (List.map (fun change -> Printf.sprintf "button [ onClick %d ] []" (match change with Same -> 0 | Other -> 1)) changes))

let law_a_wrapper_is_watched_by_its_value =
  Test.make ~name:"a wrapper made again around the same value changes nothing"
    ~count:(Sample.setting "DARTEA_WRAPPER_LAWS" ~default:40)
    ~print:watch_source gen_watch
    (fun ((_, core, changes) as watch) ->
      let layout = match core with Whole | Words -> Models.Wrappers.Bare | Pair -> Models.Wrappers.layout ~constructors:One ~fields:Several in
      let look (place, before, lines) change =
        let number = Models.Wrappers.opened before + match change with Same -> 0 | Other -> 1 in
        let value = Models.Wrappers.build layout ~place number in
        let ran = if Models.Wrappers.same before value then 0 else 1 in
        (place + 1, value, Printf.sprintf "%d %d" ran number :: lines)
      in
      let _, _, lines = List.fold_left look (1, Models.Wrappers.build layout ~place:0 1, [ "1 1" ]) changes in
      let wanted = String.concat "\n" (List.rev lines) in
      let found = String.trim (Dartea_test_delivery.printed_by ~program:(watch_source watch) ~stub:Dartea_test_read_laws.stub) in
      String.equal wanted found || Test.fail_reportf "wanted:\n%s\nfound:\n%s" wanted found)

let suite =
  Sample.seeded
    (law_answers ~name:"a wrapper means the same as any other type" Dartea_test_elm_laws.by_dartea
    :: law_a_wrapper_is_watched_by_its_value
    :: Option.fold ~none:[]
         ~some:(fun elm -> [ law_answers ~name:"Elm answers as this model does" (Dartea_test_elm_laws.by_elm ~elm) ])
         (Sys.getenv_opt "DARTEA_ELM"))
