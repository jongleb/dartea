open QCheck2
open Dartea_test_wrapper_laws

type json = Null | Whole of int | Words of string | Several of json list | Object of (string * json) list

(** What stands in the JSON for a type with one constructor and one field. *)
type coding = Bare | Tagged [@@deriving enumerate]

type building = By_map | By_pipeline | By_and_then [@@deriving enumerate]
type style = { coding : coding; building : building }

(** Where the encoders and decoders are written. *)
type place = Beside | Apart [@@deriving enumerate]

type coder = { program : program; styles : style list; place : place; broken : (typ * json) list }

let is_itself at typ = match typ with Perhaps (Kind (held, Parameter)) -> Int.equal held at | _ -> false

(** How the constructors of one type are coded, once its style meets its shape. *)
type plan = Field_alone of typ | Object_of of typ list list

let plan ~style at { constructors; _ } =
  match (constructors, style.coding) with
  | [ [ held ] ], Bare when not (is_itself at held) -> Field_alone held
  | constructors, (Bare | Tagged) -> Object_of constructors

let rec json ~plans typ value =
  let inside = json ~plans in
  match (typ, value) with
  | _, A_number number -> Whole number
  | _, A_text text -> Words text
  | Perhaps held, A_maybe value -> Option.fold ~none:Null ~some:(inside held) value
  | Many held, A_list items -> Several (List.map (inside held) items)
  | Both (first, second), A_pair (one, other) -> Several [ inside first one; inside second other ]
  | Field held, A_record value -> Object [ ("held", inside held value) ]
  | Kind (at, argument), Made { constructor; payload; _ } -> begin
      let coded part value = inside (filled argument part) value in
      match (List.nth plans at, payload) with
      | Field_alone held, [ value ] -> coded held value
      | Field_alone _, _ -> assert false
      | Object_of constructors, _ ->
          Object
            (("tag", Words (constructor_name at constructor))
            :: List.mapi
                 (fun at (part, value) -> (Printf.sprintf "p%d" at, coded part value))
                 (List.combine (List.nth constructors constructor) payload))
    end
  | (Number | Text | Parameter | Perhaps _ | Many _ | Both _ | Field _ | Answer _ | Kind _), _ -> assert false

(** What comes back: a [Just] whose value is written as null is read as [Nothing]. *)
let rec settled ~kinds ~plans typ value =
  let inside = settled ~kinds ~plans in
  match (typ, value) with
  | Perhaps held, A_maybe (Some value) -> begin
      match json ~plans held value with
      | Null -> A_maybe None
      | Whole _ | Words _ | Several _ | Object _ -> A_maybe (Some (inside held value))
    end
  | Many held, A_list items -> A_list (List.map (inside held) items)
  | Both (first, second), A_pair (one, other) -> A_pair (inside first one, inside second other)
  | Field held, A_record value -> A_record (inside held value)
  | Kind (at, argument), Made made ->
      let parts = List.nth (List.nth kinds at).constructors made.constructor in
      Made { made with payload = List.map2 (fun part value -> inside (filled argument part) value) parts made.payload }
  | (Number | Text | Parameter | Perhaps _ | Many _ | Both _ | Field _ | Answer _ | Kind _), _ -> value

let rec text json =
  match json with
  | Null -> "null"
  | Whole number -> string_of_int number
  | Words words -> Dartea_test_codec_laws.quoted words
  | Several items -> Printf.sprintf "[%s]" (String.concat "," (List.map text items))
  | Object fields ->
      Printf.sprintf "{%s}"
        (String.concat "," (List.map (fun (name, held) -> Dartea_test_codec_laws.quoted name ^ ":" ^ text held) fields))

let gen_broken json =
  let other = Gen.oneof_list [ Null; Whole 7; Words "x"; Words "K0_0"; Several []; Several [ Whole 1 ]; Object []; Object [ ("tag", Words "K1_0") ] ] in
  let at_one items change =
    Gen.bind (Gen.int_bound (List.length items - 1)) @@ fun chosen ->
    Gen.flatten_list (List.mapi (fun at item -> if Int.equal at chosen then change item else Gen.return item) items)
  in
  let rec broken json =
    match json with
    | Null | Whole _ | Words _ | Several [] | Object [] -> other
    | Several (first :: rest as items) ->
        Gen.oneof_weighted
          [ (1, other); (3, Gen.map (fun items -> Several items) (at_one items broken)); (1, Gen.return (Several rest)); (1, Gen.return (Several (first :: items))) ]
    | Object (_ :: rest as fields) ->
        Gen.oneof_weighted
          [
            (1, other);
            (5, Gen.map (fun fields -> Object fields) (at_one fields (fun (name, held) -> Gen.map (fun held -> (name, held)) (broken held))));
            (1, Gen.return (Object rest));
            (1, Gen.return (Object (List.rev rest)));
          ]
  in
  broken json

let plans { program = { kinds; _ }; styles; _ } = List.mapi (fun at (style, kind) -> plan ~style at kind) (List.combine styles kinds)

let gen_coder =
  let gen_style = Gen.map2 (fun coding building -> { coding; building }) (Gen.oneof_list all_of_coding) (Gen.oneof_list all_of_building) in
  Gen.bind (Gen.pair (gen_program ~contents:Data) (Gen.oneof_list all_of_place)) @@ fun (program, place) ->
  let kinds =
    List.map (fun kind -> match place with Beside -> kind | Apart -> { kind with access = Open }) program.kinds
  in
  Gen.bind (Gen.flatten_list (List.map (Fun.const gen_style) kinds)) @@ fun styles ->
  let coder = { program = { program with kinds }; styles; place; broken = [] } in
  let plans = plans coder in
  let broken { typ; one; _ } = Gen.map (fun json -> (typ, json)) (gen_broken (json ~plans typ one)) in
  Gen.map (fun broken -> { coder with broken }) (Gen.flatten_list (List.map broken program.questions))

let rec encoder typ =
  match typ with
  | Number -> "E.int"
  | Text -> "E.string"
  | Parameter -> "encodeA"
  | Perhaps held -> Printf.sprintf "(encodeMaybe %s)" (encoder held)
  | Many held -> Printf.sprintf "(E.list %s)" (encoder held)
  | Both (one, other) -> Printf.sprintf "(encodePair %s %s)" (encoder one) (encoder other)
  | Field held -> Printf.sprintf "(encodeField %s)" (encoder held)
  | Kind (at, held) -> Printf.sprintf "(encode%d %s)" at (encoder held)
  | Answer _ -> assert false

let rec decoder typ =
  match typ with
  | Number -> "D.int"
  | Text -> "D.string"
  | Parameter -> "decodeA"
  | Perhaps held -> Printf.sprintf "(D.nullable %s)" (decoder held)
  | Many held -> Printf.sprintf "(D.list %s)" (decoder held)
  | Both (one, other) -> Printf.sprintf "(decodePair %s %s)" (decoder one) (decoder other)
  | Field held -> Printf.sprintf "(decodeField %s)" (decoder held)
  | Kind (at, held) -> Printf.sprintf "(decode%d %s)" at (decoder held)
  | Answer _ -> assert false

let coders_source ~plans styles =
  let coders at ({ building; _ }, plan) =
    let name = constructor_name at in
    let built constructor parts =
      let names = List.mapi (fun at _ -> Printf.sprintf "p%d" at) parts in
      match (building, parts) with
      | _, [] -> Printf.sprintf "D.succeed %s" (name constructor)
      | By_map, [ one ] -> Printf.sprintf "D.map %s %s" (name constructor) one
      | By_map, _ :: _ :: _ -> Printf.sprintf "D.map%d %s %s" (List.length parts) (name constructor) (String.concat " " parts)
      | By_pipeline, _ :: _ ->
          String.concat " |> " (Printf.sprintf "D.succeed %s" (name constructor) :: List.map (Printf.sprintf "andMap %s") parts)
      | By_and_then, _ :: _ ->
          List.fold_right2
            (fun name part rest -> Printf.sprintf "(%s |> D.andThen (\\%s -> %s))" part name rest)
            names parts
            (Printf.sprintf "D.succeed (%s)" (String.concat " " (name constructor :: names)))
    in
    let encoded, decoded =
      match plan with
      | Field_alone held ->
          (Printf.sprintf "        %s p0 ->\n            %s p0" (name 0) (encoder held), built 0 [ decoder held ])
      | Object_of constructors ->
          let written constructor parts =
            Printf.sprintf "        %s ->\n            E.object [ %s ]"
              (String.concat " " (name constructor :: List.mapi (fun at _ -> Printf.sprintf "p%d" at) parts))
              (String.concat ", "
                 (Printf.sprintf "( \"tag\", E.string \"%s\" )" (name constructor)
                 :: List.mapi (fun at part -> Printf.sprintf "( \"p%d\", %s p%d )" at (encoder part) at) parts))
          in
          let field at_part part =
            let part = if is_itself at part then Printf.sprintf "(D.lazy (\\_ -> %s))" (decoder part) else decoder part in
            Printf.sprintf "(D.field \"p%d\" %s)" at_part part
          in
          let read constructor parts =
            Printf.sprintf "                \"%s\" ->\n                    %s" (name constructor) (built constructor (List.mapi field parts))
          in
          ( String.concat "\n\n" (List.mapi written constructors),
            Printf.sprintf
              "D.field \"tag\" D.string\n        |> D.andThen\n            (\\tag ->\n                case tag of\n%s\n\n                    other ->\n                        D.fail (\"no \" ++ other)\n            )"
              (String.concat "\n\n" (List.mapi (fun at parts -> String.concat "\n    " (String.split_on_char '\n' ("    " ^ read at parts))) constructors)) )
    in
    Printf.sprintf
      "encode%d : (a -> E.Value) -> K%d a -> E.Value\nencode%d encodeA whole =\n    case whole of\n%s\n\n\ndecode%d : D.Decoder a -> D.Decoder (K%d a)\ndecode%d decodeA =\n    %s"
      at at at encoded at at at decoded
  in
  {|encodeMaybe encode held =
    Maybe.withDefault E.null (Maybe.map encode held)


encodePair encodeOne encodeOther ( one, other ) =
    E.list identity [ encodeOne one, encodeOther other ]


encodeField encode { held } =
    E.object [ ( "held", encode held ) ]


decodePair one other =
    D.map2 Tuple.pair (D.index 0 one) (D.index 1 other)


decodeField held =
    D.map (\inside -> { held = inside }) (D.field "held" held)


andMap =
    D.map2 (|>)


|}
  ^ String.concat "\n\n\n" (List.mapi coders (List.combine styles plans))

(** Which JSON a program is asked about. *)
type asked = Sound | Sound_and_broken

let sources ~asked ({ program = { kinds; questions }; styles; place; broken } as coder) =
  let definitions = coders_source ~plans:(plans coder) styles in
  let imports = [ "import Json.Decode as D"; "import Json.Encode as E" ] in
  let names =
    [ "encodeMaybe"; "encodePair"; "encodeField"; "decodePair"; "decodeField" ]
    @ List.concat (List.mapi (fun at _ -> [ Printf.sprintf "encode%d" at; Printf.sprintf "decode%d" at ]) kinds)
  in
  let answers { typ; one; _ } =
    let encoded = Printf.sprintf "(%s %s)" (encoder typ) (elm one) in
    [
      Printf.sprintf "E.encode 0 %s" encoded;
      Printf.sprintf "taken %s %s (E.encode 2 %s)" (decoder typ) (teller ~parameter:"String.fromInt" typ) encoded;
      Printf.sprintf "shown %s (D.decodeValue %s %s)" (teller ~parameter:"String.fromInt" typ) (decoder typ) encoded;
    ]
  in
  let refused (typ, json) = Printf.sprintf "taken %s %s %S" (decoder typ) (teller ~parameter:"String.fromInt" typ) (text json) in
  let refusals = match asked with Sound -> [] | Sound_and_broken -> List.map refused broken in
  let modules =
    match place with
    | Beside -> [ ("Kinds.elm", kinds_source ~beside:{ imports; names; definitions } kinds) ]
    | Apart ->
        [
          ("Kinds.elm", kinds_source ~beside:nothing kinds);
          ( "Coders.elm",
            Printf.sprintf "module Coders exposing (%s)\n\nimport Kinds exposing (..)\n%s\n\n\n%s\n" (String.concat ", " names)
              (String.concat "\n" imports) definitions );
        ]
  in
  let answers_source =
    Printf.sprintf
      {|module Answers exposing (answers)

import Json.Decode as D
import Json.Encode as E
import Kinds exposing (..)
%s


hand : Int -> (a -> b) -> a -> b
hand fuel make given =
    if fuel == 0 then
        make given

    else
        hand (fuel - 1) make given


shown : (a -> String) -> Result D.Error a -> String
shown tell result =
    case result of
        Ok held ->
            "ok " ++ tell held

        Err error ->
            D.errorToString error


taken : D.Decoder a -> (a -> String) -> String -> String
taken decode tell written =
    shown tell (D.decodeString decode written)


answers : Int -> String
answers _ =
    String.join "|"
        [ %s
        ]
|}
      (match place with Beside -> "" | Apart -> "import Coders exposing (..)")
      (String.concat "\n        , " (List.concat_map answers questions @ refusals))
  in
  modules @ [ ("Answers.elm", answers_source) ]

let wanted ({ program = { kinds; questions }; _ } as coder) =
  let plans = plans coder in
  let answers { typ; one; _ } =
    let back = "ok " ^ told ~kinds typ (settled ~kinds ~plans typ one) in
    [ text (json ~plans typ one); back; back ]
  in
  String.concat "|" (List.concat_map answers questions)

let suite =
  let count = Sample.setting "DARTEA_CODER_LAWS" ~default:40 in
  let law_a_value_comes_back =
    let sources = sources ~asked:Sound in
    let print coder = String.concat "\n\n" (List.map snd (sources coder)) in
    Test.make ~name:"a value goes through its own encoder and decoder and comes back" ~count ~print gen_coder (fun coder ->
        Dartea_test_elm_laws.prints (wanted coder) (Dartea_test_elm_laws.by_dartea (sources coder)))
  in
  let against_elm elm =
    Dartea_test_elm_laws.agree_on ~elm ~name:"an own decoder refuses broken JSON with the words of Elm" ~count gen_coder
      ~sources:(sources ~asked:Sound_and_broken)
  in
  Sample.seeded (law_a_value_comes_back :: Option.to_list (Option.map against_elm (Sys.getenv_opt "DARTEA_ELM")))
