open QCheck2

(** How a function that prepares something writes its body. *)
type shape = Straight | Under_if | Under_case | With_plain_let | With_two_more [@@deriving enumerate]

type home = Here | Elsewhere | Inside [@@deriving enumerate, equal]

(** What stands between the function and its use. *)
type road = Straight_to | Renamed | Wrapped | Wrapped_inside [@@deriving enumerate]

(** How the prepared function is used. *)
type use =
  | Mapped of int
  | Held_at_top of int
  | Held_in_let of int
  | In_record of int
  | Composed of int
  | Passed_on of int
  | Chosen of int
  | In_list of int
  | Whole of int  (** Both arguments at once, every time. *)

type part = { shape : shape; home : home; road : road; key : int; use : use }

let gen_part =
  let gen_use =
    Gen.bind (Gen.int_range 0 5) (fun times ->
        Gen.oneof_list
          [
            Mapped times; Held_at_top times; Held_in_let times; In_record times; Composed times; Passed_on times; Chosen times;
            In_list times; Whole times;
          ])
  in
  Gen.map3
    (fun (shape, home, road) key use ->
      match (home, use) with
      | Inside, (Held_at_top _ | In_record _) -> { shape; home = Here; road; key; use }
      | _ -> { shape; home; road; key; use })
    (Gen.triple (Gen.oneof_list all_of_shape) (Gen.oneof_list all_of_home) (Gen.oneof_list all_of_road))
    (Gen.int_range 0 9) gen_use

let maker ~margin ~name shape =
  let body =
    match shape with
    | Straight -> [ "let"; "    ready = Debug.log \"made\" (key * 3)"; "in"; "\\item -> ready + item" ]
    | With_plain_let -> [ "let"; "    ready = Debug.log \"made\" (key * 3)"; "    same = ready"; "in"; "\\item -> same + item" ]
    | Under_if ->
        [
          "if key > 4 then"; "    let"; "        ready = Debug.log \"made\" (key * 3)"; "    in"; "    \\item -> ready + item"; "else";
          "    let"; "        ready = Debug.log \"made\" (key + key + key)"; "    in"; "    \\item -> item + ready";
        ]
    | Under_case ->
        [
          "case Debug.log \"made\" (key * 3) of"; "    0 ->"; "        \\item -> item"; ""; "    ready ->"; "        \\item -> ready + item";
        ]
    | With_two_more -> [ "let"; "    ready = Debug.log \"made\" (key * 3)"; "in"; "(+) (ready + 0)" ]
  in
  let line text = if String.equal text "" then "" else String.make margin ' ' ^ text in
  String.concat "\n" (List.map line ((name ^ " key =") :: List.map (( ^ ) "    ") body))

let sources parts =
  let name at = Printf.sprintf "make%d" at in
  let made { home; _ } at =
    match home with Here | Inside -> name at | Elsewhere -> "Other." ^ name at
  in
  let called at ({ road; key; _ } as part) =
    match road with
    | Straight_to -> Printf.sprintf "%s %d" (made part at) key
    | Renamed -> Printf.sprintf "(let other = %s in other %d)" (made part at) key
    | Wrapped -> Printf.sprintf "way%d %d" at key
    | Wrapped_inside -> Printf.sprintf "(let way key = %s key in way %d)" (made part at) key
  in
  let numbers times = Printf.sprintf "(List.range 1 %d)" times in
  let answer at ({ use; _ } as part) =
    let made = called at part in
    match use with
    | Mapped times -> Printf.sprintf "List.sum (List.map (%s) %s)" made (numbers times)
    | Held_at_top times -> Printf.sprintf "List.sum (List.map top%d %s)" at (numbers times)
    | Held_in_let times ->
        Printf.sprintf "(let held = %s in List.foldl (\\item sum -> sum + held item) 0 %s)" made (numbers times)
    | In_record times -> Printf.sprintf "List.sum (List.map top%d.make %s)" at (numbers times)
    | Composed times -> Printf.sprintf "List.sum (List.map (%s >> (+) 1) %s)" made (numbers times)
    | Passed_on times -> Printf.sprintf "through (%s) %d" made times
    | Chosen times -> Printf.sprintf "List.sum (List.map (if model > 5 then identity else %s) %s)" made (numbers times)
    | In_list times -> Printf.sprintf "List.sum (List.concatMap (\\f -> List.map f %s) [ %s, %s ])" (numbers times) made made
    | Whole times -> Printf.sprintf "List.sum (List.map (\\item -> %s item) %s)" made (numbers times)
  in
  let top at ({ use; _ } as part) =
    match use with
    | Held_at_top _ -> Some (Printf.sprintf "top%d : Int -> Int\ntop%d =\n    %s" at at (called at part))
    | In_record _ -> Some (Printf.sprintf "top%d : { make : Int -> Int }\ntop%d =\n    { make = %s }" at at (called at part))
    | Mapped _ | Held_in_let _ | Composed _ | Passed_on _ | Chosen _ | In_list _ | Whole _ -> None
  in
  let makers wanted ~margin =
    List.concat
      (List.mapi
         (fun at { home; shape; _ } ->
           if equal_home home wanted then
             [ Printf.sprintf "%s%s : Int -> Int -> Int\n%s" (String.make margin ' ') (name at) (maker ~margin ~name:(name at) shape) ]
           else [])
         parts)
  in
  let ways homes ~margin =
    List.concat
      (List.mapi
         (fun at ({ home; road; _ } as part) ->
           match road with
           | Wrapped when List.exists (equal_home home) homes ->
               let indent = String.make margin ' ' in
               [ Printf.sprintf "%sway%d : Int -> Int -> Int\n%sway%d key =\n%s    %s key" indent at indent at indent (made part at) ]
           | Wrapped | Straight_to | Renamed | Wrapped_inside -> [])
         parts)
  in
  let local = makers Inside ~margin:8 @ ways [ Inside ] ~margin:8 in
  let result =
    Printf.sprintf "String.join \",\" (List.map String.fromInt [ %s ])" (String.concat ", " (List.mapi answer parts))
  in
  let body =
    if List.is_empty local then "    " ^ result
    else Printf.sprintf "    let\n%s\n    in\n    %s" (String.concat "\n\n" local) result
  in
  let through =
    "through : (Int -> Int) -> Int -> Int\nthrough f times =\n    if times <= 0 then\n        0\n\n    else\n        f times + through f (times - 1)"
  in
  [
    ("Other.elm", "module Other exposing (..)\n\n\n" ^ String.concat "\n\n\n" ("unused : Int\nunused =\n    0" :: makers Elsewhere ~margin:0));
    ( "Answers.elm",
      String.concat "\n\n\n"
        ("module Answers exposing (answers)\n\nimport Other"
         :: through
         :: (makers Here ~margin:0 @ ways [ Here; Elsewhere ] ~margin:0 @ List.filter_map Fun.id (List.mapi top parts))
        @ [ "answers : Int -> String\nanswers model =\n" ^ body ])
      ^ "\n" );
  ]

let rounds = 3

let preparations { use; _ } =
  match use with
  | Held_at_top _ | In_record _ -> 1
  | Mapped _ | Held_in_let _ | Composed _ | Passed_on _ | Chosen _ -> rounds
  | In_list _ -> 2 * rounds
  | Whole times -> times * rounds

let answer { key; use; _ } =
  let sum times = (3 * key * times) + (times * (times + 1) / 2) in
  match use with
  | Mapped times | Held_at_top times | Held_in_let times | In_record times | Passed_on times | Chosen times | Whole times -> sum times
  | Composed times -> sum times + times
  | In_list times -> 2 * sum times

let suite =
  let law name by =
    Test.make ~name ~count:(Sample.setting "DARTEA_SHARE_LAWS" ~default:40)
      ~print:(fun parts -> String.concat "\n\n" (List.map snd (sources parts)))
      (Gen.list_size (Gen.int_range 1 6) gen_part)
      (fun parts ->
        match (by (sources parts) : Dartea_test_elm_laws.verdict) with
        | Refused report -> Test.fail_reportf "refused:\n%s" report
        | Set_apart -> Test.fail_report "the compiler broke"
        | Printed text ->
            let made, answers = List.partition (String.starts_with ~prefix:"made: ") (String.split_on_char '\n' text) in
            let wanted = List.fold_left (fun sum part -> sum + preparations part) 0 parts in
            if List.compare_length_with made wanted <> 0 then
              Test.fail_reportf "prepared %d times, not %d" (List.length made) wanted
            else
              Dartea_test_elm_laws.prints
                (String.concat "," (List.map (fun part -> string_of_int (answer part)) parts))
                (Printed (String.concat "\n" answers)))
  in
  Sample.seeded
    (law "what a function prepares before it returns a function is prepared once" Dartea_test_elm_laws.by_dartea
    :: (Sys.getenv_opt "DARTEA_ELM"
       |> Option.fold ~none:[] ~some:(fun elm ->
              [ law "Elm prepares it as many times" (Dartea_test_elm_laws.by_elm ~elm) ])))
