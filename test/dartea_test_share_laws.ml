open QCheck2

(** How a function that prepares something writes its body. *)
type shape = Straight | Under_if | Under_case | With_plain_let | With_two_more [@@deriving enumerate]

type home = Here | Elsewhere | Inside [@@deriving enumerate, equal]

(** What stands between the function and its use. *)
type road = Straight_to | Renamed | Wrapped | Wrapped_inside [@@deriving enumerate]

(** How the prepared function is used. *)
type use =
  | Mapped
  | Held_at_top
  | Held_in_let
  | In_record
  | Composed
  | Passed_on
  | Chosen
  | In_list
  | Whole  (** Both arguments at once, every time. *)
[@@deriving enumerate]

type part = { shape : shape; home : home; road : road; key : int; use : use; times : int }

let gen_part =
  let whole shape (home, road) (key, times) use =
    let home = match (home, use) with Inside, (Held_at_top | In_record) -> Here | _ -> home in
    { shape; home; road; key; use; times }
  in
  Gen.map4 whole (Gen.oneof_list all_of_shape)
    (Gen.pair (Gen.oneof_list all_of_home) (Gen.oneof_list all_of_road))
    (Gen.pair (Gen.int_range 0 9) (Gen.int_range 0 5))
    (Gen.oneof_list all_of_use)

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
  String.concat "\n" (Sample.indented margin ((name ^ " key =") :: Sample.indented 4 body))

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
  let answer at ({ use; times; _ } as part) =
    let made = called at part in
    match use with
    | Mapped -> Printf.sprintf "List.sum (List.map (%s) %s)" made (numbers times)
    | Held_at_top -> Printf.sprintf "List.sum (List.map top%d %s)" at (numbers times)
    | Held_in_let ->
        Printf.sprintf "(let held = %s in List.foldl (\\item sum -> sum + held item) 0 %s)" made (numbers times)
    | In_record -> Printf.sprintf "List.sum (List.map top%d.make %s)" at (numbers times)
    | Composed -> Printf.sprintf "List.sum (List.map (%s >> (+) 1) %s)" made (numbers times)
    | Passed_on -> Printf.sprintf "through (%s) %d" made times
    | Chosen -> Printf.sprintf "List.sum (List.map (if model > 5 then identity else %s) %s)" made (numbers times)
    | In_list -> Printf.sprintf "List.sum (List.concatMap (\\f -> List.map f %s) [ %s, %s ])" (numbers times) made made
    | Whole -> Printf.sprintf "List.sum (List.map (\\item -> %s item) %s)" made (numbers times)
  in
  let top at ({ use; _ } as part) =
    match use with
    | Held_at_top -> Some (Printf.sprintf "top%d : Int -> Int\ntop%d =\n    %s" at at (called at part))
    | In_record -> Some (Printf.sprintf "top%d : { make : Int -> Int }\ntop%d =\n    { make = %s }" at at (called at part))
    | Mapped | Held_in_let | Composed | Passed_on | Chosen | In_list | Whole -> None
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

let preparations { use; times; _ } =
  match use with
  | Held_at_top | In_record -> 1
  | Mapped | Held_in_let | Composed | Passed_on | Chosen -> rounds
  | In_list -> 2 * rounds
  | Whole -> times * rounds

let answer { key; use; times; _ } =
  let sum = (3 * key * times) + (times * (times + 1) / 2) in
  match use with
  | Mapped | Held_at_top | Held_in_let | In_record | Passed_on | Chosen | Whole -> sum
  | Composed -> sum + times
  | In_list -> 2 * sum

let suite =
  let law name by =
    Test.make ~name ~count:(Sample.setting "DARTEA_SHARE_LAWS" ~default:40)
      ~print:(fun parts -> Dartea_test_elm_laws.shown (sources parts))
      (Gen.list_size (Gen.int_range 1 6) gen_part)
      (fun parts ->
        match (by (sources parts) : Dartea_test_elm_laws.verdict) with
        | (Refused _ | Set_apart) as failure -> Dartea_test_elm_laws.prints "" failure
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
    :: Dartea_test_elm_laws.in_elm (fun by -> [ law "Elm prepares it as many times" by ]))
