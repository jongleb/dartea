open QCheck2

(** Where the program computes something. *)
type place = At_top | In_let | In_branch | In_function [@@deriving enumerate]

type value = Constant of int | One_more_than of int  (** The field of the record that is updated. *)
type update = { base : int; writes : (int * value) list; place : place }

(** A record with so many fields, and the records made from it. *)
type family = { width : int; updates : update list }

type arm = { constructor : int; answer : int }

type program = { arities : int list; arms : arm list; matched : place; families : family list }

let gen_some_of count =
  Gen.map2 (fun size order -> List.take size order) (Gen.int_range 1 count) (Gen.shuffle_list (List.init count Fun.id))

let gen_program =
  let place = Gen.oneof_list all_of_place in
  let updated width base =
    let value =
      Gen.oneof
        [ Gen.map (fun number -> Constant number) (Gen.int_bound 99); Gen.map (fun at -> One_more_than at) (Gen.int_bound (width - 1)) ]
    in
    let write at = Gen.map (fun value -> (at, value)) value in
    let writes = Gen.bind (gen_some_of width) (fun fields -> Gen.flatten_list (List.map write (List.take 3 fields))) in
    Gen.map3 (fun base writes place -> { base; writes; place }) (Gen.int_bound base) writes place
  in
  let family =
    Gen.bind (Gen.int_range 2 20) @@ fun width ->
    Gen.bind (Gen.int_range 1 4) @@ fun count ->
    Gen.map (fun updates -> { width; updates }) (Gen.flatten_list (List.init count (updated width)))
  in
  Gen.bind (Gen.int_range 2 24) @@ fun constructors ->
  let arities =
    Gen.oneof
      [
        Gen.list_size (Gen.return constructors) (Gen.int_bound 2);
        Gen.map (fun only -> List.init constructors (fun at -> if Int.equal at only then 1 else 0)) (Gen.int_bound constructors);
      ]
  in
  let arms =
    Gen.bind (Gen.oneof [ gen_some_of constructors; Gen.shuffle_list (List.init constructors Fun.id) ]) (fun chosen ->
        Gen.flatten_list
          (List.map (fun constructor -> Gen.map (fun answer -> { constructor; answer }) (Gen.int_bound 9)) chosen))
  in
  Gen.map4
    (fun arities arms matched families -> { arities; arms; matched; families })
    arities arms place
    (Gen.list_size (Gen.int_range 1 3) family)

let label at =
  match List.nth_opt [ "default"; "class"; "new"; "value" ] at with
  | Some word -> word
  | None -> Printf.sprintf "f%d" at

let payload arity = List.init arity succ

let source { arities; arms; matched; families } =
  let lines indent items = String.concat ("\n" ^ String.make indent ' ') items in
  let placed ~head ~otherwise place body =
    match place with
    | At_top -> Printf.sprintf "%s =\n    %s" head (lines 4 body)
    | In_let -> Printf.sprintf "%s =\n    let\n        made =\n            %s\n    in\n    made" head (lines 12 body)
    | In_branch ->
        Printf.sprintf "%s =\n    if List.isEmpty [ 0 ] then\n        %s\n\n    else\n        %s" head otherwise (lines 8 body)
    | In_function ->
        Printf.sprintf "%s =\n    let\n        make _ =\n            %s\n    in\n    make ()" head (lines 12 body)
  in
  let arm { constructor; answer } =
    let held = List.map (Printf.sprintf "a%d") (payload (List.nth arities constructor)) in
    [
      Printf.sprintf "    %s ->" (String.concat " " (Printf.sprintf "K%d" constructor :: held));
      Printf.sprintf "        String.concat [ %s ]"
        (String.concat ", " (Printf.sprintf "\"%d\"" answer :: List.map (Printf.sprintf "String.fromInt %s") held));
    ]
  in
  let rest = if List.compare_lengths arms arities = 0 then [] else [ "    _ ->"; "        \"other\"" ] in
  let word =
    placed ~head:"word kind" ~otherwise:"\"empty\"" matched
      (("case kind of" :: List.concat_map arm arms) @ rest)
  in
  let record family at = Printf.sprintf "record%d_%d" family at in
  let declared family { width; updates } =
    let updated at { base; writes; place } =
      let write (field, value) =
        let value =
          match value with
          | Constant number -> string_of_int number
          | One_more_than read -> Printf.sprintf "%s.%s + 1" (record family base) (label read)
        in
        Printf.sprintf "%s = %s" (label field) value
      in
      placed ~head:(record family (at + 1)) ~otherwise:(record family 0) place
        [ Printf.sprintf "{ %s | %s }" (record family base) (String.concat ", " (List.map write writes)) ]
    in
    let first = String.concat ", " (List.init width (fun at -> Printf.sprintf "%s = %d" (label at) at)) in
    let read = String.concat ", " (List.init width (fun at -> "record." ^ label at)) in
    (Printf.sprintf "%s =\n    { %s }" (record family 0) first :: List.mapi updated updates)
    @ [ Printf.sprintf "told%d record =\n    String.join \",\" (List.map String.fromInt [ %s ])" family read ]
  in
  let told family { updates; _ } =
    Printf.sprintf "List.map told%d [ %s ]" family
      (String.concat ", " (List.init (List.length updates + 1) (record family)))
  in
  let constructor at arity = String.concat " " (Printf.sprintf "K%d" at :: List.map (Fun.const "Int") (payload arity)) in
  let made at arity = String.concat " " (Printf.sprintf "K%d" at :: List.map string_of_int (payload arity)) in
  String.concat "\n\n\n"
    ([
       "module Answers exposing (answers)";
       "type Kind\n    = " ^ String.concat "\n    | " (List.mapi constructor arities);
       word;
     ]
    @ List.concat (List.mapi declared families)
    @ [
        Printf.sprintf "answers : Int -> String\nanswers _ =\n    String.join \"|\" (List.concat [ %s ])\n"
          (String.concat ", "
             (Printf.sprintf "List.map word [ %s ]" (String.concat ", " (List.mapi made arities)) :: List.mapi told families));
      ])

let wanted { arities; arms; families; _ } =
  let word at arity =
    List.find_opt (fun arm -> Int.equal arm.constructor at) arms
    |> Option.fold ~none:"other" ~some:(fun arm -> String.concat "" (List.map string_of_int (arm.answer :: payload arity)))
  in
  let update records { base; writes; _ } =
    let old = List.nth records base in
    let written = function Constant number -> number | One_more_than read -> List.nth old read + 1 in
    let field at held = Option.fold ~none:held ~some:written (List.assoc_opt at writes) in
    records @ [ List.mapi field old ]
  in
  let told { width; updates } =
    List.map
      (fun record -> String.concat "," (List.map string_of_int record))
      (List.fold_left update [ List.init width Fun.id ] updates)
  in
  String.concat "|" (List.mapi word arities @ List.concat_map told families)

let law_answers ~name by =
  Test.make ~name ~count:(Sample.setting "DARTEA_WIDE_LAWS" ~default:40) ~print:source gen_program (fun program ->
      Dartea_test_elm_laws.prints (wanted program) (by [ ("Answers.elm", source program) ]))

let suite =
  Sample.seeded
    (law_answers ~name:"a wide record and a wide type mean the same as narrow ones" Dartea_test_elm_laws.by_dartea
    :: Dartea_test_elm_laws.in_elm (fun by -> [ law_answers ~name:"Elm answers as the wide model does" by ]))
