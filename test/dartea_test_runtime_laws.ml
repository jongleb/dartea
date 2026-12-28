open QCheck2

type job =
  | Succeed of int
  | Fail of int
  | Map of int * job
  | Map_error of int * job
  | Then of job * job * job
  | Rescue of job * job * job
  | Both of job * job
  | Sequence of job list

let gen_job =
  Gen.sized_size (Gen.int_range 0 14)
  @@ Gen.fix (fun self size ->
         let leaf =
           Gen.oneof_weighted
             [
               (3, Gen.map (fun number -> Succeed number) (Gen.int_range 0 9));
               (1, Gen.map (fun number -> Fail number) (Gen.int_range 0 9));
             ]
         in
         let third = self (size / 3) in
         if size <= 0 then leaf
         else
           Gen.oneof
             [
               leaf;
               Gen.map2 (fun number job -> Map (number, job)) (Gen.int_range 0 9) (self (size - 1));
               Gen.map2 (fun number job -> Map_error (number, job)) (Gen.int_range 0 9) (self (size - 1));
               Gen.map3 (fun job even odd -> Then (job, even, odd)) third third third;
               Gen.map3 (fun job even odd -> Rescue (job, even, odd)) third third third;
               Gen.map2 (fun one other -> Both (one, other)) (self (size / 2)) (self (size / 2));
               Gen.map (fun jobs -> Sequence jobs) (Gen.list_size (Gen.int_range 0 3) third);
             ])

let law_tasks_agree_with_results =
  let rec elm ~depth job =
    let name = Printf.sprintf "n%d" depth in
    let inside = elm ~depth:(depth + 1) in
    let elm = elm ~depth in
    match job with
    | Succeed number -> Printf.sprintf "(Task.succeed %d)" number
    | Fail number -> Printf.sprintf "(Task.fail %d)" number
    | Map (number, job) -> Printf.sprintf "(Task.map (\\n -> n * 3 + %d) %s)" number (elm job)
    | Map_error (number, job) -> Printf.sprintf "(Task.mapError (\\n -> n * 5 + %d) %s)" number (elm job)
    | Then (job, even, odd) ->
        Printf.sprintf "(Task.andThen (\\%s -> if modBy 2 %s == 0 then %s else %s) %s)" name name (inside even)
          (inside odd) (elm job)
    | Rescue (job, even, odd) ->
        Printf.sprintf "(Task.onError (\\%s -> if modBy 2 %s == 0 then %s else %s) %s)" name name (inside even)
          (inside odd) (elm job)
    | Both (one, other) -> Printf.sprintf "(Task.map2 (\\a b -> a * 7 + b) %s %s)" (elm one) (elm other)
    | Sequence jobs ->
        Printf.sprintf "(Task.map (List.foldl (\\n sum -> sum * 2 + n) 1) (Task.sequence [ %s ]))"
          (String.concat ", " (List.map elm jobs))
  in
  let rec meant job =
    match job with
    | Succeed number -> Ok number
    | Fail number -> Error number
    | Map (number, job) -> Result.map (fun n -> (n * 3) + number) (meant job)
    | Map_error (number, job) -> Result.map_error (fun n -> (n * 5) + number) (meant job)
    | Then (job, even, odd) ->
        Result.bind (meant job) (fun n -> if n mod 2 = 0 then meant even else meant odd)
    | Rescue (job, even, odd) -> begin
        match meant job with
        | Ok number -> Ok number
        | Error number -> if number mod 2 = 0 then meant even else meant odd
      end
    | Both (one, other) ->
        Result.bind (meant one) (fun a -> Result.map (fun b -> (a * 7) + b) (meant other))
    | Sequence jobs ->
        List.fold_left
          (fun sum job -> Result.bind sum (fun sum -> Result.map (fun n -> (sum * 2) + n) (meant job)))
          (Ok 1) jobs
  in
  let program jobs =
    Printf.sprintf
      {|module Main exposing (main)

import Browser
import Dict exposing (Dict)
import Html exposing (Html, div, p, text)
import Task


told : Int -> Result Int Int -> ( Int, String )
told index result =
    case result of
        Ok number ->
            ( index, "ok" ++ String.fromInt number )

        Err number ->
            ( index, "err" ++ String.fromInt number )


main : Program () (Dict Int String) ( Int, String )
main =
    Browser.element
        { init = \_ -> ( Dict.empty, Cmd.batch [ %s ] )
        , view = \model -> div [] [ p [] [ text (String.join "," (Dict.values model)) ] ]
        , update = \( index, word ) model -> ( Dict.insert index (word ++ Maybe.withDefault "" (Dict.get index model)) model, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }
|}
      (String.concat ", "
         (List.mapi (fun index job -> Printf.sprintf "Task.attempt (told %d) %s" index (elm ~depth:0 job)) jobs))
  in
  let stub =
    Sample.dom
    ^ {|const host = await mounted();
for (const _ of [1, 2, 3]) await new Promise((settle) => setTimeout(settle));
console.log(tagged(host, "p").map(shown).join("|"));
|}
  in
  Test.make ~name:"tasks end the way plain results do" ~count:60 ~print:program
    (Gen.list_size (Gen.int_range 1 12) gen_job)
    (fun jobs ->
      let wanted =
        String.concat ","
          (List.map
             (fun job ->
               match meant job with
               | Ok number -> "ok" ^ string_of_int number
               | Error number -> "err" ^ string_of_int number)
             jobs)
      in
      let actual = Dartea_test_delivery.printed_by ~program:(program jobs) ~stub in
      if String.equal wanted actual then true
      else Test.fail_reportf "expected:\n%s\nbut got:\n%s" wanted actual)

let gen_random_question =
  let word number = number land 0xffffffff in
  let next state = word ((state * 1664525) + 1013904223) in
  let peel state =
    let mixed = state lxor (state lsr ((state lsr 28) + 4)) in
    let signed = Int32.to_int (Int32.of_int mixed) in
    let product = Int64.to_int (Int64.of_float (Float.of_int signed *. 277803737.)) in
    word (word (word product lsr 22) lxor word product)
  in
  let seeded seed = next (word (next 0 + seed)) in
  let rec drawn low high state =
    let range = high - low + 1 in
    if range land (range - 1) = 0 then (((range - 1) land peel state) + low, next state)
    else if peel state < word (-range) mod range then drawn low high (next state)
    else ((peel state mod range) + low, next state)
  in
  Gen.map3
    (fun seed (one, other) count : Dartea_test_library_laws.question ->
      let low = Int.min one other and high = Int.max one other in
      let rec several count state =
        if count = 0 then []
        else
          let number, state = drawn low high state in
          number :: several (count - 1) state
      in
      {
        asked =
          Printf.sprintf
            "shownInts (Tuple.first (Random.step (Random.list %d (Random.int (%d) (%d))) (Random.initialSeed (%d))))"
            count one other seed;
        answer = Dartea_test_library_laws.shown_ints (List.rev (several count (seeded seed)));
      })
    (Gen.oneof [ Gen.int_range 0 50; Gen.int_range 0 0x7fffffff ])
    (Gen.oneof
       [
         Gen.pair (Gen.int_range (-50) 50) (Gen.int_range (-50) 50);
         Gen.pair (Gen.int_range (-0x40000000) 0) (Gen.int_range 0 0x3fffffff);
       ])
    (Gen.int_range 0 6)

let gen_number_question =
  let quarter = Gen.map (fun number -> Float.of_int number /. 4.) (Gen.int_range (-4000) 4000) in
  let whole asked answer : Dartea_test_library_laws.question =
    { asked = Printf.sprintf "String.fromInt (%s)" asked; answer = string_of_int answer }
  in
  let small = Gen.int_range (-60) 60 in
  let divisor = Gen.map (fun number -> if number = 0 then 7 else number) (Gen.int_range (-9) 9) in
  let floored number by = number - (by * Float.to_int (Float.floor (Float.of_int number /. Float.of_int by))) in
  Gen.oneof
    [
      Gen.map2
        (fun (name, meaning) number -> whole (Printf.sprintf "%s (%.2f)" name number) (Float.to_int (meaning number)))
        (Gen.oneof_list
           [
             ("round", fun number -> Float.floor (number +. 0.5));
             ("floor", Float.floor);
             ("ceiling", Float.ceil);
             ("truncate", Float.trunc);
           ])
        quarter;
      Gen.map2
        (fun by number -> whole (Printf.sprintf "modBy (%d) (%d)" by number) (floored number by))
        divisor small;
      Gen.map2
        (fun by number -> whole (Printf.sprintf "remainderBy (%d) (%d)" by number) (number mod by))
        divisor small;
      Gen.map2
        (fun number by -> whole (Printf.sprintf "(%d) // (%d)" number by) (number / by))
        small divisor;
      Gen.map3
        (fun low high number ->
          whole
            (Printf.sprintf "clamp (%d) (%d) (%d)" low high number)
            (if number < low then low else if number > high then high else number))
        small small small;
      Gen.map
        (fun number : Dartea_test_library_laws.question ->
          {
            asked = Printf.sprintf "String.fromFloat (abs (%.2f))" number;
            answer = Printf.sprintf "%g" (Float.abs number);
          })
        quarter;
      Gen.map
        (fun number : Dartea_test_library_laws.question ->
          let written = Printf.sprintf "%g" number in
          {
            asked =
              Printf.sprintf
                "Maybe.withDefault \"none\" (Maybe.map String.fromFloat (String.toFloat \"%s\")) ++ Maybe.withDefault \"none\" (Maybe.map String.fromInt (String.toInt \"%s\"))"
                written written;
            answer = written ^ (if Float.is_integer number then written else "none");
          })
        quarter;
      Gen.map
        (fun written : Dartea_test_library_laws.question ->
          let whole = Str.string_match (Str.regexp "^[-+]?[0-9]+$") written 0 in
          let real =
            Str.string_match
              (Str.regexp "^[-+]?\\([0-9]+\\.?[0-9]*\\|\\.[0-9]+\\)\\(e[-+]?[0-9]+\\)?$") written 0
            && not (String.contains written '\n')
          in
          {
            asked =
              Printf.sprintf
                "Maybe.withDefault \"none\" (Maybe.map String.fromInt (String.toInt \"%s\")) ++ \" \" ++ (if String.toFloat \"%s\" == Nothing then \"none\" else \"some\")"
                (String.concat "\\n" (String.split_on_char '\n' written))
                (String.concat "\\n" (String.split_on_char '\n' written));
            answer =
              (if whole && not (String.contains written '\n') then
                 string_of_int
                   (int_of_string
                      (if String.starts_with ~prefix:"+" written then
                         String.sub written 1 (String.length written - 1)
                       else written))
               else "none")
              ^ if real then " some" else " none";
          })
        (Gen.map (String.concat "")
           (Gen.list_size (Gen.int_range 0 4)
              (Gen.oneof_list [ "0"; "1"; "7"; "42"; "-"; "+"; "."; "e"; "x"; " "; "\n"; "0x"; "b" ])));
      Gen.map
        (fun code : Dartea_test_library_laws.question ->
          let letter = Char.chr code in
          let within ranges = List.exists (fun (first, last) -> letter >= first && letter <= last) ranges in
          let upper = within [ ('A', 'Z') ] and lower = within [ ('a', 'z') ] and digit = within [ ('0', '9') ] in
          {
            asked =
              Printf.sprintf
                "String.concat (List.map (\\test -> if test (Char.fromCode %d) then \"T\" else \"F\") [ Char.isUpper, Char.isLower, Char.isAlpha, Char.isAlphaNum, Char.isDigit, Char.isOctDigit, Char.isHexDigit ]) ++ String.fromInt (Char.toCode (Char.toUpper (Char.fromCode %d))) ++ \" \" ++ String.fromInt (Char.toCode (Char.toLower (Char.fromCode %d)))"
                code code code;
            answer =
              String.concat ""
                (List.map
                   (fun holds -> if holds then "T" else "F")
                   [
                     upper; lower; upper || lower; upper || lower || digit; digit; within [ ('0', '7') ];
                     within [ ('0', '9'); ('a', 'f'); ('A', 'F') ];
                   ])
              ^ Printf.sprintf "%d %d"
                  (Char.code (Char.uppercase_ascii letter))
                  (Char.code (Char.lowercase_ascii letter));
          })
        (Gen.int_range 0 127);
    ]

let law_a_page_survives_any_text =
  let gen_text =
    Gen.map (String.concat "")
      (Gen.list_size (Gen.int_range 0 6)
         (Gen.oneof_list
            [ "</script>"; "</SCRIPT "; "<script>"; "<!--"; "-->"; "]]>"; "</"; "script"; ">"; "a"; "&lt;"; "\\"; "\""; "é" ]))
  in
  let program texts =
    Printf.sprintf
      {|module Main exposing (main)

import Browser
import Html exposing (Html, div, p, text)


main : Program () () ()
main =
    Browser.sandbox { init = (), update = \_ model -> model, view = \_ -> div [] [ %s ] }
|}
      (String.concat ", "
         (List.map
            (fun text ->
              let escaped letter =
                match letter with '"' -> "\\\"" | '\\' -> "\\\\" | letter -> String.make 1 letter
              in
              Printf.sprintf "p [] [ text \"%s\" ]"
                (String.concat "" (List.map escaped (List.of_seq (String.to_seq text)))))
            texts))
  in
  let first ~from ~pattern text =
    try Some (Str.search_forward (Str.regexp_case_fold pattern) text from) with Not_found -> None
  in
  Test.make ~name:"an HTML page keeps its script whole whatever text it holds" ~count:40 ~print:program
    (Gen.list_size (Gen.int_range 1 5) gen_text)
    (fun texts ->
      let outcome = Dartea_test_delivery.outcome_of ~entry:(Some "Main") (program texts) in
      List.for_all
        (fun size ->
          let page =
            match
              Dartea_test_delivery.delivered ~size ~delivery:Dartea_test_delivery.page ~output:"index.html" outcome
            with
            | page :: _ -> page.content
            | [] -> Test.fail_report "no page"
          in
          let opening = "<script>" in
          let start =
            Option.fold ~none:0
              ~some:(fun at -> at + String.length opening)
              (first ~from:0 ~pattern:opening page)
          in
          let stop = Option.value ~default:(String.length page) (first ~from:start ~pattern:"</script" page) in
          let script = String.sub page start (stop - start) in
          Option.iter (fun _ -> Test.fail_report "the script opens an HTML comment") (first ~from:0 ~pattern:"<!--" script);
          let folder = Sample.folder () in
          Sample.written ~folder ~path:"main.js" script;
          Sample.written ~folder ~path:"stub.mjs"
            (Sample.dom
           ^ {|const host = make("body");
const node = make("div");
host.append(node);
document.body = host;
document.getElementById = () => node;
await import("./main.js");
await new Promise((settle) => setTimeout(settle));
console.log(tagged(host, "p").map(shown).join("|") + ".");
|});
          let channel =
            Unix.open_process_in (Printf.sprintf "cd %s && node stub.mjs 2>&1" (Filename.quote folder))
          in
          let actual = String.trim (Node_runner.read_all channel) in
          let (_ : Unix.process_status) = Unix.close_process_in channel in
          let wanted = String.concat "|" texts ^ "." in
          if String.equal wanted actual then true
          else Test.fail_reportf "expected:\n%s\nbut got:\n%s" wanted actual)
        [ Dartea.Delivery.Readable; Dartea.Delivery.Minified ])

let suite =
  QCheck_ounit.to_ounit2_test_list
    [
      law_tasks_agree_with_results;
      Dartea_test_library_laws.law ~imports:[ "Random" ] "Random" gen_random_question;
      Dartea_test_library_laws.law ~imports:[] "Basics" gen_number_question;
      law_a_page_survives_any_text;
    ]
