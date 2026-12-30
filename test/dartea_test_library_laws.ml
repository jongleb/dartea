open QCheck2
module Numbers = Map.Make (Int)

type 'a step = { elm : string; model : 'a -> 'a }

type question = { asked : string; answer : string }

let elm_int number = if number < 0 then Printf.sprintf "(%d)" number else string_of_int number
let elm_ints numbers = Printf.sprintf "[ %s ]" (String.concat ", " (List.map string_of_int numbers))
let shown_ints numbers = String.concat "," (List.map string_of_int numbers)

let gen_value = Gen.int_range (-9) 9
let gen_place = Gen.oneof [ Gen.int_range (-4) 12; Gen.int_range (-40) 1100 ]
let gen_few = Gen.list_size (Gen.int_range 0 8) gen_value

let gen_start =
  Gen.oneof_weighted
    [
      (4, Gen.map (fun numbers -> (elm_ints numbers, numbers)) gen_few);
      ( 1,
        Gen.map
          (fun size -> (Printf.sprintf "(List.range 1 %d)" size, List.init size succ))
          (Gen.oneof [ Gen.int_range 0 70; Gen.int_range 1000 1100 ]) );
    ]

let bounds ~size low high =
  let place at = max 0 (min size (if at < 0 then size + at else at)) in
  (place low, max 0 (place high - place low))

let gen_pipeline ~start ~ask ~answer steps =
  Gen.map2
    (fun (written, value) steps ->
      {
        asked = ask (String.concat " |> " (written :: List.map (fun { elm; model = _ } -> elm) steps));
        answer = answer (List.fold_left (fun value { elm = _; model } -> model value) value steps);
      })
    start
    (Gen.list_size (Gen.int_range 0 7) (Gen.oneof steps))

let on gen elm model = Gen.map (fun input -> { elm = elm input; model = model input }) gen
let plain elm model = Gen.return { elm; model }

let gen_list =
  gen_pipeline ~start:gen_start ~ask:(Printf.sprintf "%s |> shownInts") ~answer:shown_ints
    [
      on gen_value
        (fun number -> Printf.sprintf "List.map (\\n -> n + %s)" (elm_int number))
        (fun number -> List.map (( + ) number));
      on (Gen.int_range 1 4)
        (Printf.sprintf "List.filter (\\n -> modBy %d n == 0)")
        (fun number -> List.filter (fun value -> value mod number = 0));
      on (Gen.int_range 1 4)
        (Printf.sprintf "List.filterMap (\\n -> if remainderBy %d n == 0 then Just (n - 1) else Nothing)")
        (fun number -> List.filter_map (fun value -> if value mod number = 0 then Some (value - 1) else None));
      plain "List.reverse" List.rev;
      plain "List.sort" (List.sort Int.compare);
      plain "List.sortBy (\\n -> modBy 3 n)"
        (List.stable_sort (fun one other ->
             Int.compare (((one mod 3) + 3) mod 3) (((other mod 3) + 3) mod 3)));
      plain "List.sortWith (\\a b -> compare b a)" (List.stable_sort (fun one other -> Int.compare other one));
      on gen_place
        (fun number -> "List.take " ^ elm_int number)
        (fun number -> List.filteri (fun at _ -> at < number));
      on gen_place
        (fun number -> "List.drop " ^ elm_int number)
        (fun number -> List.filteri (fun at _ -> at >= number));
      on gen_few (fun more -> Printf.sprintf "List.append %s" (elm_ints more)) (fun more numbers -> more @ numbers);
      on gen_value (fun number -> "(::) " ^ elm_int number) List.cons;
      on gen_value
        (fun number -> "List.intersperse " ^ elm_int number)
        (fun number numbers ->
          match numbers with
          | [] -> []
          | first :: rest -> first :: List.concat_map (fun value -> [ number; value ]) rest);
      plain "List.indexedMap (\\at n -> at - n)" (List.mapi (fun at value -> at - value));
      plain "List.take 40 |> List.concatMap (\\n -> [ n, n + 1 ])" (fun numbers ->
          List.concat_map (fun value -> [ value; value + 1 ]) (List.filteri (fun at _ -> at < 40) numbers));
      plain "List.foldl (::) []" List.rev;
      plain "List.foldr (::) []" Fun.id;
      plain "List.partition (\\n -> n > 2) |> (\\( yes, no ) -> yes ++ no)" (fun numbers ->
          let yes, no = List.partition (fun value -> value > 2) numbers in
          yes @ no);
      plain "(\\ns -> List.map2 (-) ns (List.drop 1 ns))" (fun numbers ->
          List.filteri (fun at _ -> at + 1 < List.length numbers) numbers
          |> List.mapi (fun at value -> value - List.nth numbers (at + 1)));
      plain "(\\ns -> [ List.sum ns, List.length ns, Maybe.withDefault 0 (List.maximum ns), Maybe.withDefault 0 (List.minimum ns) ])"
        (fun numbers ->
          let extreme pick = match numbers with [] -> 0 | first :: rest -> List.fold_left pick first rest in
          [ List.fold_left ( + ) 0 numbers; List.length numbers; extreme max; extreme min ]);
    ]

let gen_sort =
  let gen_number =
    let gen_quarter =
      Gen.map
        (fun quarters ->
          let value = float_of_int quarters /. 4. in
          (Printf.sprintf "(%g)" value, value))
        (Gen.int_range (-400) 400)
    in
    Gen.oneof_weighted
      [
        (12, gen_quarter);
        (1, Gen.oneof_list [ ("(negate 0)", -0.); ("0", 0.); ("(1 / 0)", infinity); ("(-1 / 0)", neg_infinity) ]);
      ]
  in
  let gen_numbers number = Gen.list_size (Gen.oneof [ Gen.int_range 0 20; Gen.int_range 15 90 ]) number in
  let written numbers = Printf.sprintf "[ %s ]" (String.concat ", " numbers) in
  let shown value =
    let sign = if Float.sign_bit value then "-" else "+" in
    sign ^ if Float.is_finite value then Printf.sprintf "%g" (Float.abs value) else "Infinity"
  in
  let seen =
    "(List.map (\\n -> (if 1 / n < 0 || n < 0 then \"-\" else \"+\") ++ String.fromFloat (abs n)) >> String.join \",\")"
  in
  Gen.oneof
    [
      Gen.map
        (fun numbers ->
          {
            asked = Printf.sprintf "List.sort %s |> %s" (written (List.map fst numbers)) seen;
            answer =
              List.map snd numbers
              |> List.stable_sort (fun one other -> if one < other then -1 else if one > other then 1 else 0)
              |> List.map shown |> String.concat ",";
          })
        (gen_numbers gen_number);
      Gen.map
        (fun numbers ->
          {
            asked =
              Printf.sprintf
                "(\\ns -> if %s (List.sort ns) == %s (List.sortBy (\\n -> n * 1) ns) then \"same\" else \"other\") %s"
                seen seen (written numbers);
            answer = "same";
          })
        (gen_numbers (Gen.oneof_weighted [ (12, Gen.map fst gen_number); (1, Gen.return "(0 / 0)") ]));
      Gen.map
        (fun words ->
          {
            asked = Printf.sprintf "List.sort [ %s ] |> String.join \",\"" (String.concat ", " (List.map (Printf.sprintf "%S") words));
            answer = String.concat "," (List.sort String.compare words);
          })
        (gen_numbers (Gen.string_size ~gen:(Gen.char_range 'a' 'e') (Gen.int_range 0 4)));
    ]

let gen_array =
  gen_pipeline
    ~start:(Gen.map (fun (written, value) -> (Printf.sprintf "Array.fromList %s" written, value)) gen_start)
    ~ask:(Printf.sprintf "%s |> (\\a -> String.fromInt (Array.length a) ++ \":\" ++ shownInts (Array.toList a))")
    ~answer:(fun numbers -> Printf.sprintf "%d:%s" (List.length numbers) (shown_ints numbers))
    [
      on gen_value (fun number -> "Array.push " ^ elm_int number) (fun number numbers -> numbers @ [ number ]);
      on (Gen.pair gen_place gen_value)
        (fun (at, number) -> Printf.sprintf "Array.set %s %s" (elm_int at) (elm_int number))
        (fun (place, number) -> List.mapi (fun at value -> if at = place then number else value));
      on (Gen.pair gen_place gen_place)
        (fun (low, high) -> Printf.sprintf "Array.slice %s %s" (elm_int low) (elm_int high))
        (fun (low, high) numbers ->
          let from, count = bounds ~size:(List.length numbers) low high in
          List.filteri (fun at _ -> at >= from && at < from + count) numbers);
      on gen_start
        (fun (written, _) -> Printf.sprintf "(\\a -> Array.append a (Array.fromList %s))" written)
        (fun (_, more) numbers -> numbers @ more);
      plain "Array.map (\\n -> n * 2)" (List.map (( * ) 2));
      plain "Array.indexedMap (\\at n -> at + n)" (List.mapi ( + ));
      plain "Array.filter (\\n -> modBy 2 n == 0)" (List.filter (fun value -> value mod 2 = 0));
      on gen_place
        (fun at -> Printf.sprintf "(\\a -> Array.push (Maybe.withDefault 77 (Array.get %s a)) a)" (elm_int at))
        (fun place numbers ->
          numbers
          @ [ (if place < 0 then 77 else Option.value ~default:77 (List.nth_opt numbers place)) ]);
      on gen_place
        (fun size -> Printf.sprintf "(\\a -> Array.append (Array.initialize %s (\\n -> n * n)) a)" (elm_int size))
        (fun size numbers -> List.init (max 0 size) (fun at -> at * at) @ numbers);
    ]

let gen_pairs = Gen.list_size (Gen.oneof [ Gen.int_range 0 8; Gen.int_range 0 60 ]) (Gen.pair (Gen.int_range (-20) 40) gen_value)
let gen_key = Gen.int_range (-20) 40

let elm_dict pairs =
  Printf.sprintf "(Dict.fromList [ %s ])"
    (String.concat ", " (List.map (fun (key, value) -> Printf.sprintf "( %d, %d )" key value) pairs))

let dict pairs = List.fold_left (fun found (key, value) -> Numbers.add key value found) Numbers.empty pairs
let other_dict elm model = on gen_pairs (fun pairs -> Printf.sprintf elm (elm_dict pairs)) (fun pairs -> model (dict pairs))

let gen_dict =
  gen_pipeline
    ~start:(Gen.map (fun pairs -> (elm_dict pairs, dict pairs)) gen_pairs)
    ~ask:
      (Printf.sprintf
         "%s |> (\\d -> String.fromInt (Dict.size d) ++ \":\" ++ shownInts (Dict.keys d) ++ \":\" ++ shownInts (Dict.values d) ++ \":\" ++ shownInts (Dict.foldr (\\k _ ks -> k :: ks) [] d))")
    ~answer:(fun found ->
      let keys = List.map fst (Numbers.bindings found) in
      Printf.sprintf "%d:%s:%s:%s" (List.length keys) (shown_ints keys)
        (shown_ints (List.map snd (Numbers.bindings found)))
        (shown_ints keys))
    [
      on (Gen.pair gen_key gen_value)
        (fun (key, value) -> Printf.sprintf "Dict.insert %s %s" (elm_int key) (elm_int value))
        (fun (key, value) -> Numbers.add key value);
      on gen_key (fun key -> "Dict.remove " ^ elm_int key) Numbers.remove;
      on
        (Gen.list_size (Gen.int_range 0 40) gen_key)
        (fun keys -> Printf.sprintf "(\\d -> List.foldl Dict.remove d %s)" (elm_ints keys))
        (fun keys found -> List.fold_left (fun found key -> Numbers.remove key found) found keys);
      on gen_key
        (fun key -> Printf.sprintf "Dict.update %s (Maybe.map (\\n -> n + 1))" (elm_int key))
        (fun key -> Numbers.update key (Option.map succ));
      on gen_key
        (fun key -> Printf.sprintf "Dict.update %s (\\_ -> Nothing)" (elm_int key))
        (fun key -> Numbers.update key (fun _ -> None));
      on gen_key
        (fun key -> Printf.sprintf "Dict.update %s (\\_ -> Just 5)" (elm_int key))
        (fun key -> Numbers.update key (fun _ -> Some 5));
      on gen_key
        (fun key -> Printf.sprintf "Dict.filter (\\k v -> k + v > %s)" (elm_int key))
        (fun least -> Numbers.filter (fun key value -> key + value > least));
      plain "Dict.map (\\k v -> k - v)" (Numbers.mapi ( - ));
      other_dict "Dict.union %s" (Numbers.union (fun _ first _ -> Some first));
      other_dict "(\\d -> Dict.intersect d %s)" (fun other -> Numbers.filter (fun key _ -> Numbers.mem key other));
      other_dict "(\\d -> Dict.diff d %s)" (fun other ->
          Numbers.filter (fun key _ -> not (Numbers.mem key other)));
      on gen_key
        (fun key ->
          Printf.sprintf "(\\d -> if Dict.member %s d then Dict.insert 99 (Maybe.withDefault 0 (Dict.get %s d)) d else d)"
            (elm_int key) (elm_int key))
        (fun key found ->
          Option.fold ~none:found ~some:(fun value -> Numbers.add 99 value found) (Numbers.find_opt key found));
      plain "(\\d -> if d == Dict.fromList (List.reverse (Dict.toList d)) then d else Dict.empty)" Fun.id;
    ]

let gen_set =
  let set numbers = List.sort_uniq Int.compare numbers in
  let other name model =
    on gen_few
      (fun more -> Printf.sprintf "(\\s -> Set.%s s (Set.fromList %s))" name (elm_ints more))
      (fun more numbers -> model numbers more)
  in
  gen_pipeline
    ~start:(Gen.map (fun numbers -> (Printf.sprintf "Set.fromList %s" (elm_ints numbers), set numbers)) gen_few)
    ~ask:(Printf.sprintf "%s |> Set.toList |> shownInts")
    ~answer:shown_ints
    [
      on gen_value (fun number -> "Set.insert " ^ elm_int number) (fun number numbers -> set (number :: numbers));
      on gen_value (fun number -> "Set.remove " ^ elm_int number) (fun number -> List.filter (fun value -> value <> number));
      other "union" (fun numbers more -> set (numbers @ more));
      other "intersect" (fun numbers more -> List.filter (fun value -> List.mem value more) numbers);
      other "diff" (fun numbers more -> List.filter (fun value -> not (List.mem value more)) numbers);
      plain "Set.map (\\n -> n // 2)" (fun numbers -> set (List.map (fun value -> value / 2) numbers));
      plain "Set.filter (\\n -> n > 0)" (List.filter (fun value -> value > 0));
    ]

type letter = Letter of { written : string; upper : string; lower : string; blank : blank }
and blank = Visible | Space | Line_end

let letters =
  let visible lower upper = [ Letter { written = lower; upper; lower; blank = Visible }; Letter { written = upper; upper; lower; blank = Visible } ] in
  let same written blank = Letter { written; upper = written; lower = written; blank } in
  visible "a" "A" @ visible "b" "B" @ visible "é" "É"
  @ [ same " " Space; same "\n" Line_end; same "-" Visible; same "\"" Visible; same "\\" Visible; same "$" Visible ]

let written word = String.concat "" (List.map (fun (Letter { written; _ }) -> written) word)

let elm_word word =
  let escaped (Letter { written; _ }) =
    match written with "\"" -> "\\\"" | "\\" -> "\\\\" | "\n" -> "\\n" | _ -> written
  in
  "\"" ^ String.concat "" (List.map escaped word) ^ "\""

let gen_text ~least = Gen.list_size (Gen.int_range least 9) (Gen.oneof_list letters)

let rec split_on before word =
  let size = List.length before in
  let rec go piece word =
    match word with
    | [] -> [ List.rev piece ]
    | _ when List.filteri (fun at _ -> at < size) word = before ->
        List.rev piece :: split_on before (List.filteri (fun at _ -> at >= size) word)
    | first :: rest -> go (first :: piece) rest
  in
  go [] word

let gen_string =
  let is_blank (Letter { blank; _ }) = blank <> Visible in
  let rec trimmed word = match word with first :: rest when is_blank first -> trimmed rest | _ -> word in
  let trimmed_end word = List.rev (trimmed (List.rev word)) in
  let sub low high word =
    let from, count = bounds ~size:(List.length word) low high in
    List.filteri (fun at _ -> at >= from && at < from + count) word
  in
  let dash = List.find (fun (Letter { written; _ }) -> String.equal written "-") letters in
  let joined pieces = List.concat (List.mapi (fun at piece -> if at = 0 then piece else dash :: piece) pieces) in
  let gen_near = Gen.int_range (-6) 12 in
  let placed name model = on gen_near (fun size -> Printf.sprintf "String.%s %s" name (elm_int size)) model in
  let missing size word = List.init (max 0 (size - List.length word)) (fun _ -> dash) in
  gen_pipeline
    ~start:(Gen.map (fun word -> (elm_word word, word)) (gen_text ~least:0))
    ~ask:(Printf.sprintf "%s |> (\\s -> String.fromInt (String.length s) ++ \":\" ++ s)")
    ~answer:(fun word -> Printf.sprintf "%d:%s" (List.length word) (written word))
    [
      plain "String.reverse" List.rev;
      plain "String.toUpper"
        (List.map (fun (Letter letter) -> Letter { letter with written = letter.upper }));
      plain "String.toLower"
        (List.map (fun (Letter letter) -> Letter { letter with written = letter.lower }));
      plain "String.trim" (fun word -> trimmed_end (trimmed word));
      plain "String.trimLeft" trimmed;
      plain "String.trimRight" trimmed_end;
      placed "left" (fun size -> sub 0 (max 0 size));
      placed "right" (fun size word -> if size < 1 then [] else sub (-size) (List.length word) word);
      placed "dropLeft" (fun size word -> if size < 1 then word else sub size (List.length word) word);
      placed "dropRight" (fun size word -> if size < 1 then word else sub 0 (-size) word);
      on (Gen.pair gen_near gen_near)
        (fun (low, high) -> Printf.sprintf "String.slice %s %s" (elm_int low) (elm_int high))
        (fun (low, high) -> sub low high);
      on gen_near
        (fun size -> Printf.sprintf "String.padLeft %s '-'" (elm_int size))
        (fun size word -> missing size word @ word);
      on gen_near
        (fun size -> Printf.sprintf "String.padRight %s '-'" (elm_int size))
        (fun size word -> word @ missing size word);
      on (gen_text ~least:0)
        (fun more -> Printf.sprintf "String.append %s" (elm_word more))
        (fun more word -> more @ word);
      on (Gen.pair (Gen.list_size (Gen.int_range 1 2) (Gen.oneof_list letters)) (gen_text ~least:0))
        (fun (before, after) -> Printf.sprintf "String.left 60 |> String.replace %s %s" (elm_word before) (elm_word after))
        (fun (before, after) word ->
          split_on before (sub 0 60 word)
          |> List.mapi (fun at piece -> if at = 0 then piece else after @ piece)
          |> List.concat);
      plain "String.lines |> String.join \"-\"" (fun word ->
          joined
            (List.fold_right
               (fun (Letter { blank; _ } as letter) pieces ->
                 match (blank, pieces) with
                 | Line_end, _ -> [] :: pieces
                 | (Visible | Space), piece :: rest -> (letter :: piece) :: rest
                 | (Visible | Space), [] -> [ [ letter ] ])
               word [ [] ]));
      plain "String.words |> String.join \"-\"" (fun word ->
          joined
            (List.fold_right
               (fun letter pieces ->
                 match pieces with
                 | [] :: _ when is_blank letter -> pieces
                 | _ when is_blank letter -> [] :: pieces
                 | piece :: rest -> (letter :: piece) :: rest
                 | [] -> [ [ letter ] ])
               (trimmed_end (trimmed word)) [ [] ]));
      plain "String.toList |> List.filter (\\c -> c /= 'a') |> String.fromList"
        (List.filter (fun (Letter { written; _ }) -> not (String.equal written "a")));
      plain "String.foldl String.cons \"\"" List.rev;
      plain "String.foldr String.cons \"\"" Fun.id;
      plain "(\\s -> case String.uncons s of\n        Just ( c, rest ) -> rest ++ String.fromChar c\n        Nothing -> \"\")"
        (fun word -> match word with first :: rest -> rest @ [ first ] | [] -> []);
    ]

let program ~imports questions =
  Printf.sprintf
    {|module Main exposing (..)

%s


shownInts : List Int -> String
shownInts numbers =
    String.join "," (List.map String.fromInt numbers)


%s|}
    (String.concat "\n" (List.map (( ^ ) "import ") imports))
    (String.concat "\n\n"
       (List.mapi
          (fun index { asked; _ } -> Printf.sprintf "v%d : String\nv%d =\n    %s\n" index index asked)
          questions))

let law ~imports name gen =
  Test.make ~name:(name ^ " agrees with its plain model under any chain of calls") ~count:25
    ~print:(program ~imports)
    (Gen.list_size (Gen.int_range 1 25) gen)
    (fun questions ->
      let wanted = String.concat "\n" (List.map (fun { answer; _ } -> answer) questions) in
      let expr =
        Printf.sprintf "(process.stdout.write([%s].join(\"\\n\")), 0)"
          (String.concat ", " (List.mapi (fun index _ -> Printf.sprintf "Main.v%d" index) questions))
      in
      let actual =
        Node_runner.evaluate
          ~compiled:(Node_runner.output_of (Dartea.Compiler.compile_source (program ~imports questions)))
          ~expr
      in
      if String.equal (String.trim (wanted ^ "0")) actual then true
      else Test.fail_reportf "expected:\n%s\nbut got:\n%s" (wanted ^ "0") actual)

let suite =
  QCheck_ounit.to_ounit2_test_list
    [ law ~imports:[] "List" gen_list; law ~imports:[] "List.sort" gen_sort; law ~imports:[ "Array" ] "Array" gen_array; law ~imports:[ "Dict" ] "Dict" gen_dict; law ~imports:[ "Set" ] "Set" gen_set; law ~imports:[] "String" gen_string ]
