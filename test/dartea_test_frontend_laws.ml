open QCheck2

type side = Left | Right | Neither
type operator = { sign : string; power : int; side : side }

type tree =
  | Atom of string
  | Applied of string * tree
  | Joined of operator * tree * tree

let operator sign power side = { sign; power; side }

type kind = Number | Truth | Word | Row | Step

let rec gen_tree kind size =
  let atom kind =
    Gen.map
      (fun name -> Atom name)
      (Gen.oneof_list
         (match kind with
         | Number -> [ "a"; "b"; "7"; "-a"; "record.x" ]
         | Truth -> [ "p"; "q"; "True" ]
         | Word -> [ "s"; "t"; "\"w\"" ]
         | Row -> [ "xs"; "[]"; "[ a, b ]" ]
         | Step -> [ "inc"; "dec"; "(max a)"; "(\\n -> n)" ]))
  in
  if size <= 0 then atom kind
  else
    let half kind = gen_tree kind (size / 2) in
    let joined signs power side one other =
      Gen.map3
        (fun sign one other -> Joined (operator sign power side, one, other))
        (Gen.oneof_list signs) (half one) (half other)
    in
    let applied name inside = Gen.map (fun tree -> Applied (name, tree)) (half inside) in
    let shared = [ joined [ "<|" ] 0 Right Step Number; joined [ "|>" ] 0 Left Number Step ] in
    Gen.oneof
      (atom kind
      ::
      (match kind with
      | Number ->
          [
            joined [ "+"; "-" ] 6 Left Number Number;
            joined [ "*"; "//" ] 7 Left Number Number;
            joined [ "^" ] 8 Right Number Number;
            applied "inc" Number;
            applied "String.length" Word;
            applied "List.sum" Row;
          ]
          @ shared
      | Truth ->
          [
            joined [ "&&" ] 3 Right Truth Truth;
            joined [ "||" ] 2 Right Truth Truth;
            joined [ "=="; "/="; "<"; ">"; "<="; ">=" ] 4 Neither Number Number;
            joined [ "=="; "/=" ] 4 Neither Truth Truth;
            joined [ "=="; "<" ] 4 Neither Word Word;
            joined [ "==" ] 4 Neither Row Row;
            applied "not" Truth;
          ]
      | Word -> [ joined [ "++" ] 5 Right Word Word; applied "String.fromInt" Number ]
      | Row -> [ joined [ "++" ] 5 Right Row Row; joined [ "::" ] 5 Right Number Row ]
      | Step -> [ joined [ "<<" ] 9 Left Step Step; joined [ ">>" ] 9 Right Step Step ]))

type brackets = Everywhere | Only_where_needed

let rec written brackets tree =
  let bracketed text = "(" ^ text ^ ")" in
  match tree with
  | Atom name -> name
  | Applied (name, inside) ->
      let argument =
        match inside with
        | Atom ("-a" as name) -> bracketed name
        | Atom name -> name
        | Applied _ | Joined _ -> bracketed (written brackets inside)
      in
      name ^ " " ^ argument
  | Joined (operator, one, other) ->
      let operand side tree =
        let text = written brackets tree in
        match (brackets, tree) with
        | _, (Atom _ | Applied _) when brackets = Only_where_needed -> text
        | Everywhere, _ -> bracketed text
        | Only_where_needed, Joined (inner, _, _) ->
            if
              inner.power > operator.power
              || (inner.power = operator.power && inner.side = side && operator.side = side)
            then text
            else bracketed text
        | Only_where_needed, (Atom _ | Applied _) -> text
      in
      operand Left one ^ " " ^ operator.sign ^ " " ^ operand Right other

let script source =
  Node_runner.source_of ~module_name:"Main"
    (Node_runner.output_of (Dartea.Compiler.compile_source source))

let law_operators_bind_like_elm =
  let program brackets trees =
    "module Main exposing (..)\n\n\ninc n =\n    n + 1\n\n\ndec n =\n    n - 1\n\n\n"
    ^ String.concat "\n\n"
        (List.mapi
           (fun index tree ->
             Printf.sprintf "f%d a b p q s t xs record =\n    %s\n" index (written brackets tree))
           trees)
  in
  Test.make ~name:"operators bind as if every bracket were written" ~count:150
    ~print:(fun trees -> program Only_where_needed trees ^ program Everywhere trees)
    (Gen.list_size (Gen.int_range 1 12)
       (Gen.bind (Gen.oneof_list [ Number; Truth; Word; Row; Step ]) (fun kind ->
            Gen.bind (Gen.int_range 1 16) (gen_tree kind))))
    (fun trees ->
      let bare = script (program Only_where_needed trees) in
      let full = script (program Everywhere trees) in
      if String.equal bare full then true
      else Test.fail_reportf "without brackets:\n%s\nwith brackets:\n%s" bare full)

type subject =
  | Flag
  | Switch
  | Digit
  | Letters
  | Nothing_or of subject
  | Both of subject * subject
  | Items of subject

type value =
  | Made of string * value list
  | Counted of int
  | Spelled of string
  | Together of value * value
  | Listed of value list

type pattern =
  | Any
  | Named
  | Alias of pattern
  | Exact of value
  | Built of string * pattern list
  | Matched of pattern * pattern
  | Sequence of pattern list
  | Front of pattern * pattern

let rec elm_subject subject =
  match subject with
  | Flag -> "Flag"
  | Switch -> "Switch"
  | Digit -> "Int"
  | Letters -> "String"
  | Nothing_or inside -> "(Maybe " ^ elm_subject inside ^ ")"
  | Both (one, other) -> "( " ^ elm_subject one ^ ", " ^ elm_subject other ^ " )"
  | Items inside -> "(List " ^ elm_subject inside ^ ")"

let gen_subject =
  let simple = Gen.oneof_list [ Flag; Switch; Digit; Letters ] in
  let middle =
    Gen.oneof
      [
        simple;
        Gen.map (fun inside -> Nothing_or inside) simple;
        Gen.map (fun inside -> Items inside) simple;
        Gen.map (fun inside -> Nothing_or (Nothing_or inside)) simple;
      ]
  in
  Gen.oneof [ middle; Gen.map2 (fun one other -> Both (one, other)) middle middle ]

let constructors subject =
  match subject with
  | Flag -> [ ("A", []); ("B", []); ("C", []) ]
  | Switch -> [ ("Off", []); ("On", [ Flag; Digit ]) ]
  | Nothing_or inside -> [ ("Nothing", []); ("Just", [ inside ]) ]
  | Digit | Letters | Both _ | Items _ -> []

let rec values subject =
  let rec tuples subjects =
    match subjects with
    | [] -> [ [] ]
    | first :: rest ->
        let rest = tuples rest in
        List.concat_map (fun value -> List.map (fun others -> value :: others) rest) (values first)
  in
  match subject with
  | Flag | Switch | Nothing_or _ ->
      List.concat_map
        (fun (name, parts) -> List.map (fun parts -> Made (name, parts)) (tuples parts))
        (constructors subject)
  | Digit -> List.map (fun number -> Counted number) [ 0; 1; 9 ]
  | Letters -> List.map (fun word -> Spelled word) [ ""; "a"; "other" ]
  | Both (one, other) ->
      let others = values other in
      List.concat_map (fun one -> List.map (fun other -> Together (one, other)) others) (values one)
  | Items inside ->
      List.concat_map
        (fun length -> List.map (fun items -> Listed items) (tuples (List.init length (Fun.const inside))))
        [ 0; 1; 2; 3 ]

let rec gen_pattern subject size =
  let loose = Gen.oneof_list [ Any; Named ] in
  if size <= 0 then loose
  else
    let inner subject = gen_pattern subject (size - 1) in
    let built =
      match subject with
      | Flag | Switch | Nothing_or _ ->
          Gen.bind (Gen.oneof_list (constructors subject)) (fun (name, parts) ->
              Gen.map (fun parts -> Built (name, parts)) (Gen.flatten_list (List.map inner parts)))
      | Digit -> Gen.map (fun number -> Exact (Counted number)) (Gen.int_range 0 1)
      | Letters -> Gen.map (fun word -> Exact (Spelled word)) (Gen.oneof_list [ ""; "a" ])
      | Both (one, other) -> Gen.map2 (fun one other -> Matched (one, other)) (inner one) (inner other)
      | Items inside ->
          Gen.oneof
            [
              Gen.map (fun items -> Sequence items) (Gen.list_size (Gen.int_range 0 2) (inner inside));
              Gen.map2 (fun first rest -> Front (first, rest)) (inner inside)
                (gen_pattern subject (Int.min 1 (size - 1)));
            ]
    in
    Gen.oneof_weighted [ (1, loose); (5, built); (1, Gen.map (fun inside -> Alias inside) built) ]

let rec fits pattern value =
  match (pattern, value) with
  | (Any | Named), _ -> true
  | Alias inside, value -> fits inside value
  | Exact wanted, value -> wanted = value
  | Built (name, parts), Made (found, given) -> String.equal name found && List.for_all2 fits parts given
  | Matched (one, other), Together (left, right) -> fits one left && fits other right
  | Sequence items, Listed given ->
      List.compare_lengths items given = 0 && List.for_all2 fits items given
  | Front (first, rest), Listed (head :: tail) -> fits first head && fits rest (Listed tail)
  | (Built _ | Matched _ | Sequence _ | Front _), _ -> false

let law_case_reports_exactly_what_is_missed =
  let elm_pattern pattern =
    let used = ref 0 in
    let fresh () =
      incr used;
      Printf.sprintf "v%d" !used
    in
    let rec go pattern =
      match pattern with
      | Any -> "_"
      | Named -> fresh ()
      | Alias inside ->
          let inside = go inside in
          Printf.sprintf "(%s as %s)" inside (fresh ())
      | Exact (Counted number) -> string_of_int number
      | Exact (Spelled word) -> Printf.sprintf "%S" word
      | Exact (Made _ | Together _ | Listed _) -> "_"
      | Built (name, []) -> name
      | Built (name, parts) -> "(" ^ String.concat " " (name :: List.map go parts) ^ ")"
      | Matched (one, other) ->
          let one = go one in
          Printf.sprintf "( %s, %s )" one (go other)
      | Sequence items -> "[" ^ String.concat ", " (List.map go items) ^ "]"
      | Front (first, rest) ->
          let first = go first in
          Printf.sprintf "(%s :: %s)" first (go rest)
    in
    go pattern
  in
  let program (subject, patterns) =
    Printf.sprintf
      {|module Main exposing (..)


type Flag
    = A
    | B
    | C


type Switch
    = Off
    | On Flag Int


check : %s -> Int
check subject =
    case subject of
%s
|}
      (elm_subject subject)
      (String.concat "\n\n"
         (List.mapi
            (fun index pattern -> Printf.sprintf "        %s ->\n            %d" (elm_pattern pattern) index)
            patterns))
  in
  Test.make ~name:"a case reports exactly the values it misses and the branches it never takes"
    ~count:400 ~print:program
    (Gen.bind gen_subject (fun subject ->
         Gen.map
           (fun patterns -> (subject, patterns))
           (Gen.list_size (Gen.int_range 1 7) (gen_pattern subject 3))))
    (fun (subject, patterns) ->
      let all = values subject in
      let missed, dead =
        List.fold_left
          (fun (left, dead) (index, pattern) ->
            let taken, left = List.partition (fits pattern) left in
            (left, match taken with [] -> index :: dead | _ :: _ -> dead))
          (all, [])
          (List.mapi (fun index pattern -> (index + 1, pattern)) patterns)
      in
      let outcome = Dartea.Compiler.compile_source (program (subject, patterns)) in
      List.iter
        (fun error -> Test.fail_report (Reporting.Error.show error))
        outcome.errors;
      let found =
        List.concat_map (fun (linkable : Dartea.Compiler.linkable) -> linkable.warnings) outcome.modules
      in
      let reported_dead =
        List.filter_map
          (fun (warning : Reporting.Warning.t) ->
            match warning.problem with
            | Redundant_pattern { index } -> Some index
            | Missing_patterns _ -> None)
          found
      in
      let reported_missing =
        List.exists
          (fun (warning : Reporting.Warning.t) ->
            match warning.problem with Missing_patterns _ -> true | Redundant_pattern _ -> false)
          found
      in
      let shown indexes = String.concat "," (List.map string_of_int (List.sort Int.compare indexes)) in
      let verdict missing dead = Printf.sprintf "missing %b, never taken [%s]" missing (shown dead) in
      let wanted = verdict (missed <> []) dead in
      let actual = verdict reported_missing reported_dead in
      if String.equal wanted actual then true
      else Test.fail_reportf "expected %s but got %s" wanted actual)

type opening = Closed | Open | Chosen of string list
type import = { owner : string; alias : string option; opening : opening }

type world = {
  owned : (string * (string list * string list)) list;
  imports : import list;
  local : string list;
  asked : string option * string;
}

let law_names_resolve_like_elm =
  let names = [ "ant"; "bee"; "cat" ] in
  let gen_part least =
    Gen.map2
      (fun count names -> List.filteri (fun at _ -> at < count) names)
      (Gen.int_range least 3) (Gen.shuffle_list names)
  in
  let gen_owned =
    Gen.map2 (fun held shown -> (held, List.filter (fun name -> List.mem name shown) held)) (gen_part 2) (gen_part 2)
  in
  let gen_import owner =
    Gen.map2
      (fun alias opening -> { owner; alias; opening })
      (Gen.oneof_list [ None; None; Some "Shared"; Some "Short"; Some "East" ])
      (Gen.oneof
         [ Gen.return Closed; Gen.return Open; Gen.map (fun names -> Chosen names) (gen_part 0) ])
  in
  let gen =
    Gen.map3
      (fun (east, west) imports (local, asked) ->
        { owned = [ ("East", east); ("West", west) ]; imports; local; asked })
      (Gen.pair gen_owned gen_owned)
      (Gen.oneof
         [
           Gen.map2 (fun one other -> [ one; other ]) (gen_import "East") (gen_import "West");
           Gen.map (fun one -> [ one ]) (gen_import "East");
         ])
      (Gen.pair (Gen.oneof [ Gen.return []; gen_part 0 ])
         (Gen.pair
            (Gen.oneof_list [ None; None; Some "East"; Some "West"; Some "Shared"; Some "Short" ])
            (Gen.oneof_list names)))
  in
  let files { owned; imports; local; asked = qualifier, name } =
    let declared owner names =
      String.concat "\n\n"
        (List.map (fun name -> Printf.sprintf "%s =\n    \"%s.%s\"\n" name owner name) names)
    in
    let listed names = match names with [] -> "" | names -> Printf.sprintf " exposing (%s)" (String.concat ", " names) in
    List.map
      (fun (owner, (held, shown)) ->
        ( owner ^ ".elm",
          Printf.sprintf "module %s exposing (%s)\n\n\n%s\n\nalways%s =\n    0\n" owner
            (String.concat ", " (shown @ [ "always" ^ owner ]))
            (declared owner held) owner ))
      owned
    @ [
        ( "Main.elm",
          Printf.sprintf "module Main exposing (answer)\n\n%s\n\n\nanswer =\n    %s\n\n\n%s"
            (String.concat "\n"
               (List.map
                  (fun { owner; alias; opening } ->
                    "import " ^ owner
                    ^ Option.fold ~none:"" ~some:(( ^ ) " as ") alias
                    ^
                    match opening with
                    | Closed -> ""
                    | Open -> " exposing (..)"
                    | Chosen names -> listed names)
                  imports))
            (Option.fold ~none:"" ~some:(fun qualifier -> qualifier ^ ".") qualifier ^ name)
            (declared "Main" local) );
      ]
  in
  let expected { owned; imports; local; asked = qualifier, name } =
    let shown owner = snd (List.assoc owner owned) in
    let bad_import =
      List.exists
        (fun { owner; opening; _ } ->
          match opening with
          | Chosen names -> List.exists (fun name -> not (List.mem name (shown owner))) names
          | Closed | Open -> false)
        imports
    in
    let holders =
      List.filter
        (fun { owner; alias; opening } ->
          List.mem name (shown owner)
          &&
          match qualifier with
          | Some qualifier -> String.equal qualifier (Option.value ~default:owner alias)
          | None -> (
              match opening with
              | Closed -> false
              | Open -> true
              | Chosen names -> List.mem name names))
        imports
    in
    if bad_import then "refused"
    else if qualifier = None && List.mem name local then "Main." ^ name
    else match holders with [ { owner; _ } ] -> owner ^ "." ^ name | [] | _ :: _ :: _ -> "refused"
  in
  Test.make ~name:"a name means what Elm's import rules say, or is refused" ~count:400
    ~print:(fun world ->
      String.concat "\n" (List.map (fun (path, content) -> "-- " ^ path ^ "\n" ^ content) (files world)))
    gen
    (fun world ->
      let outcome =
        Dartea.Compiler.compile_modules ~entry:None
          (Project.Sources.of_list
             (List.map (fun (path, content) -> Node_runner.source path content) (files world)))
      in
      let actual =
        match outcome.errors with
        | _ :: _ -> "refused"
        | [] ->
            let compiled = Node_runner.output_of outcome in
            String.concat ""
              (String.split_on_char '"' (Node_runner.evaluate ~compiled ~expr:"Main.answer"))
      in
      let wanted = expected world in
      if String.equal wanted actual then true
      else Test.fail_reportf "expected %s but got %s" wanted actual)

type letter = Raw of Uchar.t | Short of string * char | Coded of Uchar.t

let law_literals_keep_their_value =
  let gen_point =
    Gen.map Uchar.of_int
      (Gen.oneof
         [ Gen.int_range 0x20 0x7e; Gen.int_range 0xa0 0xd7ff; Gen.int_range 0xe000 0xffff; Gen.int_range 0x10000 0x10ffff ])
  in
  let gen_letter =
    Gen.oneof
      [
        Gen.map
          (fun point ->
            match Uchar.to_int point with 0x22 | 0x27 | 0x5c -> Coded point | _ -> Raw point)
          gen_point;
        Gen.oneof_list
          [ Short ("\\n", '\n'); Short ("\\t", '\t'); Short ("\\\"", '"'); Short ("\\'", '\''); Short ("\\\\", '\\'); Short ("\\r", '\r') ];
        Gen.map (fun point -> Coded point) gen_point;
        Gen.map (fun code -> Coded (Uchar.of_int code)) (Gen.int_range 0 0x1f);
      ]
  in
  let utf8 point =
    let buffer = Buffer.create 4 in
    Buffer.add_utf_8_uchar buffer point;
    Buffer.contents buffer
  in
  let spelled letter =
    match letter with
    | Raw point -> utf8 point
    | Short (written, _) -> written
    | Coded point -> Printf.sprintf "\\u{%04X}" (Uchar.to_int point)
  in
  let meant letter =
    match letter with Raw point | Coded point -> utf8 point | Short (_, value) -> String.make 1 value
  in
  let question written answer : Dartea_test_library_laws.question = { asked = written; answer } in
  let bytes text =
    Dartea_test_library_laws.shown_ints
      (List.map
         (fun decoded -> Uchar.to_int decoded)
         (List.of_seq
            (Seq.unfold
               (fun at ->
                 if at >= String.length text then None
                 else
                   let decoded = String.get_utf_8_uchar text at in
                   Some (Uchar.utf_decode_uchar decoded, at + Uchar.utf_decode_length decoded))
               0)))
  in
  let codes = Printf.sprintf "shownInts (List.map Char.toCode (String.toList %s))" in
  Gen.oneof
    [
      Gen.map
        (fun letters ->
          question
            (codes ("\"" ^ String.concat "" (List.map spelled letters) ^ "\""))
            (bytes (String.concat "" (List.map meant letters))))
        (Gen.list_size (Gen.int_range 0 6) gen_letter);
      Gen.map
        (fun letters ->
          question
            (codes ("\"\"\"" ^ String.concat "\n" (List.map spelled letters) ^ " \"\"\""))
            (bytes (String.concat "\n" (List.map meant letters) ^ " ")))
        (Gen.list_size (Gen.int_range 0 6) gen_letter);
      Gen.map
        (fun letter ->
          question
            (Printf.sprintf "String.fromInt (Char.toCode '%s')" (spelled letter))
            (bytes (meant letter)))
        gen_letter;
      Gen.map
        (fun number -> question (Printf.sprintf "String.fromInt 0x%X" number) (string_of_int number))
        (Gen.int_range 0 0x1fffffffffffff);
      Gen.map2
        (fun mantissa power ->
          let text = Printf.sprintf "%d.%de%d" (mantissa / 1000) (mantissa mod 1000) power in
          question
            (Printf.sprintf "(if %s == %s * 1 && %s < %s * 2 then \"kept\" else \"lost\")" text
               (Printf.sprintf "%.17e" (float_of_string text))
               text text)
            "kept")
        (Gen.int_range 1000 999999) (Gen.int_range (-300) 290);
    ]
  |> Dartea_test_library_laws.law ~imports:[] "A literal"

let law_open_records_keep_every_field =
  let labels = [ "a"; "b"; "c"; "d"; "e" ] in
  let gen_some low = Gen.bind (Gen.int_range low 5) (fun size -> Gen.map (List.take size) (Gen.shuffle_list labels)) in
  let gen_step = Gen.bind (gen_some 1) (fun known -> Gen.map (fun size -> (known, List.take size known)) (Gen.int_range 1 (List.length known))) in
  let steps_over fields = List.filter (fun (known, _) -> List.for_all (fun label -> List.mem label fields) known) in
  let commas write items = String.concat ", " (List.map write items) in
  let source (fields, steps) =
    let step at (known, changed) =
      let opened = Printf.sprintf "{ r | %s }" (commas (fun label -> label ^ " : Int") known) in
      Printf.sprintf "step%d : %s -> %s\nstep%d record =\n    { record | %s }\n" at opened opened at
        (commas (fun label -> Printf.sprintf "%s = record.%s + %d" label label (at + 1)) changed)
    in
    String.concat "\n"
      ([ "module Main exposing (..)\n" ] @ List.mapi step steps
      @ [
          Printf.sprintf "answer start =\n    let\n        last =\n            { %s }%s\n    in\n    [ %s ]\n"
            (commas (fun label -> label ^ " = start") fields)
            (String.concat "" (List.mapi (fun at _ -> Printf.sprintf " |> step%d" at) steps))
            (commas (fun label -> "String.fromInt last." ^ label) fields);
          "shown =\n    String.join \",\" (answer 5)\n";
        ])
  in
  Test.make ~name:"a function over an open record keeps the fields it does not name" ~count:60 ~print:source
    (Gen.map2 (fun fields steps -> (fields, steps_over fields steps)) (gen_some 1)
       (Gen.list_size (Gen.int_range 1 8) gen_step))
    (fun (fields, steps) ->
      let wanted label =
        List.fold_left ( + ) 5
          (List.mapi (fun at (_, changed) -> if List.mem label changed then at + 1 else 0) steps)
      in
      String.equal
        (Printf.sprintf "%S" (String.concat "," (List.map (fun label -> string_of_int (wanted label)) fields)))
        (Node_runner.evaluate
           ~compiled:(Node_runner.output_of (Dartea.Compiler.compile_source (source (fields, steps))))
           ~expr:"Main.shown"))

let law_strict_reading =
  let digits = Gen.string_size ~gen:(Gen.char_range '1' '9') (Gen.int_range 1 4) in
  let around = Gen.map2 (fun before after -> (before, after)) digits digits in
  let gen =
    Gen.oneof
      [
        Gen.map (fun (one, other) -> one ^ "_" ^ other) around;
        Gen.map (fun number -> "0" ^ number) digits;
        Gen.map (fun number -> number ^ ".") digits;
        Gen.map (fun number -> "- " ^ number) digits;
        Gen.map (fun (one, other) -> Printf.sprintf "%s + (- %s)" one other) around;
        Gen.map (fun number -> "identity " ^ number ^ "x") digits;
        Gen.map (fun number -> "0x" ^ number ^ "G") digits;
        Gen.map (fun number -> "(\\_x" ^ number ^ " -> 1) 2") digits;
        Gen.map (Printf.sprintf "\"\\u{%s}\"") (Gen.string_size ~gen:(Gen.char_range '1' '9') (Gen.int_range 1 3));
        Gen.map (Printf.sprintf "\"\\u{000%s}\"") (Gen.string_size ~gen:(Gen.char_range '1' '9') (Gen.int_range 4 6));
        Gen.map (fun (one, other) -> Printf.sprintf "\"%s\n%s\"" one other) around;
        Gen.map (fun (one, other) -> Printf.sprintf "%s\t+ %s" one other) around;
        Gen.map3
          (fun one other operator -> Printf.sprintf "%s %s %s" one operator other)
          digits digits
          (Gen.oneof_list [ ">-"; "+-"; "*-"; "<-"; "&&-"; "<|-"; "//-"; "^-"; "-+"; "=>>"; "<>"; "===" ]);
        Gen.map (fun letter -> Printf.sprintf "\"\\%c\"" letter) (Gen.oneof_list [ 'b'; ' '; '0'; 'a'; 'x' ]);
      ]
  in
  let written = Printf.sprintf "module Main exposing (..)\n\n\nx =\n    %s\n" in
  Test.make ~name:"text that Elm does not read is refused" ~count:300 ~print:written gen (fun text ->
      not (List.is_empty (Dartea.Compiler.compile_source (written text)).errors))

let suite =
  QCheck_ounit.to_ounit2_test_list
    [
      law_operators_bind_like_elm;
      law_case_reports_exactly_what_is_missed;
      law_names_resolve_like_elm;
      law_literals_keep_their_value; law_open_records_keep_every_field; law_strict_reading;
    ]
