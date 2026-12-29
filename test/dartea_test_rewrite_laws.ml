open QCheck2

module Source = struct
  type t = { path : string; text : string }

  let answers text = { path = "Answers.elm"; text }

  let show sources = String.concat "\n" (List.map (fun { path; text } -> Printf.sprintf "==== %s\n%s" path text) sources)
end

module Verdict = struct
  type t = Refusal of string | Crash | Output of string

  let equal one other =
    match (one, other) with
    | Refusal one, Refusal other | Output one, Output other -> String.equal one other
    | Crash, Crash -> true
    | (Refusal _ | Crash | Output _), _ -> false

  let show = function
    | Refusal report -> "refused:\n" ^ report
    | Crash -> "crashed"
    | Output text -> "printed:\n" ^ text

  let of_sources ~size sources =
    let outcome =
      Dartea.Compiler.compile_modules ~entry:None
        (Project.Sources.of_list (List.map (fun { Source.path; text } -> Node_runner.source path text) sources))
    in
    match outcome.errors with
    | error :: _ ->
        let known = Reporting.Sources.of_list outcome.sources in
        Refusal (Reporting.Report.to_string ~colours:false (Reporting.Sources.report known error))
    | [] -> begin
        let folder = Sample.folder () in
        List.iter
          (Dartea_test_delivery.written folder)
          (Dartea.Delivery.Esm_folder.files ~entry:None ~output:"." ~size ~chunks:[] (Node_runner.output_of outcome));
        Sample.written ~folder ~path:"run.mjs"
          (Printf.sprintf
             "import { answers } from \"./%s\";\nconsole.log(JSON.stringify([0, 1, 2].map((model) => answers(model))));\n"
             (Codegen_js.Of_optimized.module_file "Answers"));
        let node =
          Unix.open_process_in
            (Printf.sprintf "cd %s && perl -e 'alarm 5; exec @ARGV' node run.mjs 2>&1" (Filename.quote folder))
        in
        let text = Node_runner.read_all node in
        match Unix.close_process_in node with
        | WEXITED 0 -> Output text
        | WEXITED _ | WSIGNALED _ | WSTOPPED _ -> Crash
      end
end

type rewrite = { before : Source.t list; after : Source.t list }

let count = Sample.setting "DARTEA_REWRITE_LAWS" ~default:40

let changes_nothing name gen =
  Test.make ~name ~count
    ~print:(fun { before; after } -> Source.show before ^ "\n\nafter:\n" ^ Source.show after)
    gen
    (fun { before; after } ->
      let wanted = Verdict.of_sources ~size:Readable before in
      let actual = Verdict.of_sources ~size:Minified after in
      if Verdict.equal wanted actual then true
      else Test.fail_reportf "before %s\nafter %s" (Verdict.show wanted) (Verdict.show actual))

module Names = struct
  let lexeme =
    Str.regexp
      (String.concat {|\||}
         [
           {|"""\([^"\\]\|\\.\|"[^"]\|""[^"]\)*"""|};
           {|"\([^"\\]\|\\.\)*"|};
           {|'\([^'\\]\|\\.\)*'|};
           {|[0-9][A-Za-z0-9_.]*|};
           {|[A-Z][A-Za-z0-9_]*\(\.[A-Za-z][A-Za-z0-9_]*\)+|};
           {|[A-Za-z][A-Za-z0-9_]*|};
         ])

  let word = Str.regexp {|^[A-Za-z][A-Za-z0-9_]*$|}

  let words text =
    Str.full_split lexeme text
    |> List.filter_map (function
         | Str.Delim piece when Str.string_match word piece 0 -> Some piece
         | Str.Delim _ | Str.Text _ -> None)
    |> List.sort_uniq String.compare

  let foreign =
    lazy
      (let basics =
         (Dartea.Compiler.compile_source "module Main exposing (one)\n\n\none =\n    max 1 2\n").modules
         |> List.concat_map (fun (module_ : Dartea.Compiler.linkable) -> List.map Data.Name.to_string module_.exports)
       in
       basics
       @ [
           "module"; "exposing"; "import"; "as"; "type"; "alias"; "port"; "let"; "in"; "if"; "then"; "else"; "case"; "of";
           "Int"; "Float"; "Bool"; "Char"; "String"; "Order"; "List"; "Maybe"; "Result"; "Array"; "Dict"; "Set";
           "True"; "False"; "LT"; "EQ"; "GT"; "Just"; "Nothing"; "Ok"; "Err";
           "comparable"; "number"; "Answers"; "answers";
         ])

  let capital word = Char.equal word.[0] (Char.uppercase_ascii word.[0])

  let javascript_words =
    [
      "Object"; "Symbol"; "Function"; "Promise"; "Map"; "Infinity"; "NaN"; "JSON"; "Math"; "Error"; "Number"; "TAG"; "Proxy";
      "function"; "var"; "class"; "const"; "new"; "delete"; "this"; "null"; "undefined"; "await"; "yield"; "static";
      "arguments"; "eval"; "enum"; "super"; "return"; "window"; "document"; "globalThis"; "constructor"; "toString";
      "hasOwnProperty"; "valueOf"; "length"; "name"; "prototype"; "default"; "export"; "typeof"; "void"; "with"; "switch";
      "try"; "throw"; "async"; "get"; "set"; "true"; "false"; "interface"; "package"; "private"; "debugger"; "break";
      "continue"; "for"; "while"; "do"; "hd"; "tl"; "require"; "apply"; "call"; "bind";
    ]

  let gen_rename text =
    let present = words text in
    let without known = List.filter (fun word -> not (List.mem word known)) in
    let old_upper, old_lower = List.partition capital (without (Lazy.force foreign) present) in
    let new_upper, new_lower = List.partition capital (without present javascript_words) in
    let gen_pairs old fresh =
      Gen.map2
        (fun old fresh -> List.of_seq (Seq.zip (List.to_seq old) (List.to_seq fresh)))
        (Gen.shuffle_list old) (Gen.shuffle_list fresh)
    in
    Gen.map2
      (fun upper lower ->
        Str.global_substitute lexeme
          (fun whole ->
            let piece = Str.matched_string whole in
            Option.value ~default:piece (List.assoc_opt piece (upper @ lower)))
          text)
      (gen_pairs old_upper new_upper) (gen_pairs old_lower new_lower)
end

module Loop = struct
  type number =
    | Left
    | One
    | Other
    | Model
    | Bound
    | Literal of int
    | Compute of number * operator * number
    | Apply of number

  and operator = Add | Subtract | Multiply

  type kept =
    | Same
    | Add_each of number
    | Always of number
    | Each_then of number
    | Local of number

  type body =
    | Again of { one : number; other : number; kept : kept }
    | Choice of number * body * body
    | Bind of number * body
    | Match of { head : body; otherwise : body }

  type home = Top | Local_to_answers

  type t = { body : body; home : home; start : int; rounds : int }

  let gen =
    let rec gen_number ~names depth =
      let leaf = Gen.oneof (Gen.map (fun literal -> Literal literal) (Gen.int_range 0 9) :: List.map Gen.return names) in
      if depth <= 0 then leaf
      else
        let inner = gen_number ~names (depth - 1) in
        Gen.oneof_weighted
          [
            (3, leaf);
            (3, Gen.map3 (fun one operator other -> Compute (one, operator, other)) inner (Gen.oneof_list [ Add; Subtract; Multiply ]) inner);
            (1, Gen.map (fun inside -> Apply inside) inner);
          ]
    in
    let gen_kept ~names =
      let inside = gen_number ~names 1 in
      Gen.oneof
        [
          Gen.return Same;
          Gen.map (fun by -> Add_each by) inside;
          Gen.map (fun value -> Always value) inside;
          Gen.map (fun by -> Each_then by) inside;
          Gen.map (fun by -> Local by) inside;
        ]
    in
    let rec gen_body ~names depth =
      let again =
        Gen.map3 (fun one other kept -> Again { one; other; kept }) (gen_number ~names 2) (gen_number ~names 2) (gen_kept ~names)
      in
      if depth <= 0 then again
      else
        let inner = gen_body ~names (depth - 1) in
        Gen.oneof
          [
            again;
            Gen.map3 (fun value one other -> Choice (value, one, other)) (gen_number ~names 1) inner inner;
            Gen.map2 (fun value body -> Bind (value, body)) (gen_number ~names 1) (gen_body ~names:(Bound :: names) (depth - 1));
            Gen.map2 (fun head otherwise -> Match { head; otherwise }) inner inner;
          ]
    in
    Gen.map3
      (fun (body, home) start rounds -> { body; home; start; rounds })
      (Gen.pair (gen_body ~names:[ Left; One; Other; Model ] 2) (Gen.oneof_list [ Top; Local_to_answers ]))
      (Gen.int_range 0 9) (Gen.int_range 0 12)

  type call = Tail | Argument

  let source call { body; home; start; rounds } =
    let rec number ~level value =
      let number = number ~level in
      match value with
      | Left -> "left"
      | One -> "one"
      | Other -> "other"
      | Model -> "model"
      | Bound -> Printf.sprintf "bound%d" level
      | Literal literal -> string_of_int literal
      | Compute (one, operator, other) ->
          let sign = match operator with Add -> "+" | Subtract -> "-" | Multiply -> "*" in
          Printf.sprintf "(%s %s %s)" (number one) sign (number other)
      | Apply inside ->
          let rec nesting = function
            | Apply inside -> 1 + nesting inside
            | Compute (one, _, other) -> Int.max (nesting one) (nesting other)
            | Left | One | Other | Model | Bound | Literal _ -> 0
          in
          let name = Printf.sprintf "taken%d" (nesting inside) in
          Printf.sprintf "((\\%s -> %s + %s) 3)" name name (number inside)
    in
    let small ~level value = Printf.sprintf "(modBy 1009 %s)" (number ~level value) in
    let kept ~level held =
      let small = small ~level in
      match held with
      | Same -> "kept"
      | Add_each by -> Printf.sprintf "((\\item -> item + %s) :: kept)" (small by)
      | Always value -> Printf.sprintf "(always %s :: kept)" (small value)
      | Each_then by -> Printf.sprintf "(List.map (\\held -> held >> (+) %s) kept)" (small by)
      | Local by -> Printf.sprintf "(let shift item = item * %s in shift :: kept)" (small by)
    in
    let placed text = match call with Tail -> text | Argument -> Printf.sprintf "itself (%s)" text in
    let rec show ~level ~indent body =
      let line = "\n" ^ String.make indent ' ' in
      let inner = show ~level ~indent:(indent + 4) in
      match body with
      | Again { one; other; kept = held } ->
          placed (Printf.sprintf "loop model (left - 1) %s %s %s" (small ~level one) (small ~level other) (kept ~level held))
      | Choice (value, one, other) ->
          Printf.sprintf "if modBy 2 %s == 0 then%s    %s%selse%s    %s" (number ~level value) line (inner one) line line (inner other)
      | Bind (value, body) ->
          Printf.sprintf "let%s    bound%d = %s%sin%s%s" line (level + 1) (small ~level value) line line
            (show ~level:(level + 1) ~indent body)
      | Match { head; otherwise } ->
          Printf.sprintf "case ( kept, modBy 3 left ) of%s    ( first%d :: _, 1 ) ->%s        %s%s    _ ->%s        %s" line indent line
            (show ~level ~indent:(indent + 8) head) line line
            (show ~level ~indent:(indent + 8) otherwise)
    in
    let indent = match home with Top -> 0 | Local_to_answers -> 8 in
    let loop =
      [
        "loop : Int -> Int -> Int -> Int -> List (Int -> Int) -> String";
        "loop model left one other kept =";
        "    if left <= 0 then";
        "        finish one other kept";
        "";
        "    else";
        "        " ^ show ~level:0 ~indent:(indent + 8) body;
      ]
      |> List.map (fun line -> String.make indent ' ' ^ line)
      |> String.concat "\n"
    in
    let answer = Printf.sprintf "loop start %d %d (start + 1) []" rounds start in
    let answers =
      match home with
      | Top -> Printf.sprintf "%s\n\n\nanswers : Int -> String\nanswers start =\n    %s\n" loop answer
      | Local_to_answers ->
          Printf.sprintf "answers : Int -> String\nanswers start =\n    let\n%s\n    in\n    %s\n" loop answer
    in
    Source.answers
      ({|module Answers exposing (answers)


itself : a -> a
itself value =
    Maybe.withDefault value (List.head [ value ])


finish : Int -> Int -> List (Int -> Int) -> String
finish one other kept =
    [ one, other ]
        ++ List.map (\held -> modBy 1009 (held 5)) (List.take 6 kept)
        |> List.map String.fromInt
        |> String.join ","


sameNames : Int -> Int -> Int
sameNames model left =
    model - left


|}
      ^ answers)
end

let gen_new_names =
  Gen.bind Dartea_test_rich_program.gen_source (fun text ->
      Gen.map
        (fun after -> { before = [ Source.answers text ]; after = [ Source.answers after ] })
        (Names.gen_rename text))

let gen_new_module =
  let open Dartea_test_rich_program in
  let values =
    String.split_on_char '\n' prelude
    |> List.filter_map (fun line ->
           match String.split_on_char ' ' line with
           | name :: _ :: _ when String.ends_with ~suffix:" =" line && not (List.mem name [ ""; "type" ]) ->
               Some name
           | _ -> None)
  in
  let named = String.concat ", " ("Tree(..)" :: "Card" :: values) in
  let kit exposing = { Source.path = "Kit.elm"; text = Printf.sprintf "module Kit exposing (%s)\n\n%s\n\n%s" exposing imports prelude } in
  Gen.map3
    (fun answers exports names ->
      let after =
        Source.answers
          (Printf.sprintf "module Answers exposing (answers)\n\n%simport Kit exposing (%s)\n\n\n%s" imports names answers)
      in
      { before = [ Source.answers (source answers) ]; after = [ kit exports; after ] })
    gen_answers
    (Gen.oneof_list [ ".."; named ])
    (Gen.oneof_list [ ".."; named ])

let gen_tail_call =
  Gen.map (fun loop -> { before = [ Loop.source Argument loop ]; after = [ Loop.source Tail loop ] }) Loop.gen

let gen_field_order =
  let fields =
    [
      ("one", "List Int", "[ start, 1 ]");
      ("two", "Int", "start");
      ("three", "( Int, String )", "( start, \"three\" )");
      ("four", "Maybe (List Bool)", "Just [ start > 1 ]");
      ("five", "{ inside : List Int }", "{ inside = [ start ] }");
    ]
  in
  let source (parameter, annotation, literal) =
    let record separator field fields =
      "{ " ^ String.concat ", " (List.map (fun (name, typ, value) -> name ^ separator ^ field name typ value) fields) ^ " }"
    in
    let open_record = record " : " (fun name _ _ -> "f" ^ name) parameter in
    let compare (name, _, _) =
      Printf.sprintf "%sSame : %s -> %s -> Bool\n%sSame left right =\n    left.%s == right.%s" name open_record
        open_record name name name
    in
    let use (name, _, _) =
      Printf.sprintf "%sSame (point model) (point model), %sSame (point model) (point 1)" name name
    in
    Source.answers
      (Printf.sprintf
         {|module Answers exposing (answers)


%s


point : Int -> %s
point start =
    %s


answers : Int -> String
answers model =
    Debug.toString [ %s ]
|}
         (String.concat "\n\n\n" (List.map compare fields))
         (record " : " (fun _ typ _ -> typ) annotation)
         (record " = " (fun _ _ value -> value) literal)
         (String.concat ", " (List.map use fields)))
  in
  Gen.map
    (fun orders -> { before = [ source (fields, fields, fields) ]; after = [ source orders ] })
    (Gen.triple (Gen.shuffle_list fields) (Gen.shuffle_list fields) (Gen.shuffle_list fields))

let gen_long_list =
  let gen_item =
    Gen.oneof
      [
        Gen.map (Printf.sprintf "[ %d ]") Gen.nat_small;
        Gen.map (Printf.sprintf "[ model, %d ]") Gen.nat_small;
        Gen.return "[]";
      ]
  in
  let source written =
    Source.answers
      (Printf.sprintf
         "module Answers exposing (answers)\n\n\nitems : Int -> List (List Int)\nitems model =\n    %s\n\n\nanswers : Int -> String\nanswers model =\n    String.join \";\" (List.map (List.map String.fromInt >> String.join \",\") (items model))\n"
         written)
  in
  let literal items = Printf.sprintf "[ %s ]" (String.concat ", " items) in
  let rec pieces = function
    | [] -> []
    | items -> literal (List.take 20 items) :: pieces (List.drop 20 items)
  in
  let open Gen in
  let* size = oneof [ int_range 1 130; int_range 2000 6000 ] in
  let+ items = list_size (return size) gen_item and+ turn = oneof_list [ Fun.id; (fun { before; after } -> { before = after; after = before }) ] in
  turn { before = [ source (literal items) ]; after = [ source (Printf.sprintf "List.concat [ %s ]" (String.concat ", " (pieces items))) ] }

let a_file_nobody_imports_changes_nothing =
  let main =
    {
      Source.path = "Main.elm";
      text = "module Main exposing (main)\n\nimport Answers\nimport Html\n\n\nmain =\n    Html.text (Answers.answers 1)\n";
    }
  in
  let gen_text =
    Gen.oneof
      [
        Gen.string_printable;
        Gen.return "module Stray exposing (stray)\n\n\nstray : Int\nstray =\n    \"text\"\n";
        Gen.return "module Stray exposing (..)\n\nimport Main\nimport Nowhere\n";
        Gen.map2 Dartea_test_program_laws.applied Dartea_test_rich_program.gen_source Dartea_test_program_laws.gen_edits;
      ]
  in
  let delivered sources =
    let outcome =
      Dartea.Compiler.compile_modules ~entry:(Some "Main")
        (Project.Sources.of_list (List.map (fun { Source.path; text } -> Node_runner.source path text) sources))
    in
    match outcome.errors with
    | _ :: _ -> Error (List.length outcome.errors)
    | [] ->
        Ok
          (Dartea.Delivery.Esm_folder.files ~entry:None ~output:"." ~size:Readable ~chunks:[]
             (Node_runner.output_of outcome)
          |> List.map (fun (file : Dartea.Delivery.file) -> (file.path, file.content)))
  in
  Test.make ~name:"a file nobody imports changes nothing" ~count
    ~print:(fun (_, stray) -> stray)
    (Gen.pair Dartea_test_rich_program.gen_source gen_text)
    (fun (answers, stray) ->
      let imported = [ main; Source.answers answers ] in
      let alone = delivered imported in
      Result.is_ok alone
      && Result.equal
           ~ok:(List.equal (fun (path, text) (other_path, other) -> String.equal path other_path && String.equal text other))
           ~error:Int.equal alone
           (delivered ({ Source.path = "Stray.elm"; text = stray } :: imported)))

let suite =
  QCheck_ounit.to_ounit2_test_list
    [
      changes_nothing "names that JavaScript keeps for itself change nothing" gen_new_names;
      changes_nothing "helpers in a module of their own change nothing" gen_new_module;
      changes_nothing "a call in tail position means what it means as an argument" gen_tail_call;
      changes_nothing "the order of record fields changes nothing" gen_field_order;
      changes_nothing "a list of any length is the list of its pieces" (Gen.no_shrink gen_long_list);
      a_file_nobody_imports_changes_nothing;
    ]
