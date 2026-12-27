open QCheck2

(** A definition with the most general signature it has. *)
type definition = { name : string; signature : string; parameters : string; body : string list }

let definitions =
  [
    { name = "pick"; signature = "Bool -> a -> a -> a"; parameters = "truth one other"; body = [ "if truth then"; "    one"; ""; "else"; "    other" ] };
    { name = "through"; signature = "(a -> b) -> List a -> List b"; parameters = "f items"; body = [ "List.foldr (\\item rest -> f item :: rest) [] items" ] };
    { name = "largest"; signature = "comparable -> List comparable -> comparable"; parameters = "first items"; body = [ "List.foldl max first items" ] };
    { name = "total"; signature = "List number -> number"; parameters = "items"; body = [ "List.foldl (+) 0 items" ] };
    { name = "joined"; signature = "appendable -> List appendable -> appendable"; parameters = "first items"; body = [ "List.foldl (++) first items" ] };
    { name = "area"; signature = "{ r | wide : number, high : number } -> number"; parameters = "size"; body = [ "size.wide * size.high" ] };
    { name = "widen"; signature = "{ r | wide : number } -> { r | wide : number }"; parameters = "size"; body = [ "{ size | wide = size.wide + 1 }" ] };
    { name = "both"; signature = "( a, b ) -> ( b, a )"; parameters = "( one, other )"; body = [ "( other, one )" ] };
    { name = "found"; signature = "(a -> Bool) -> List a -> Maybe a"; parameters = "keep items"; body = [ "List.head (List.filter keep items)" ] };
    { name = "boxed"; signature = "a -> b -> Box a b"; parameters = "item note"; body = [ "Box item note" ] };
    { name = "opened"; signature = "Box a b -> ( a, b )"; parameters = "box"; body = [ "case box of"; "    Box item note ->"; "        ( item, note )" ] };
    { name = "again"; signature = "Int -> a -> b -> a"; parameters = "left one other"; body = [ "if left <= 0 then"; "    one"; ""; "else"; "    again (left - 1) one other" ] };
    { name = "held"; signature = "a -> (b -> a)"; parameters = "item"; body = [ "let"; "    keep other ="; "        item"; "in"; "keep" ] };
  ]

type home =
  | Top
  | Inside of string  (** In a [let] of a function with this signature. *)

let source home { name; signature; parameters; body } =
  let own = [ name ^ " : " ^ signature; name ^ " " ^ parameters ^ " =" ] @ List.map (( ^ ) "    ") body in
  let indented = List.map (fun line -> if String.equal line "" then line else "        " ^ line) in
  let placed =
    match home with
    | Top -> own
    | Inside signature ->
        [ "outer : " ^ signature; "outer given ="; "    let" ] @ indented own @ [ "    in"; "    given" ]
  in
  Printf.sprintf
    {|module Answers exposing (answers)


type Box a b
    = Box a b


type alias Size =
    { wide : Float, high : Float }


%s


answers : Int -> String
answers model =
    String.fromInt model
|}
    (String.concat "\n" placed)

let gen_home =
  Gen.oneof_list [ Top; Inside "a -> a"; Inside "List b -> List b"; Inside "{ r | wide : number } -> { r | wide : number }"; Inside "Int -> Int" ]

let word = Str.regexp "[A-Za-z]+"

let gen_words signature gen_word =
  Str.full_split word signature
  |> List.map (function Str.Text text -> Gen.return text | Str.Delim word -> gen_word word)
  |> Gen.flatten_list
  |> Gen.map (String.concat "")

let gen_any =
  let foreign =
    [
      "a"; "b"; "r"; "number"; "comparable"; "appendable"; "compappend"; "number1"; "comparableKey"; "Int"; "Float"; "String";
      "Bool"; "Char"; "(List a)"; "(List Int)"; "(Maybe a)"; "Maybe"; "List"; "Box"; "(Box a b)"; "()"; "( a, b )"; "(a -> b)";
      "{ wide : Int }"; "{ r | wide : Int }"; "{ wide : Float, high : Float }"; "Size"; "wide"; "high";
    ]
  in
  Gen.bind (Gen.pair gen_home (Gen.oneof_list definitions)) (fun (home, definition) ->
      Gen.map
        (fun signature -> source home { definition with signature })
        (gen_words definition.signature (fun word ->
             Gen.oneof_weighted [ (5, Gen.return word); (1, Gen.oneof_list foreign) ])))

let variables signature =
  Str.full_split word signature
  |> List.filter_map (function
       | Str.Delim word
         when Char.equal word.[0] (Char.lowercase_ascii word.[0]) && not (List.mem word [ "wide"; "high" ]) ->
           Some word
       | Str.Delim _ | Str.Text _ -> None)

let gen_narrower =
  let kinds = function
    | "number" -> [ "Int"; "Float"; "number"; "number7" ]
    | "comparable" -> [ "Int"; "String"; "Char"; "( Int, String )"; "(List Float)"; "number"; "comparable2"; "compappend" ]
    | "appendable" -> [ "String"; "(List Int)"; "(List a)"; "compappend"; "appendable3" ]
    | "r" -> [ "r"; "rest" ]
    | _ -> [ "a"; "b"; "other"; "Int"; "()"; "(Maybe b)"; "(a -> b)"; "( a, Int )"; "Size"; "number"; "comparable" ]
  in
  Gen.bind (Gen.oneof_list definitions) (fun definition ->
      let names = List.sort_uniq String.compare (variables definition.signature) in
      Gen.map
        (fun kinds ->
          let chosen = List.combine names kinds in
          let signature =
            Str.global_substitute word
              (fun whole ->
                let word = Str.matched_string whole in
                Option.value ~default:word (List.assoc_opt word chosen))
              definition.signature
          in
          source Top { definition with signature })
        (Gen.flatten_list (List.map (fun name -> Gen.oneof_list (kinds name)) names)))

let gen_wider =
  let repeated signature =
    let all = variables signature in
    List.mapi (fun place name -> (place, name)) all
    |> List.filter (fun (_, name) -> List.length (List.filter (String.equal name) all) > 1)
  in
  let shared = List.filter (fun definition -> not (List.is_empty (repeated definition.signature))) definitions in
  Gen.bind (Gen.pair gen_home (Gen.oneof_list shared)) (fun (home, definition) ->
      Gen.map
        (fun (place, name) ->
          let seen = ref (-1) in
          let signature =
            Str.global_substitute word
              (fun whole ->
                let word = Str.matched_string whole in
                if List.mem word (variables definition.signature) then incr seen;
                if Int.equal !seen place && String.equal word name then name ^ "9" else word)
              definition.signature
          in
          source home { definition with signature })
        (Gen.oneof_list (repeated definition.signature)))

let errors source =
  let outcome =
    Dartea.Compiler.compile_modules ~entry:None
      (Project.Sources.of_list [ Node_runner.source "Answers.elm" source ])
  in
  outcome.errors

let law name gen holds = Test.make ~name ~count:200 ~print:Fun.id gen (fun source -> holds (errors source))

let suite =
  QCheck_ounit.to_ounit2_test_list
    [
      law "a signature may ask for less than the code can do" gen_narrower List.is_empty;
      law "a signature may not promise more than the code can do" gen_wider (fun errors -> not (List.is_empty errors));
    ]
