open QCheck2

type typ =
  | Int
  | Float
  | Bool
  | Char
  | Text
  | Order
  | Card
  | List of typ
  | Maybe of typ
  | Outcome of typ * typ
  | Pair of typ * typ
  | Dict of typ * typ
  | Set of typ
  | Array of typ
  | Tree of typ
  | Function of typ * typ
  | Any of string
  | Comparable of string
  | Number of string

let prelude =
  {|type Tree a
    = Leaf
    | Node (Tree a) a (Tree a)


type alias Card =
    { a : Int, b : String }


grow : comparable -> Tree comparable -> Tree comparable
grow item tree =
    case tree of
        Leaf ->
            Node Leaf item Leaf

        Node left held right ->
            if item < held then
                Node (grow item left) held right

            else if item > held then
                Node left held (grow item right)

            else
                tree


mapTree : (a -> b) -> Tree a -> Tree b
mapTree f tree =
    case tree of
        Leaf ->
            Leaf

        Node left held right ->
            Node (mapTree f left) (f held) (mapTree f right)


foldTree f start tree =
    case tree of
        Leaf ->
            start

        Node left held right ->
            foldTree f (f held (foldTree f start left)) right


bump : { r | a : Int } -> { r | a : Int }
bump card =
    { card | a = card.a + 1 }


renamed word ({ a } as card) =
    { card | b = word ++ String.fromInt a }


isEven n =
    if n <= 0 then
        n == 0

    else
        isOdd (n - 1)


isOdd n =
    if n <= 0 then
        False

    else
        isEven (n - 1)


twice f =
    f >> f


swap ( one, other ) =
    ( other, one )


smallest first rest =
    List.foldl min first rest


count : (a -> Bool) -> List a -> Int
count keep =
    List.filter keep >> List.length


curried a b c =
    a + b * c


showBool truth =
    if truth then
        "T"

    else
        "F"


showOrder order =
    case order of
        LT ->
            "<"

        EQ ->
            "="

        GT ->
            ">"


showCard card =
    "{" ++ String.fromInt card.a ++ "," ++ card.b ++ "}"


showList show items =
    "[" ++ String.join "," (List.map show items) ++ "]"


showMaybe show held =
    case held of
        Just item ->
            "J" ++ show item

        Nothing ->
            "N"


showOutcome showOne showOther held =
    case held of
        Ok item ->
            "K" ++ showOther item

        Err item ->
            "E" ++ showOne item


showPair showOne showOther ( one, other ) =
    "(" ++ showOne one ++ "," ++ showOther other ++ ")"


showTree show tree =
    case tree of
        Leaf ->
            "."

        Node left item right ->
            "<" ++ showTree show left ++ show item ++ showTree show right ++ ">"
|}

let functions =
  let a = Any "a" and b = Any "b" and c = Any "c" in
  let k = Comparable "k" and j = Comparable "j" and n = Number "n" in
  let ( --> ) one other = Function (one, other) in
  [
    ("identity", [ a ], a);
    ("always", [ a; b ], a);
    ("max", [ k; k ], k);
    ("min", [ k; k ], k);
    ("compare", [ k; k ], Order);
    ("(==)", [ a; a ], Bool);
    ("(/=)", [ a; a ], Bool);
    ("(<)", [ k; k ], Bool);
    ("(>=)", [ k; k ], Bool);
    ("not", [ Bool ], Bool);
    ("xor", [ Bool; Bool ], Bool);
    ("(+)", [ n; n ], n);
    ("(-)", [ n; n ], n);
    ("negate", [ n ], n);
    ("abs", [ n ], n);
    ("clamp", [ n; n; n ], n);
    ("curried", [ n; n; n ], n);
    ("toFloat", [ Int ], Float);
    ("(/)", [ Float; Float ], Float);
    ("sqrt", [ Float ], Float);
    ("round", [ Float ], Int);
    ("floor", [ Float ], Int);
    ("ceiling", [ Float ], Int);
    ("truncate", [ Float ], Int);
    ("isNaN", [ Float ], Bool);
    ("modBy 7", [ Int ], Int);
    ("remainderBy 5", [ Int ], Int);
    ("(//)", [ Int; Int ], Int);
    ("isEven", [ Int ], Bool);
    ("isOdd", [ Int ], Bool);
    ("Tuple.pair", [ a; b ], Pair (a, b));
    ("Tuple.first", [ Pair (a, b) ], a);
    ("Tuple.second", [ Pair (a, b) ], b);
    ("Tuple.mapFirst", [ a --> c; Pair (a, b) ], Pair (c, b));
    ("Tuple.mapSecond", [ b --> c; Pair (a, b) ], Pair (a, c));
    ("Tuple.mapBoth", [ a --> c; b --> Any "d"; Pair (a, b) ], Pair (c, Any "d"));
    ("swap", [ Pair (a, b) ], Pair (b, a));
    ("Char.toCode", [ Char ], Int);
    ("Char.toUpper", [ Char ], Char);
    ("Char.isAlpha", [ Char ], Bool);
    ("Char.isDigit", [ Char ], Bool);
    ("String.fromChar", [ Char ], Text);
    ("String.toList", [ Text ], List Char);
    ("String.fromList", [ List Char ], Text);
    ("String.length", [ Text ], Int);
    ("String.reverse", [ Text ], Text);
    ("String.toUpper", [ Text ], Text);
    ("String.append", [ Text; Text ], Text);
    ("String.concat", [ List Text ], Text);
    ("String.join", [ Text; List Text ], Text);
    ("String.split", [ Text; Text ], List Text);
    ("String.words", [ Text ], List Text);
    ("String.lines", [ Text ], List Text);
    ("String.trim", [ Text ], Text);
    ("String.contains", [ Text; Text ], Bool);
    ("String.startsWith", [ Text; Text ], Bool);
    ("String.endsWith", [ Text; Text ], Bool);
    ("String.indexes", [ Text; Text ], List Int);
    ("String.replace", [ Text; Text; Text ], Text);
    ("String.left", [ Int; Text ], Text);
    ("String.right", [ Int; Text ], Text);
    ("String.dropLeft", [ Int; Text ], Text);
    ("String.dropRight", [ Int; Text ], Text);
    ("String.slice", [ Int; Int; Text ], Text);
    ("String.fromInt", [ Int ], Text);
    ("String.fromFloat", [ Float ], Text);
    ("String.toInt", [ Text ], Maybe Int);
    ("String.toFloat", [ Text ], Maybe Float);
    ("String.uncons", [ Text ], Maybe (Pair (Char, Text)));
    ("String.cons", [ Char; Text ], Text);
    ("String.map", [ Char --> Char; Text ], Text);
    ("String.filter", [ Char --> Bool; Text ], Text);
    ("String.foldl", [ Char --> (b --> b); b; Text ], b);
    ("String.any", [ Char --> Bool; Text ], Bool);
    ("String.padLeft 4", [ Char; Text ], Text);
    ("String.padRight 4", [ Char; Text ], Text);
    ("String.pad 5", [ Char; Text ], Text);
    ("String.repeat 2", [ Text ], Text);
    ("List.map", [ a --> b; List a ], List b);
    ("List.indexedMap", [ Int --> (a --> b); List a ], List b);
    ("List.map2", [ a --> (b --> c); List a; List b ], List c);
    ("List.filter", [ a --> Bool; List a ], List a);
    ("List.filterMap", [ a --> Maybe b; List a ], List b);
    ("List.concatMap", [ a --> List b; List a ], List b);
    ("List.foldl", [ a --> (b --> b); b; List a ], b);
    ("List.foldr", [ a --> (b --> b); b; List a ], b);
    ("List.all", [ a --> Bool; List a ], Bool);
    ("List.any", [ a --> Bool; List a ], Bool);
    ("List.member", [ a; List a ], Bool);
    ("List.length", [ List a ], Int);
    ("List.reverse", [ List a ], List a);
    ("List.head", [ List a ], Maybe a);
    ("List.tail", [ List a ], Maybe (List a));
    ("List.take 2", [ List a ], List a);
    ("List.drop 1", [ List a ], List a);
    ("List.sum", [ List n ], n);
    ("List.product", [ List Int ], Int);
    ("List.maximum", [ List k ], Maybe k);
    ("List.minimum", [ List k ], Maybe k);
    ("List.sort", [ List k ], List k);
    ("List.sortBy", [ a --> k; List a ], List a);
    ("List.sortWith", [ a --> (a --> Order); List a ], List a);
    ("List.partition", [ a --> Bool; List a ], Pair (List a, List a));
    ("List.unzip", [ List (Pair (a, b)) ], Pair (List a, List b));
    ("List.intersperse", [ a; List a ], List a);
    ("List.concat", [ List (List a) ], List a);
    ("List.append", [ List a; List a ], List a);
    ("List.singleton", [ a ], List a);
    ("List.repeat 2", [ a ], List a);
    ("List.range 1 << modBy 6", [ Int ], List Int);
    ("count", [ a --> Bool; List a ], Int);
    ("smallest", [ k; List k ], k);
    ("Maybe.map", [ a --> b; Maybe a ], Maybe b);
    ("Maybe.map2", [ a --> (b --> c); Maybe a; Maybe b ], Maybe c);
    ("Maybe.andThen", [ a --> Maybe b; Maybe a ], Maybe b);
    ("Maybe.withDefault", [ a; Maybe a ], a);
    ("Result.map", [ a --> b; Outcome (c, a) ], Outcome (c, b));
    ("Result.mapError", [ c --> b; Outcome (c, a) ], Outcome (b, a));
    ("Result.andThen", [ a --> Outcome (c, b); Outcome (c, a) ], Outcome (c, b));
    ("Result.withDefault", [ a; Outcome (c, a) ], a);
    ("Result.toMaybe", [ Outcome (c, a) ], Maybe a);
    ("Result.fromMaybe", [ c; Maybe a ], Outcome (c, a));
    ("Dict.fromList", [ List (Pair (k, a)) ], Dict (k, a));
    ("Dict.toList", [ Dict (k, a) ], List (Pair (k, a)));
    ("Dict.insert", [ k; a; Dict (k, a) ], Dict (k, a));
    ("Dict.remove", [ k; Dict (k, a) ], Dict (k, a));
    ("Dict.get", [ k; Dict (k, a) ], Maybe a);
    ("Dict.update", [ k; Maybe a --> Maybe a; Dict (k, a) ], Dict (k, a));
    ("Dict.keys", [ Dict (k, a) ], List k);
    ("Dict.values", [ Dict (k, a) ], List a);
    ("Dict.size", [ Dict (k, a) ], Int);
    ("Dict.member", [ k; Dict (k, a) ], Bool);
    ("Dict.map", [ k --> (a --> b); Dict (k, a) ], Dict (k, b));
    ("Dict.filter", [ k --> (a --> Bool); Dict (k, a) ], Dict (k, a));
    ("Dict.foldl", [ k --> (a --> (b --> b)); b; Dict (k, a) ], b);
    ("Dict.union", [ Dict (k, a); Dict (k, a) ], Dict (k, a));
    ("Dict.diff", [ Dict (k, a); Dict (k, b) ], Dict (k, a));
    ("Dict.partition", [ k --> (a --> Bool); Dict (k, a) ], Pair (Dict (k, a), Dict (k, a)));
    ("Set.fromList", [ List k ], Set k);
    ("Set.toList", [ Set k ], List k);
    ("Set.insert", [ k; Set k ], Set k);
    ("Set.union", [ Set k; Set k ], Set k);
    ("Set.intersect", [ Set k; Set k ], Set k);
    ("Set.map", [ k --> j; Set k ], Set j);
    ("Set.member", [ k; Set k ], Bool);
    ("Array.fromList", [ List a ], Array a);
    ("Array.toList", [ Array a ], List a);
    ("Array.push", [ a; Array a ], Array a);
    ("Array.get", [ Int; Array a ], Maybe a);
    ("Array.set", [ Int; a; Array a ], Array a);
    ("Array.slice", [ Int; Int; Array a ], Array a);
    ("Array.map", [ a --> b; Array a ], Array b);
    ("Array.append", [ Array a; Array a ], Array a);
    ("Array.toIndexedList", [ Array a ], List (Pair (Int, a)));
    ("grow", [ k; Tree k ], Tree k);
    ("mapTree", [ a --> b; Tree a ], Tree b);
    ("foldTree", [ a --> (b --> b); b; Tree a ], b);
    ("Node", [ Tree a; a; Tree a ], Tree a);
    ("bump", [ Card ], Card);
    ("renamed", [ Text; Card ], Card);
    ("Card", [ Int; Text ], Card);
    (".a", [ Card ], Int);
    (".b", [ Card ], Text);
    ("twice", [ a --> a; a ], a);
    ("(++)", [ Text; Text ], Text);
    ("(++)", [ List a; List a ], List a);
    ("(::)", [ a; List a ], List a);
  ]

let rec comparable typ =
  match typ with
  | Int | Float | Char | Text -> Some typ
  | List item -> Option.map (Fun.const typ) (comparable item)
  | Pair (one, other) -> Option.bind (comparable one) (fun _ -> Option.map (Fun.const typ) (comparable other))
  | Bool | Order | Card | Maybe _ | Outcome _ | Dict _ | Set _ | Array _ | Tree _ | Function _ | Any _
  | Comparable _ | Number _ ->
      None

let rec equatable typ =
  match typ with
  | Function _ -> None
  | Int | Float | Bool | Char | Text | Order | Card | Any _ | Comparable _ | Number _ -> Some typ
  | List item | Maybe item | Set item | Array item | Tree item ->
      Option.map (Fun.const typ) (equatable item)
  | Outcome (one, other) | Pair (one, other) | Dict (one, other) ->
      Option.bind (equatable one) (fun _ -> Option.map (Fun.const typ) (equatable other))

let rec matched found wanted typ =
  let bound name accepted =
    match (List.assoc_opt name found, accepted) with
    | Some held, _ -> if held = typ then Some found else None
    | None, Some _ -> Some ((name, typ) :: found)
    | None, None -> None
  in
  let both one other = Option.bind (matched found (fst one) (snd one)) (fun found -> matched found (fst other) (snd other)) in
  match (wanted, typ) with
  | Any name, _ -> bound name (equatable typ)
  | Comparable name, _ -> bound name (comparable typ)
  | Number name, (Int | Float) -> bound name (Some typ)
  | List one, List other | Maybe one, Maybe other | Set one, Set other | Array one, Array other
  | Tree one, Tree other ->
      matched found one other
  | Outcome (one, other), Outcome (left, right)
  | Pair (one, other), Pair (left, right)
  | Dict (one, other), Dict (left, right)
  | Function (one, other), Function (left, right) ->
      both (one, left) (other, right)
  | (Int | Float | Bool | Char | Text | Order | Card), _ when wanted = typ -> Some found
  | ( ( Int | Float | Bool | Char | Text | Order | Card | Number _ | List _ | Maybe _ | Set _ | Array _
      | Tree _ | Outcome _ | Pair _ | Dict _ | Function _ ),
      _ ) ->
      None

let rec replaced found typ =
  let self = replaced found in
  match typ with
  | Any name | Comparable name | Number name -> List.assoc name found
  | Int | Float | Bool | Char | Text | Order | Card -> typ
  | List item -> List (self item)
  | Maybe item -> Maybe (self item)
  | Set item -> Set (self item)
  | Array item -> Array (self item)
  | Tree item -> Tree (self item)
  | Outcome (one, other) -> Outcome (self one, self other)
  | Pair (one, other) -> Pair (self one, self other)
  | Dict (one, other) -> Dict (self one, self other)
  | Function (one, other) -> Function (self one, self other)

let rec variables typ =
  match typ with
  | Any _ | Comparable _ | Number _ -> [ typ ]
  | Int | Float | Bool | Char | Text | Order | Card -> []
  | List item | Maybe item | Set item | Array item | Tree item -> variables item
  | Outcome (one, other) | Pair (one, other) | Dict (one, other) | Function (one, other) ->
      variables one @ variables other

let gen_comparable =
  Gen.oneof_weighted
    [
      (4, Gen.return Int); (3, Gen.return Text); (1, Gen.return Char); (1, Gen.return Float);
      (1, Gen.return (Pair (Int, Text))); (1, Gen.return (List Int));
    ]

let rec gen_typ depth =
  let base = Gen.oneof_list [ Int; Int; Text; Text; Float; Bool; Char; Order; Card ] in
  if depth <= 0 then base
  else
    let inner = gen_typ (depth - 1) in
    Gen.oneof_weighted
      [
        (5, base);
        (2, Gen.map (fun item -> List item) inner);
        (1, Gen.map (fun item -> Maybe item) inner);
        (1, Gen.map (fun item -> Array item) inner);
        (1, Gen.map (fun item -> Tree item) inner);
        (1, Gen.map (fun item -> Set item) gen_comparable);
        (1, Gen.map2 (fun one other -> Pair (one, other)) inner inner);
        (1, Gen.map2 (fun one other -> Outcome (one, other)) (gen_typ 0) inner);
        (1, Gen.map2 (fun one other -> Dict (one, other)) gen_comparable inner);
      ]

let word names = Printf.sprintf "x%d" (List.length names)

let rec gen_term indent scope typ size : string Gen.t =
  let self scope typ size = Gen.delay (fun () -> gen_term (indent + 4) scope typ size) in
  let list items = Gen.map (fun items -> "[ " ^ String.concat ", " items ^ " ]") items in
  let half = size / 2 in
  let atom =
    match typ with
    | Int -> Gen.oneof_weighted [ (5, Gen.map string_of_int (Gen.int_range 0 9)); (1, Gen.return "(-3)"); (1, Gen.return "0x1F") ]
    | Float -> Gen.oneof_list [ "0.5"; "2.25"; "3"; "(-1.5)"; "1.0e3"; "0.1"; "1.0e-7"; "1.0e21" ]
    | Bool -> Gen.oneof_list [ "True"; "False" ]
    | Char -> Gen.oneof_list [ "'a'"; "'Z'"; "'7'"; "'é'"; "'😀'"; "'\\n'"; "'\\''"; "'\"'"; "' '" ]
    | Text ->
        Gen.oneof_list
          [ "\"\""; "\"ab\""; "\"a b\""; "\"12\""; "\"-7\""; "\"1.5\""; "\"é😀\""; "\"q\\\"\\\\\""; "\"l\\nm\""; "\"\"\"x\"y\"\"\""; "\"b\""; "\" \"" ]
    | Order -> Gen.oneof_list [ "LT"; "EQ"; "GT" ]
    | Card -> Gen.map2 (fun a b -> Printf.sprintf "{ a = %s, b = %s }" a b) (self scope Int half) (self scope Text half)
    | List item -> list (Gen.list_size (Gen.int_range 0 3) (self scope item (size / 3)))
    | Maybe item -> Gen.oneof [ Gen.return "Nothing"; Gen.map (Printf.sprintf "(Just %s)") (self scope item half) ]
    | Outcome (one, other) ->
        Gen.oneof
          [ Gen.map (Printf.sprintf "(Err %s)") (self scope one half); Gen.map (Printf.sprintf "(Ok %s)") (self scope other half) ]
    | Pair (one, other) -> Gen.map2 (Printf.sprintf "( %s, %s )") (self scope one half) (self scope other half)
    | Dict (key, held) ->
        Gen.map (Printf.sprintf "(Dict.fromList %s)")
          (list (Gen.list_size (Gen.int_range 0 3) (self scope (Pair (key, held)) (size / 3))))
    | Set item -> Gen.map (Printf.sprintf "(Set.fromList %s)") (list (Gen.list_size (Gen.int_range 0 3) (self scope item (size / 3))))
    | Array item -> Gen.map (Printf.sprintf "(Array.fromList %s)") (list (Gen.list_size (Gen.int_range 0 3) (self scope item (size / 3))))
    | Tree item -> Gen.oneof [ Gen.return "Leaf"; Gen.map (Printf.sprintf "(Node Leaf %s Leaf)") (self scope item half) ]
    | Function (from, into) ->
        let name = word scope in
        Gen.map (Printf.sprintf "(\\%s -> %s)" name) (self ((name, from) :: scope) into half)
    | Any _ | Comparable _ | Number _ -> Gen.return "()"
  in
  let held = List.filter_map (fun (name, found) -> if found = typ then Some (Gen.return name) else None) scope in
  let leaf = Gen.oneof ((atom :: held) @ held) in
  if size <= 0 then leaf
  else
    let filled found typs =
      List.fold_left
        (fun built variable ->
          Gen.bind built (fun found ->
              let extend name gen =
                if List.mem_assoc name found then Gen.return found
                else Gen.map (fun typ -> (name, typ) :: found) gen
              in
              match variable with
              | Any name -> extend name (gen_typ 1)
              | Comparable name -> extend name gen_comparable
              | Number name -> extend name (Gen.oneof_list [ Int; Float ])
              | Int | Float | Bool | Char | Text | Order | Card | List _ | Maybe _ | Set _ | Array _
              | Tree _ | Outcome _ | Pair _ | Dict _ | Function _ ->
                  Gen.return found))
        (Gen.return found)
        (List.concat_map variables typs)
    in
    let calls =
      List.filter_map
        (fun (name, parameters, result) ->
          Option.map (fun found -> (name, parameters, found)) (matched [] result typ))
        functions
    in
    let call () =
      Gen.bind (Gen.oneof_list calls) (fun (name, parameters, found) ->
          Gen.bind (filled found parameters) (fun found ->
              let typs = List.map (replaced found) parameters in
              let share = size / Int.max 1 (List.length typs) in
              Gen.map2
                (fun arguments shape ->
                  let head = if String.contains name ' ' then "(" ^ name ^ ")" else name in
                  let plain = "(" ^ String.concat " " (head :: arguments) ^ ")" in
                  match (List.rev arguments, shape) with
                  | last :: earlier, `Piped ->
                      Printf.sprintf "(%s |> %s)" last (String.concat " " (head :: List.rev earlier))
                  | last :: earlier, `Fed ->
                      Printf.sprintf "(%s <| %s)" (String.concat " " (head :: List.rev earlier)) last
                  | _, (`Plain | `Piped | `Fed) -> plain)
                (Gen.flatten_list (List.map (fun typ -> self scope typ share) typs))
                (Gen.oneof_list [ `Plain; `Plain; `Piped; `Fed ])))
    in
    let one = word scope in
    let two = word ((one, Int) :: scope) in
    let three = word ((two, Int) :: (one, Int) :: scope) in
    let within names = List.fold_left (fun scope held -> held :: scope) scope names in
    let choice =
      Gen.map3 (Printf.sprintf "(if %s then %s else %s)") (self scope Bool half) (self scope typ half) (self scope typ half)
    in
    let bound =
      Gen.bind (gen_typ 1) (fun held ->
          Gen.map2
            (fun value rest -> Printf.sprintf "((\\%s -> %s) %s)" one rest value)
            (self scope held half)
            (self (within [ (one, held) ]) typ half))
    in
    let line = "\n" ^ String.make (indent + 4) ' ' in
    let short = "\n" ^ String.make (indent + 2) ' ' in
    let local =
      Gen.bind (gen_typ 1) (fun kept ->
          Gen.map3
            (fun value rest shape ->
              let definitions =
                match shape with
                | `Plain -> Printf.sprintf "%s = %s" one value
                | `Polymorphic ->
                    Printf.sprintf "%s = Tuple.second ( keep%s 1, keep%s %s )%skeep%s held = held" one one one value
                      line one
              in
              Printf.sprintf "(%slet%s%s%sin%s%s)" short line definitions short short rest)
            (self (within [ ("model", Int); (one, Any one) ]) kept half)
            (self (within [ (one, kept) ]) typ half)
            (Gen.oneof_list [ `Plain; `Polymorphic ]))
    in
    let split =
      Gen.bind (gen_typ 1) (fun item ->
          let body names = self (within names) typ half in
          let subject, branches =
            match item with
            | Maybe held -> (item, [ ("Just " ^ one, [ (one, held) ]); ("Nothing", []) ])
            | List held ->
                ( item,
                  [
                    ("[]", []);
                    (Printf.sprintf "[ %s ]" one, [ (one, held) ]);
                    (Printf.sprintf "%s :: %s :: %s" one two three, [ (one, held); (two, held); (three, item) ]);
                  ] )
            | Outcome (left, right) -> (item, [ ("Err " ^ one, [ (one, left) ]); ("Ok " ^ one, [ (one, right) ]) ])
            | Pair (left, right) -> (item, [ (Printf.sprintf "( %s, %s )" one two, [ (one, left); (two, right) ]) ])
            | Tree held ->
                ( item,
                  [
                    ("Leaf", []);
                    (Printf.sprintf "Node Leaf %s _" one, [ (one, held) ]);
                    (Printf.sprintf "Node (Node _ %s _) _ %s" one two, [ (one, held); (two, item) ]);
                  ] )
            | Order -> (item, [ ("LT", []); ("EQ", []); ("GT", []) ])
            | Card -> (item, [ (Printf.sprintf "({ a } as %s)" one, [ ("a", Int); (one, Card) ]) ])
            | Char -> (item, [ ("'a'", []); ("'😀'", []); (one, [ (one, Char) ]) ])
            | Text -> (item, [ ("\"ab\"", []); ("\"\"", []); (one, [ (one, Text) ]) ])
            | Int -> (item, [ ("0", []); ("3", []); (one, [ (one, Int) ]) ])
            | Float | Bool | Dict _ | Set _ | Array _ | Function _ | Any _ | Comparable _ | Number _ ->
                (item, [ (one, [ (one, item) ]) ])
          in
          Gen.map2
            (fun subject branches -> Printf.sprintf "(case %s of%s)" subject (String.concat "" branches))
            (self scope subject half)
            (Gen.flatten_list
               (List.map
                  (fun (pattern, names) ->
                    Gen.map (fun inside -> line ^ pattern ^ " -> " ^ inside) (body names))
                  branches)))
    in
    Gen.oneof_weighted
      ([ (1, leaf); (1, choice); (1, bound); (1, local) ]
      @ (if List.mem_assoc "a" scope then [] else [ (1, split) ])
      @ if calls = [] then [] else [ (8, Gen.delay call) ])

let rec shown typ =
  let one name item = Printf.sprintf "(%s %s)" name (shown item) in
  let two name left right = Printf.sprintf "(%s %s %s)" name (shown left) (shown right) in
  match typ with
  | Int -> "String.fromInt"
  | Float -> "String.fromFloat"
  | Bool -> "showBool"
  | Char -> "String.fromChar"
  | Text -> "identity"
  | Order -> "showOrder"
  | Card -> "showCard"
  | List item -> one "showList" item
  | Maybe item -> one "showMaybe" item
  | Tree item -> one "showTree" item
  | Outcome (left, right) -> two "showOutcome" left right
  | Pair (left, right) -> two "showPair" left right
  | Dict (key, held) -> Printf.sprintf "(Dict.toList >> %s)" (shown (List (Pair (key, held))))
  | Set item -> Printf.sprintf "(Set.toList >> %s)" (shown (List item))
  | Array item -> Printf.sprintf "(Array.toList >> %s)" (shown (List item))
  | Function _ | Any _ | Comparable _ | Number _ -> "(always \"?\")"

let imports = "import Array exposing (Array)\nimport Dict exposing (Dict)\nimport Set exposing (Set)\n"

let gen_answers =
  Gen.map
    (fun answers ->
      Printf.sprintf "answers : Int -> String\nanswers model =\n    String.join \"|\"\n        [ %s\n        ]\n"
        (String.concat "\n        , " answers))
    (Gen.list_size (Gen.int_range 1 4)
       (Gen.bind (gen_typ 2) (fun typ ->
            Gen.bind (Gen.int_range 2 24) (fun size ->
                Gen.map
                  (Printf.sprintf "%s %s" (shown typ))
                  (gen_term 12 [ ("model", Int) ] typ size)))))

let source answers =
  Printf.sprintf "module Answers exposing (answers)\n\n%s\n\n%s\n\n%s" imports prelude answers

let gen_source = Gen.map source gen_answers
