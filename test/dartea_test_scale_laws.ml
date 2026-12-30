open QCheck2

(** What is done to one number. Every answer stays small enough for exact doubles. *)
type change =
  | Affine of int * int
  | Xor of int
  | Divide of int
  | Remainder of int
  | Shift_left of int
  | Shift_right of int
  | Shift_right_filled of int
  | Complement

type order = Ascending | Descending | By_remainder of int

type step =
  | Map of change
  | Indexed_map of change
  | Keep of int
  | Push of int list
  | Set of int * int
  | Append of int
  | Prepend of int
  | Slice of int * int
  | Through_list
  | Through_pieces
  | Reverse
  | Sort of order
  | Scan
  | Zip_with_reverse of change
  | Rotate of int
  | Unique
  | Histogram of int
  | Own_loop of change

type program = { size : int; steps : step list; asked : int list }

let bound = 65521
let floored number divisor = ((number mod divisor) + divisor) mod divisor
let signed number = if number land 0xFFFFFFFF >= 0x80000000 then (number land 0xFFFFFFFF) - 0x100000000 else number land 0xFFFFFFFF

let changed change number =
  match change with
  | Affine (by, plus) -> floored ((number * by) + plus) bound
  | Xor other -> signed (number lxor other)
  | Divide by -> number / by
  | Remainder by -> number mod by
  | Shift_left by -> floored (signed (number lsl by)) bound
  | Shift_right by -> number asr by
  | Shift_right_filled by -> floored ((number land 0xFFFFFFFF) lsr by) bound
  | Complement -> lnot number

let written change shown =
  match change with
  | Affine (by, plus) -> Printf.sprintf "modBy %d (%s * %d + %d)" bound shown by plus
  | Xor other -> Printf.sprintf "Bitwise.xor %s %d" shown other
  | Divide by -> Printf.sprintf "%s // (%d)" shown by
  | Remainder by -> Printf.sprintf "remainderBy (%d) %s" by shown
  | Shift_left by -> Printf.sprintf "modBy %d (Bitwise.shiftLeftBy %d %s)" bound by shown
  | Shift_right by -> Printf.sprintf "Bitwise.shiftRightBy %d %s" by shown
  | Shift_right_filled by -> Printf.sprintf "modBy %d (Bitwise.shiftRightZfBy %d %s)" bound by shown
  | Complement -> Printf.sprintf "Bitwise.complement %s" shown

let gen_edge = Gen.oneof [ Gen.oneof_list [ 0; 1; 31; 32; 33; 63; 64; 65; 1023; 1024; 1025; 1055; 1056; 1057; 2048 ]; Gen.int_range 0 3000 ]
let gen_index = Gen.map2 (fun edge back -> match back with `Front -> edge | `Back -> -edge) gen_edge (Gen.oneof_list [ `Front; `Front; `Back ])
let gen_divisor = Gen.map2 (fun size sign -> size * sign) (Gen.int_range 1 40) (Gen.oneof_list [ 1; -1 ])

let gen_change =
  Gen.oneof
    [
      Gen.map2 (fun by plus -> Affine (by, plus)) (Gen.int_range 0 900) (Gen.int_range 0 900);
      Gen.map (fun other -> Xor other) (Gen.int_range 0 70000);
      Gen.map (fun by -> Divide by) gen_divisor;
      Gen.map (fun by -> Remainder by) gen_divisor;
      Gen.map (fun by -> Shift_left by) (Gen.int_range 0 20);
      Gen.map (fun by -> Shift_right by) (Gen.int_range 0 20);
      Gen.map (fun by -> Shift_right_filled by) (Gen.int_range 0 20);
      Gen.return Complement;
    ]

let gen_step =
  Gen.oneof
    [
      Gen.map (fun change -> Map change) gen_change;
      Gen.map (fun change -> Indexed_map change) gen_change;
      Gen.map (fun by -> Keep by) (Gen.int_range 2 9);
      Gen.map (fun items -> Push items) (Gen.list_size (Gen.int_range 1 40) (Gen.int_range (-9) 99));
      Gen.map2 (fun at value -> Set (at, value)) gen_index (Gen.int_range (-9) 99);
      Gen.map (fun count -> Append count) gen_edge;
      Gen.map (fun count -> Prepend count) gen_edge;
      Gen.map2 (fun from until -> Slice (from, until)) gen_index gen_index;
      Gen.map (fun from -> Slice (from, 200000)) gen_index;
      Gen.map (fun until -> Slice (0, until)) gen_index;
      Gen.oneof_list [ Through_list; Through_pieces; Reverse; Scan; Unique; Sort Ascending; Sort Descending ];
      Gen.map (fun by -> Sort (By_remainder by)) (Gen.int_range 2 9);
      Gen.map (fun change -> Zip_with_reverse change) gen_change;
      Gen.map (fun by -> Rotate by) gen_edge;
      Gen.map (fun by -> Histogram by) (Gen.int_range 1 2000);
      Gen.map (fun change -> Own_loop change) gen_change;
    ]

let gen_program =
  let gen_size = Gen.oneof_weighted [ (6, gen_edge); (2, Gen.oneof_list [ 32767; 32768; 32769; 33792; 33825 ]); (1, Gen.return 100000) ] in
  Gen.map3
    (fun size steps asked -> { size; steps; asked })
    gen_size
    (Gen.list_size (Gen.int_range 1 9) gen_step)
    (Gen.list_size (Gen.int_range 1 4) gen_index)

let start size = List.init size (fun at -> floored ((at * 7919) + 13) bound - 30000)

let sliced from until items =
  let length = List.length items in
  let place at = if at < 0 then Int.max 0 (length + at) else Int.min at length in
  let from = place from and until = place until in
  if from >= until then [] else List.take (until - from) (List.drop from items)

let ordered order =
  match order with
  | Ascending -> List.stable_sort Int.compare
  | Descending -> List.stable_sort (fun one other -> Int.compare other one)
  | By_remainder by -> List.stable_sort (fun one other -> Int.compare (floored one by) (floored other by))

let after items step =
  match step with
  | Map change | Own_loop change -> List.map (changed change) items
  | Indexed_map change -> List.mapi (fun at item -> changed change (item + at)) items
  | Keep by -> List.filter (fun item -> floored item by <> 0) items
  | Push more -> items @ more
  | Set (at, value) -> List.mapi (fun place item -> if Int.equal place at then value else item) items
  | Append count -> items @ start count
  | Prepend count -> start count @ items
  | Slice (from, until) -> sliced from until items
  | Through_list | Through_pieces -> items
  | Reverse -> List.rev items
  | Sort order -> ordered order items
  | Scan ->
      List.fold_left_map
        (fun sum item ->
          let sum = floored (sum + item) bound in
          (sum, sum))
        0 items
      |> snd
  | Zip_with_reverse change -> List.map2 (fun one other -> changed change (one - other)) items (List.rev items)
  | Rotate by -> List.drop (Int.min by (List.length items)) items @ List.take by items
  | Unique -> List.sort_uniq Int.compare items
  | Histogram by ->
      let counts = Hashtbl.create 64 in
      List.iter
        (fun item ->
          let key = floored item by in
          Hashtbl.replace counts key (1 + Option.value ~default:0 (Hashtbl.find_opt counts key)))
        items;
      Hashtbl.to_seq counts |> List.of_seq
      |> List.sort (fun (one, _) (other, _) -> Int.compare one other)
      |> List.concat_map (fun (key, count) -> [ key; count ])

let elm_step step =
  match step with
  | Map change -> Printf.sprintf "Array.map (\\item -> %s)" (written change "item")
  | Indexed_map change -> Printf.sprintf "Array.indexedMap (\\at item -> %s)" (written change "(item + at)")
  | Keep by -> Printf.sprintf "Array.filter (\\item -> modBy %d item /= 0)" by
  | Push more ->
      Printf.sprintf "(\\items -> List.foldl Array.push items [ %s ])" (String.concat ", " (List.map string_of_int more))
  | Set (at, value) -> Printf.sprintf "Array.set (%d) (%d)" at value
  | Append count -> Printf.sprintf "(\\items -> Array.append items (start %d))" count
  | Prepend count -> Printf.sprintf "Array.append (start %d)" count
  | Slice (from, until) -> Printf.sprintf "Array.slice (%d) (%d)" from until
  | Through_list -> "(Array.toList >> Array.fromList)"
  | Through_pieces -> "pieces"
  | Reverse -> "listed List.reverse"
  | Sort Ascending -> "listed List.sort"
  | Sort Descending -> "listed (List.sortWith (\\one other -> compare other one))"
  | Sort (By_remainder by) -> Printf.sprintf "listed (List.sortBy (modBy %d))" by
  | Scan -> "scan"
  | Zip_with_reverse change ->
      Printf.sprintf "listed (\\items -> List.map2 (\\one other -> %s) items (List.reverse items))" (written change "(one - other)")
  | Rotate by -> Printf.sprintf "rotate %d" by
  | Unique -> "(Array.foldl Set.insert Set.empty >> Set.toList >> Array.fromList)"
  | Histogram by -> Printf.sprintf "histogram %d" by
  | Own_loop change -> Printf.sprintf "loop (\\item -> %s) 0" (written change "item")

let source { size; steps; asked } =
  Printf.sprintf
    {|module Answers exposing (answers)

import Array exposing (Array)
import Bitwise
import Dict
import Set


start : Int -> Array Int
start count =
    Array.initialize count (\at -> modBy %d (at * 7919 + 13) - 30000)


listed : (List Int -> List Int) -> Array Int -> Array Int
listed change items =
    Array.fromList (change (Array.toList items))


pieces : Array Int -> Array Int
pieces items =
    List.range 0 (Array.length items // 700)
        |> List.map (\at -> Array.slice (at * 700) (at * 700 + 700) items)
        |> List.foldl (\piece whole -> Array.append whole piece) Array.empty


scan : Array Int -> Array Int
scan items =
    Array.foldl
        (\item ( sum, seen ) ->
            let
                next =
                    modBy %d (sum + item)
            in
            ( next, Array.push next seen )
        )
        ( 0, Array.empty )
        items
        |> Tuple.second


rotate : Int -> Array Int -> Array Int
rotate by items =
    Array.append (Array.slice by (Array.length items) items) (Array.slice 0 by items)


histogram : Int -> Array Int -> Array Int
histogram by items =
    Array.foldl (\item -> Dict.update (modBy by item) (Maybe.withDefault 0 >> (+) 1 >> Just)) Dict.empty items
        |> Dict.toList
        |> List.concatMap (\( key, count ) -> [ key, count ])
        |> Array.fromList


loop : (Int -> Int) -> Int -> Array Int -> Array Int
loop change at items =
    case Array.get at items of
        Just item ->
            loop change (at + 1) (Array.set at (change item) items)

        Nothing ->
            items


digest : Int -> Int -> Int
digest item seen =
    modBy 1000003 (seen * 31 + item + 5000000000)


described : Array Int -> String
described items =
    String.join " "
        [ String.fromInt (Array.length items)
        , String.fromInt (Array.foldl digest 7 items)
        , String.fromInt (Array.foldr digest 7 items)
        , String.fromInt (List.foldl digest 7 (Array.toList items))
        , if items == Array.fromList (Array.toList items) then "same" else "other"
        , if Array.push 1 items == Array.push 2 items then "same" else "other"
        , String.join "," (List.map (\at -> Maybe.withDefault "none" (Maybe.map String.fromInt (Array.get at items))) [ %s ])
        , Debug.toString (Array.slice -3 (Array.length items) items)
        ]


answers : Int -> String
answers _ =
    String.join "|"
        (List.map described
            (List.foldl (\step ( last, seen ) -> ( step last, step last :: seen )) ( start %d, [] )
                [ %s
                ]
                |> Tuple.second
            )
        )
|}
    bound bound
    (String.concat ", " (List.map (Printf.sprintf "(%d)") asked))
    size
    (String.concat "\n                , " (List.map elm_step steps))

let wanted { size; steps; asked } =
  let digest seen item = floored ((seen * 31) + item + 5000000000) 1000003 in
  let described items =
    let front = List.fold_left digest 7 items in
    let get at = if at < 0 then "none" else Option.fold ~none:"none" ~some:string_of_int (List.nth_opt items at) in
    Printf.sprintf "%d %d %d %d same other %s Array.fromList [%s]" (List.length items) front
      (List.fold_left digest 7 (List.rev items))
      front
      (String.concat "," (List.map get asked))
      (String.concat "," (List.map string_of_int (sliced (-3) (List.length items) items)))
  in
  let _, seen =
    List.fold_left
      (fun (last, seen) step ->
        let next = after last step in
        (next, next :: seen))
      (start size, []) steps
  in
  String.concat "|" (List.map described seen)

(** What a place of a case asks of its number. *)
type pattern = Any | Exactly of int | Just_any | Just_exactly of int | Nothing_there

type column = Number | Optional

(** What a branch does next. *)
type ending = Step of int | Stop of int | Step_when_even of int * int

(** Where the answer of the case goes. *)
type position = Last | Bound_first

type walk = { columns : column list; clauses : (pattern list * ending) list; position : position; turns : int }

let fits pattern number =
  match pattern with
  | Any -> true
  | Exactly wanted | Just_exactly wanted -> Int.equal wanted number
  | Just_any -> number > 0
  | Nothing_there -> Int.equal number 0

let gen_walk =
  let reachable columns clauses =
    let every = List.fold_right (fun _ rows -> List.concat_map (fun row -> List.init 4 (fun number -> number :: row)) rows) columns [ [] ] in
    List.fold_left_map
      (fun left ((patterns, _) as clause) ->
        let taken, left = List.partition (List.for_all2 fits patterns) left in
        (left, if List.is_empty taken then None else Some clause))
      every clauses
    |> snd |> List.filter_map Fun.id
  in
  let gen_pattern column =
    match column with
    | Number -> Gen.oneof_weighted [ (2, Gen.return Any); (3, Gen.map (fun number -> Exactly number) (Gen.int_range 0 2)) ]
    | Optional ->
        Gen.oneof_weighted
          [
            (2, Gen.return Any);
            (3, Gen.map (fun number -> Just_exactly number) (Gen.int_range 1 2));
            (1, Gen.return Just_any);
            (1, Gen.return Nothing_there);
          ]
  in
  let gen_ending =
    Gen.oneof_weighted
      [
        (6, Gen.map (fun plus -> Step plus) (Gen.int_range 0 99));
        (1, Gen.map (fun plus -> Stop plus) (Gen.int_range 0 99));
        (2, Gen.map2 (fun even odd -> Step_when_even (even, odd)) (Gen.int_range 0 99) (Gen.int_range 0 99));
      ]
  in
  let gen_clauses columns =
    Gen.map2
      (fun clauses last -> reachable columns (clauses @ [ (List.map (fun _ -> Any) columns, last) ]))
      (Gen.list_size (Gen.int_range 1 6) (Gen.pair (Gen.flatten_list (List.map gen_pattern columns)) gen_ending))
      (Gen.map (fun plus -> Step plus) (Gen.int_range 0 99))
  in
  Gen.bind (Gen.list_size (Gen.int_range 2 3) (Gen.oneof_list [ Number; Optional ])) (fun columns ->
      Gen.map3
        (fun clauses position turns -> { columns; clauses; position; turns })
        (gen_clauses columns)
        (Gen.oneof_list [ Last; Bound_first ])
        (Gen.oneof_list [ 5; 60; 150000 ]))

let walk_source { columns; clauses; position; turns } =
  let looked at column =
    let digit = Printf.sprintf "modBy 3 (seen // %d + left)" (at + 1) in
    match column with
    | Number -> digit
    | Optional -> Printf.sprintf "(if %s == 0 then Nothing else Just (%s))" digit digit
  in
  let pattern = function
    | Any -> "_"
    | Exactly number -> string_of_int number
    | Just_any -> "Just _"
    | Just_exactly number -> Printf.sprintf "Just %d" number
    | Nothing_there -> "Nothing"
  in
  let step plus =
    match position with
    | Last -> Printf.sprintf "walk (left - 1) (mixed seen %d)" plus
    | Bound_first -> Printf.sprintf "( left - 1, mixed seen %d )" plus
  in
  let ending = function
    | Step plus -> step plus
    | Stop plus -> begin
        match position with
        | Last -> Printf.sprintf "seen + %d" plus
        | Bound_first -> Printf.sprintf "( 0, seen + %d )" plus
      end
    | Step_when_even (even, odd) -> Printf.sprintf "if modBy 2 seen == 0 then %s else %s" (step even) (step odd)
  in
  let choice margin =
    let line = "\n" ^ String.make margin ' ' in
    Printf.sprintf "case ( %s ) of%s"
      (String.concat ", " (List.mapi looked columns))
      (String.concat ""
         (List.map
            (fun (patterns, last) ->
              Printf.sprintf "%s    ( %s ) ->%s        %s" line (String.concat ", " (List.map pattern patterns)) line (ending last))
            clauses))
  in
  Printf.sprintf
    {|module Answers exposing (answers)


mixed : Int -> Int -> Int
mixed seen plus =
    modBy 65521 (seen * 31 + plus)


walk : Int -> Int -> Int
walk left seen =
    if left <= 0 then
        seen

    else
        %s


answers : Int -> String
answers _ =
    String.fromInt (walk %d 7)
|}
    (match position with
    | Last -> choice 8
    | Bound_first ->
        Printf.sprintf "let\n            next =\n                %s\n        in\n        walk (Tuple.first next) (Tuple.second next)"
          (choice 16))
    turns

let walk_answer { columns; clauses; turns; _ } =
  let rec walk left seen =
    if left <= 0 then seen
    else
      let looked = List.mapi (fun at _ -> floored ((seen / (at + 1)) + left) 3) columns in
      let step plus = walk (left - 1) (floored ((seen * 31) + plus) bound) in
      match List.find (fun (patterns, _) -> List.for_all2 fits patterns looked) clauses |> snd with
      | Step plus -> step plus
      | Stop plus -> seen + plus
      | Step_when_even (even, odd) -> step (if Int.equal (seen mod 2) 0 then even else odd)
  in
  string_of_int (walk turns 7)

let gen_digits =
  Gen.map2 ( ^ )
    (Gen.oneof_list [ ""; ""; "-"; "+" ])
    (Gen.map (String.concat "")
       (Gen.list_size (Gen.int_range 0 30)
          (Gen.oneof_weighted [ (60, Gen.map string_of_int (Gen.int_range 0 9)); (1, Gen.oneof_list [ " "; "."; "e"; "-"; "٣" ]) ])))

let digits_source texts =
  Printf.sprintf
    {|module Answers exposing (answers)


answers : Int -> String
answers _ =
    [ %s ]
        |> List.map (String.toInt >> Maybe.map (modBy 1000003 >> String.fromInt) >> Maybe.withDefault "none")
        |> String.join ","
|}
    (String.concat ", " (List.map (Printf.sprintf "\"%s\"") texts))

let digits_answer texts =
  let number text =
    let rest =
      match text.[0] with
      | '+' | '-' -> String.sub text 1 (String.length text - 1)
      | _ | (exception Invalid_argument _) -> text
    in
    if String.equal rest "" || String.exists (fun letter -> letter < '0' || '9' < letter) rest then "none"
    else
      let total = String.fold_left (fun total digit -> Sys.opaque_identity (10. *. total) +. Float.of_int (Char.code digit) -. 48.) 0. rest in
      let left = Float.rem (if String.starts_with ~prefix:"-" text then -.total else total) 1000003. in
      Printf.sprintf "%.0f" (if left < 0. then left +. 1000003. else Float.abs left)
  in
  String.concat "," (List.map number texts)

(** A field of a constructor of the written type. *)
type field = Number_field | Text_field | Deeper | Deeper_in_list | Deeper_in_maybe | Deeper_in_record

type growth = { constructors : field Non_empty_list.t list; layers : int; changed : int option }

let gen_growth =
  let gen_plain = Gen.oneof_list [ Number_field; Text_field ] in
  let gen_deep = Gen.oneof_weighted [ (4, Gen.return Deeper); (1, Gen.oneof_list [ Deeper_in_list; Deeper_in_maybe; Deeper_in_record ]) ] in
  let gen_constructor =
    Gen.map3
      (fun before deep after ->
        match before with first :: rest -> Non_empty_list.(first :: (rest @ (deep :: after))) | [] -> Non_empty_list.(deep :: after))
      (Gen.list_size (Gen.int_range 0 2) gen_plain)
      gen_deep
      (Gen.list_size (Gen.int_range 0 2) (Gen.oneof [ gen_plain; gen_deep ]))
  in
  Gen.bind (Gen.oneof_list [ 3; 40; 100000 ]) (fun layers ->
      Gen.map2
        (fun constructors changed -> { constructors; layers; changed })
        (Gen.list_size (Gen.int_range 1 3) gen_constructor)
        (Gen.option (Gen.int_range 1 layers)))

let growth_source { constructors; layers; changed } =
  let typ = function
    | Number_field -> "Int"
    | Text_field -> "String"
    | Deeper -> "Own"
    | Deeper_in_list -> "(List Own)"
    | Deeper_in_maybe -> "(Maybe Own)"
    | Deeper_in_record -> "{ held : Own, at : Int }"
  in
  let holds_more = function
    | Number_field | Text_field -> false
    | Deeper | Deeper_in_list | Deeper_in_maybe | Deeper_in_record -> true
  in
  let declared = List.mapi (fun at fields -> Printf.sprintf "Layer%d %s" at (String.concat " " (List.map typ (Non_empty_list.to_list fields)))) constructors in
  let built at fields =
    let fields = Non_empty_list.to_list fields in
    let deep = List.filter_map Fun.id (List.mapi (fun place field -> if holds_more field then Some place else None) fields) in
    let value place field =
      let inside = if Int.equal place (List.nth deep (at mod List.length deep)) then "inner" else "End" in
      match field with
      | Number_field -> "mark"
      | Text_field -> "(String.fromInt mark)"
      | Deeper -> inside
      | Deeper_in_list -> Printf.sprintf "[ End, %s ]" inside
      | Deeper_in_maybe -> Printf.sprintf "(Just %s)" inside
      | Deeper_in_record -> Printf.sprintf "{ held = %s, at = mark }" inside
    in
    Printf.sprintf "Layer%d %s" at (String.concat " " (List.mapi value fields))
  in
  let last = List.length constructors - 1 in
  let choice at fields =
    Printf.sprintf "                %s ->\n                    %s" (if at = last then "_" else string_of_int at) (built at fields)
  in
  Printf.sprintf
    {|module Answers exposing (answers)


type Own
    = End
    | Marked
    | %s


grown : Int -> Int -> Own -> Own
grown left changed inner =
    if left <= 0 then
        inner

    else if left == changed then
        grown (left - 1) changed Marked

    else
        let
            mark =
                modBy 7 left
        in
        grown (left - 1)
            changed
            (case modBy %d left of
%s
            )


said : Bool -> String
said truth =
    if truth then
        "yes"

    else
        "no"


answers : Int -> String
answers _ =
    let
        one =
            grown %d 0 End

        other =
            grown %d %d End
    in
    String.join " " [ said (one == other), said (one /= other), said (one == one), said ([ other ] == [ one ]), said (( 1, one ) == ( 1, other )) ]
|}
    (String.concat "\n    | " declared)
    (List.length constructors)
    (String.concat "\n\n" (List.mapi choice constructors))
    layers layers
    (Option.value ~default:0 changed)

let growth_answer { changed; _ } = if Option.is_none changed then "yes no yes yes yes" else "no yes yes no no"

type list_step =
  | Add_each of int
  | Keep_multiples_not_of of int
  | Reverse
  | Sort_down
  | Sort_by_rest of int
  | Take of int
  | Drop of int
  | Twice_each
  | Join_itself
  | Copy_from_right
  | Number_them
  | Between of int
  | Zip_and_unzip
  | Part_and_join of int
  | With_neighbours of int  (** [map3] to [map5] over the list and its shorter tails. *)

type journey = { size : int; list_steps : list_step list }

let gen_journey =
  let digit = Gen.int_range 2 9 in
  let gen_step size =
    Gen.oneof
      [
        Gen.map (fun by -> Add_each by) digit; Gen.map (fun by -> Keep_multiples_not_of by) digit; Gen.return Reverse; Gen.return Sort_down;
        Gen.map (fun by -> Sort_by_rest by) digit; Gen.map (fun count -> Take count) (Gen.int_range (-2) (2 * size));
        Gen.map (fun count -> Drop count) (Gen.int_range (-2) size); Gen.return Twice_each; Gen.return Join_itself; Gen.return Copy_from_right;
        Gen.return Number_them; Gen.map (fun by -> Between by) digit; Gen.return Zip_and_unzip; Gen.map (fun by -> Part_and_join by) digit;
        Gen.map (fun lists -> With_neighbours lists) (Gen.int_range 3 5);
      ]
  in
  Gen.bind (Gen.oneof_list [ 0; 1; 7; 30000 ]) (fun size ->
      Gen.map (fun list_steps -> { size; list_steps }) (Gen.list_size (Gen.int_range 1 4) (gen_step size)))

let journey_source { size; list_steps } =
  let step = function
    | Add_each by -> Printf.sprintf "List.map ((+) %d)" by
    | Keep_multiples_not_of by -> Printf.sprintf "List.filter (\\n -> modBy %d n /= 0)" by
    | Reverse -> "List.reverse"
    | Sort_down -> "List.sortWith (\\a b -> compare b a)"
    | Sort_by_rest by -> Printf.sprintf "List.sortBy (modBy %d)" by
    | Take count -> Printf.sprintf "List.take (%d)" count
    | Drop count -> Printf.sprintf "List.drop (%d)" count
    | Twice_each -> "List.concatMap (\\n -> [ n, n + 1 ])"
    | Join_itself -> "(\\items -> items ++ items)"
    | Copy_from_right -> "List.foldr (::) []"
    | Number_them -> "List.indexedMap (\\at n -> modBy 1000 (at + n))"
    | Between by -> Printf.sprintf "List.intersperse %d" by
    | Zip_and_unzip -> "(\\items -> List.map2 Tuple.pair items (List.reverse items) |> List.unzip |> (\\( a, b ) -> List.map2 (-) a b))"
    | Part_and_join by -> Printf.sprintf "List.partition (\\n -> modBy %d n == 0) >> (\\( a, b ) -> List.concat [ b, a ])" by
    | With_neighbours 3 -> "(\\items -> List.map3 (\\a b c -> a - b + 2 * c) items (List.drop 1 items) (List.drop 2 items))"
    | With_neighbours 4 ->
        "(\\items -> List.map4 (\\a b c d -> a - b + 2 * c - d) items (List.drop 1 items) (List.drop 2 items) (List.drop 3 items))"
    | With_neighbours _ ->
        "(\\items -> List.map5 (\\a b c d e -> a - b + 2 * c - d + e) items (List.drop 1 items) (List.drop 2 items) (List.drop 3 items) (List.drop 4 items))"
  in
  Printf.sprintf
    {|module Answers exposing (answers)


answers : Int -> String
answers _ =
    let
        found =
            List.range 1 %d
                |> List.map (\n -> modBy 1009 (n * 17))
%s
    in
    [ List.length found
    , List.foldl (\n sum -> modBy 1000003 (sum * 31 + n)) 7 found
    , List.sum found
    , Maybe.withDefault 0 (List.maximum found)
    , Maybe.withDefault 0 (List.minimum found)
    ]
        |> List.map String.fromInt
        |> String.join " "
|}
    size
    (String.concat "\n" (List.map (fun one -> "                |> " ^ step one) list_steps))

let journey_answer { size; list_steps } =
  let modulo by n = ((n mod by) + by) mod by in
  let after items = function
    | Add_each by -> List.map (( + ) by) items
    | Keep_multiples_not_of by -> List.filter (fun n -> modulo by n <> 0) items
    | Reverse -> List.rev items
    | Sort_down -> List.stable_sort (fun a b -> Int.compare b a) items
    | Sort_by_rest by -> List.stable_sort (fun a b -> Int.compare (modulo by a) (modulo by b)) items
    | Take count -> List.filteri (fun at _ -> at < count) items
    | Drop count -> List.filteri (fun at _ -> at >= count) items
    | Twice_each -> List.concat_map (fun n -> [ n; n + 1 ]) items
    | Join_itself -> items @ items
    | Copy_from_right -> items
    | Number_them -> List.mapi (fun at n -> modulo 1000 (at + n)) items
    | Between by -> List.concat (List.mapi (fun at n -> if at = 0 then [ n ] else [ by; n ]) items)
    | Zip_and_unzip -> List.map2 ( - ) items (List.rev items)
    | Part_and_join by ->
        let a, b = List.partition (fun n -> modulo by n = 0) items in
        b @ a
    | With_neighbours lists ->
        let values = Array.of_list items in
        let weights = List.take lists [ 1; -1; 2; -1; 1 ] in
        List.init
          (Int.max 0 (Array.length values - lists + 1))
          (fun at -> List.fold_left ( + ) 0 (List.mapi (fun next weight -> weight * values.(at + next)) weights))
  in
  let found = List.fold_left after (List.init size (fun at -> modulo 1009 ((at + 1) * 17))) list_steps in
  let most choose = match found with [] -> 0 | first :: rest -> List.fold_left choose first rest in
  [
    List.length found; List.fold_left (fun sum n -> modulo 1000003 ((sum * 31) + n)) 7 found; List.fold_left ( + ) 0 found; most Int.max;
    most Int.min;
  ]
  |> List.map string_of_int |> String.concat " "

(** How one more function joins a chain of them. *)
type link = Before | After | In_lambda | In_let | Partly_applied | Through_record [@@deriving enumerate]

type chain = { links : link list; length : int }

let gen_chain =
  Gen.map2 (fun links length -> { links; length }) (Gen.list_size (Gen.int_range 1 4) (Gen.oneof_list all_of_link)) (Gen.oneof_list [ 1; 10; 1200 ])

let chain_source { links; length } =
  let joined at link =
    let value =
      match link with
      | Before -> "(\\n -> modBy 1009 (n * 3)) >> built"
      | After -> "(\\n -> modBy 1009 (n * 3)) << built"
      | In_lambda -> "\\n -> built (modBy 1009 (n + at))"
      | In_let -> "let\n                    more =\n                        modBy 7 at\n                in\n                \\n -> built (modBy 1009 (n + more))"
      | Partly_applied -> "through at built"
      | Through_record -> "{ held = built }.held >> through at identity"
    in
    Printf.sprintf "            %s ->\n                %s" (if at = List.length links - 1 then "_" else string_of_int at) value
  in
  Printf.sprintf
    {|module Answers exposing (answers)


through : Int -> (Int -> Int) -> Int -> Int
through at f n =
    modBy 1009 (f n + at)


chain : Int -> (Int -> Int) -> (Int -> Int)
chain at built =
    if at <= 0 then
        built

    else
        chain (at - 1)
            (case modBy %d at of
%s
            )


folded : Int -> (Int -> Int)
folded count =
    List.foldl
        (\at built ->
            case modBy %d at of
%s
        )
        identity
        (List.reverse (List.range 1 count))


answers : Int -> String
answers _ =
    String.join " " (List.map String.fromInt (List.map (chain %d identity) [ 0, 5 ] ++ List.map (folded %d) [ 0, 5 ]))
|}
    (List.length links)
    (String.concat "\n\n" (List.mapi joined links))
    (List.length links)
    (String.concat "\n\n"
       (List.map
          (fun case -> String.concat "\n" (List.map (fun line -> if String.equal line "" then line else "    " ^ line) (String.split_on_char '\n' case)))
          (List.mapi joined links)))
    length length

let chain_answer { links; length } =
  let modulo n = n mod 1009 in
  let join built at =
    match List.nth links (at mod List.length links) with
    | Before -> fun n -> built (modulo (n * 3))
    | After -> fun n -> modulo (built n * 3)
    | In_lambda -> fun n -> built (modulo (n + at))
    | In_let -> fun n -> built (modulo (n + (at mod 7)))
    | Partly_applied | Through_record -> fun n -> modulo (built n + at)
  in
  let built = List.fold_left join Fun.id (List.init length (fun at -> length - at)) in
  List.map (fun n -> string_of_int (built n)) [ 0; 5; 0; 5 ] |> String.concat " "

let suite =
  let law by where name gen source answer =
    Test.make ~name:(name ^ where) ~count:(Sample.setting "DARTEA_SCALE_LAWS" ~default:30) ~print:source gen (fun program ->
        Dartea_test_elm_laws.prints (answer program) (by [ ("Answers.elm", source program) ]))
  in
  let laws where by =
    [
      law by where "arrays of any size answer as plain lists do" gen_program source wanted;
      law by where "a case in a loop takes the first branch that fits, however long the loop" gen_walk walk_source walk_answer;
      law by where "values of an own type are equal when every layer is, however deep they are" gen_growth growth_source growth_answer;
      law by where "list functions answer as plain ones do, one after another on long lists" gen_journey journey_source journey_answer;
      law by where "digits of any length are read one by one" (Gen.list_size (Gen.int_range 1 12) gen_digits) digits_source digits_answer;
    ]
  in
  Sample.seeded
    (law Dartea_test_elm_laws.by_dartea ", where Elm loops forever" "a chain of a thousand functions answers as its links do"
       gen_chain chain_source chain_answer
     :: laws "" Dartea_test_elm_laws.by_dartea
    @ (Sys.getenv_opt "DARTEA_ELM"
      |> Option.fold ~none:[] ~some:(fun elm -> laws ", in Elm" (Dartea_test_elm_laws.by_elm ~elm))))
