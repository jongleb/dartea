open QCheck2

type number =
  | Literal of int
  | Negate of number
  | Sum of number * number
  | Difference of number * number
  | Product of number * number
  | Quotient of number * number
  | Square of number
  | Power of number * int

type comparison = Equal | Unequal | Less | Greater | At_most | At_least

type question =
  | Value of number
  | Comparison of comparison * number * number

let gen_literal =
  Gen.map2
    (fun exponent offset -> Literal (abs ((1 lsl exponent) + offset)))
    (Gen.int_range 0 60) (Gen.int_range (-9) 9)

let gen_number =
  Gen.sized_size (Gen.int_range 0 6)
  @@ Gen.fix (fun self size ->
         let both make = Gen.map2 make (self (size / 2)) (self (size / 2)) in
         if size <= 0 then gen_literal
         else
           Gen.oneof
             [
               gen_literal;
               Gen.map (fun one -> Negate one) (self (size - 1));
               Gen.map (fun one -> Square one) (self (size - 1));
               Gen.map2 (fun one times -> Power (one, times)) (self (size - 1)) (Gen.int_range (-2) 3);
               both (fun one other -> Sum (one, other));
               both (fun one other -> Difference (one, other));
               both (fun one other -> Product (one, other));
               both (fun one other -> Quotient (one, other));
             ])

let gen_question =
  Gen.oneof
    [
      Gen.map (fun number -> Value number) gen_number;
      Gen.map3
        (fun comparison one other -> Comparison (comparison, one, other))
        (Gen.oneof_list [ Equal; Unequal; Less; Greater; At_most; At_least ])
        gen_number gen_number;
    ]

let rec elm ~depth number =
  let inside = elm ~depth:(depth + 1) in
  let elm = elm ~depth in
  match number with
  | Literal value -> string_of_int value
  | Negate one -> Printf.sprintf "(-(%s))" (elm one)
  | Sum (one, other) -> Printf.sprintf "(%s + %s)" (elm one) (elm other)
  | Difference (one, other) -> Printf.sprintf "(%s - %s)" (elm one) (elm other)
  | Product (one, other) -> Printf.sprintf "(%s * %s)" (elm one) (elm other)
  | Quotient (one, other) -> Printf.sprintf "(%s / %s)" (elm one) (elm other)
  | Power (one, times) -> Printf.sprintf "(%s ^ (%d))" (elm one) times
  | Square one -> Printf.sprintf "(let held%d = %s in held%d * held%d)" depth (inside one) depth depth

let rec meaning number =
  match number with
  | Literal value -> Float.of_int value
  | Negate one -> 0. -. meaning one
  | Sum (one, other) -> meaning one +. meaning other
  | Difference (one, other) -> meaning one -. meaning other
  | Product (one, other) -> meaning one *. meaning other
  | Quotient (one, other) -> meaning one /. meaning other
  | Power (one, times) -> Float.pow (meaning one) (Float.of_int times)
  | Square one -> meaning one *. meaning one

let elm_comparison comparison =
  match comparison with
  | Equal -> "=="
  | Unequal -> "/="
  | Less -> "<"
  | Greater -> ">"
  | At_most -> "<="
  | At_least -> ">="

let holds comparison one other =
  match comparison with
  | Equal -> one = other
  | Unequal -> one <> other
  | Less -> one < other
  | Greater -> one > other
  | At_most -> one <= other
  | At_least -> one >= other

let program questions =
  String.concat "\n"
    (List.mapi
       (fun index question ->
         match question with
         | Value number -> Printf.sprintf "v%d : Float\nv%d = %s\n" index index (elm ~depth:0 number)
         | Comparison (comparison, one, other) ->
             Printf.sprintf "v%d : Bool\nv%d = %s %s %s\n" index index (elm ~depth:0 one)
               (elm_comparison comparison) (elm ~depth:0 other))
       questions)

let expected question =
  match question with
  | Value number ->
      let value = meaning number in
      if Float.is_nan value then "nan"
      else Printf.sprintf "%Lx" (Int64.bits_of_float value)
  | Comparison (comparison, one, other) ->
      string_of_bool (holds comparison (meaning one) (meaning other))

let law_constants_mean_what_doubles_mean =
  Test.make
    ~name:"constant arithmetic gives the double JavaScript would, bit for bit" ~count:60
    ~print:program
    Gen.(list_size (int_range 1 25) gen_question)
    (fun questions ->
      let shown =
        "((value) => typeof value === \"boolean\" ? String(value) : Number.isNaN(value) ? \
         \"nan\" : new BigUint64Array(new Float64Array([value]).buffer)[0].toString(16))"
      in
      let expr =
        Printf.sprintf "[%s].map(%s).join(\" \")"
          (String.concat ", " (List.mapi (fun index _ -> Printf.sprintf "Main.v%d" index) questions))
          shown
      in
      let wanted = Printf.sprintf "%S" (String.concat " " (List.map expected questions)) in
      let actual =
        Node_runner.evaluate
          ~compiled:(Node_runner.output_of (Dartea.Compiler.compile_source (program questions)))
          ~expr
      in
      if String.equal wanted actual then true
      else Test.fail_reportf "expected:\n%s\nbut got:\n%s" wanted actual)

let suite = QCheck_ounit.to_ounit2_test_list [ law_constants_mean_what_doubles_mean ]
