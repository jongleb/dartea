open Typed.Type

let over carried result =
  let alpha = Typed.Variable.fresh carried in
  let variable = TVar alpha in
  Scheme ([ alpha ], TFun (variable, TFun (variable, result variable)))

let scheme_of : Data.Operator.t -> scheme =
  let arithmetic =
    over (Some Data.Constraint.Number) (fun variable -> variable)
  in
  let comparison = over (Some Data.Constraint.Comparable) (fun _ -> TBool) in
  let concatenation =
    over (Some Data.Constraint.Appendable) (fun variable -> variable)
  in
  let float_division = Scheme ([], TFun (TFloat, TFun (TFloat, TFloat))) in
  let integer_division = Scheme ([], TFun (TInt, TFun (TInt, TInt))) in
  let logical = Scheme ([], TFun (TBool, TFun (TBool, TBool))) in
  let equality = over None (fun _ -> TBool) in
  function
  | Add | Subtract | Multiply | Power -> arithmetic
  | Divide -> float_division
  | Integer_divide -> integer_division
  | Append -> concatenation
  | Equal | Not_equal -> equality
  | Less | Less_or_equal | Greater | Greater_or_equal -> comparison
  | Conjunction | Disjunction -> logical

let values : (string * scheme) list =
  List.map
    (fun operator -> (Data.Operator.lexeme operator, scheme_of operator))
    Data.Operator.all

type builtin_type = Int | Float | Char | Bool | String | Unit [@rename "()"] | List
[@@deriving enumerate, to_string, equal]

let builtin_types = all_of_builtin_type
let name_of_builtin = string_of_builtin_type
let builtin_of_scalar = function
  | TInt -> Some Int
  | TFloat -> Some Float
  | TChar -> Some Char
  | TBool -> Some Bool
  | TStr -> Some String
  | TUnit -> Some Unit
  | TVar _ | TFun _ | TTup _ | TCustom _ | TRecord _ | TRowExtend _ | TRowEmpty
    ->
      None

let builtin_name builtin =
  let written = name_of_builtin builtin in
  match builtin with
  | Int | Float | Bool -> Data.Name.global ~module_name:"Basics" ~exported_name:written
  | Char | String -> Data.Name.global ~module_name:written ~exported_name:written
  | List -> list_name
  | Unit -> Data.Name.local written

let builtin_of_name =
  let named = Data.Name.Map.of_list (List.map (fun builtin -> (builtin_name builtin, builtin)) builtin_types) in
  fun name -> Data.Name.Map.find_opt name named

module Known_type = struct
  type t = Maybe | List | Array | Value [@@deriving enumerate, to_string, equal]

  let name_of known =
    match known with
    | Maybe -> Data.Name.global ~module_name:"Maybe" ~exported_name:"Maybe"
    | List -> builtin_name List
    | Array -> Data.Name.global ~module_name:"Array" ~exported_name:"Array"
    | Value -> Data.Name.global ~module_name:"Json.Encode" ~exported_name:"Value"

  let of_name name = List.find_opt (fun known -> Data.Name.equal (name_of known) name) all

  let fits known name = Option.equal equal (of_name name) (Some known)
end

(** A type whose values cross to JavaScript and back. *)
module Carried = struct
  type t =
    | Int
    | Float
    | Bool
    | String
    | Unit
    | Json
    | Maybe of t
    | List of t
    | Array of t
    | Tuple of t list
    | Record of (string * t) list

  type refusal = Unspecified | Extended_record | Unknown_value of Typed.Type.t [@@deriving show]

  let rec of_type typ =
    let ( let* ) = Result.bind and ( let+ ) held wrap = Result.map wrap held in
    let every parse items =
      List.fold_right
        (fun item rest ->
          let* item = parse item in
          let+ rest = rest in
          item :: rest)
        items (Ok [])
    in
    match head typ with
    | TInt -> Ok Int
    | TFloat -> Ok Float
    | TBool -> Ok Bool
    | TStr -> Ok String
    | TUnit -> Ok Unit
    | TTup parts ->
        let+ parts = every of_type parts in
        Tuple parts
    | TRecord row ->
        let* fields = Option.to_result ~none:Extended_record (Row.closed row) in
        let field (label, typ) =
          let+ carried = of_type typ in
          (label, carried)
        in
        let+ fields = every field fields in
        Record fields
    | TCustom (name, arguments) -> begin
        match (Known_type.of_name name, arguments) with
        | Some Value, [] -> Ok Json
        | Some Maybe, [ held ] ->
            let+ held = of_type held in
            Maybe held
        | Some List, [ item ] ->
            let+ item = of_type item in
            List item
        | Some Array, [ item ] ->
            let+ item = of_type item in
            Array item
        | (Some (Maybe | List | Array | Value) | None), _ -> Error (Unknown_value typ)
      end
    | TVar _ -> Error Unspecified
    | TChar | TFun _ | TRowExtend _ | TRowEmpty -> Error (Unknown_value typ)
end

let negate = Data.Name.local "negate"

let bool_constructor value =
  Data.Name.global ~module_name:"Basics" ~exported_name:(if value then "True" else "False")

let bool_of_constructor name =
  List.find_opt (fun value -> Data.Name.equal (bool_constructor value) name) [ true; false ]

let concrete_type name arguments =
  match (builtin_of_name name, arguments) with
  | Some Int, [] -> TInt
  | Some Float, [] -> TFloat
  | Some Char, [] -> TChar
  | Some Bool, [] -> TBool
  | Some String, [] -> TStr
  | Some Unit, [] -> TUnit
  | Some (Int | Float | Char | Bool | String | Unit | List), _ | None, _ ->
      TCustom (name, arguments)

let type_parameters =
  let parameters builtin =
    match builtin with List -> 1 | Int | Float | Char | Bool | String | Unit -> 0
  in
  List.map (fun builtin -> (builtin_name builtin, parameters builtin)) builtin_types

let types : Canonical.Typedecl.t list =
  Canonical.
    [
      {
        Typedecl.name = builtin_name Bool;
        params = [];
        region = Data.Region.nowhere;
        ctors =
          List.map
            (fun value ->
              { Typedecl.id = bool_constructor value; data = []; region = Data.Region.nowhere })
            [ true; false ];
      };
    ]

(** What a module exposes besides the declarations written in it. *)
type natives = {
  types : (string * string list) list;  (** Each with its constructors. *)
  operators : (string * Data.Name.t) list;  (** Each with the name it means. *)
}

let natives_of module_name =
  let meaning (operator, exported_name) = (operator, Data.Name.global ~module_name ~exported_name) in
  let type_ builtin =
    let declared (typedecl : Canonical.Typedecl.t) = Data.Name.equal typedecl.name (builtin_name builtin) in
    ( name_of_builtin builtin,
      List.find_opt declared types
      |> Option.fold ~none:[] ~some:Canonical.Typedecl.arities
      |> List.map (fun (constructor, _) -> Data.Name.base constructor) )
  in
  match module_name with
  | "Basics" ->
      {
        types = List.map type_ [ Int; Float; Bool ];
        operators =
          List.map meaning [ ("|>", "apR"); ("<|", "apL"); (">>", "composeR"); ("<<", "composeL") ]
          @ List.map (fun (operator, _) -> (operator, Data.Name.local operator)) values;
      }
  | "Char" -> { types = [ type_ Char ]; operators = [] }
  | "String" -> { types = [ type_ String ]; operators = [] }
  | "List" -> { types = []; operators = [ meaning ("::", "cons") ] }
  | _ -> { types = []; operators = [] }

let constructors = List.concat_map Canonical.Typedecl.arities types |> List.map fst
