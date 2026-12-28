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

let builtin_of_name name =
  List.find_opt (fun builtin -> Data.Name.equal (builtin_name builtin) name) builtin_types

module Known_type = struct
  type t = Maybe | List | Array | Value [@@deriving enumerate, to_string, equal]

  let name_of known =
    match known with
    | Maybe -> Data.Name.global ~module_name:"Maybe" ~exported_name:"Maybe"
    | List -> builtin_name List
    | Array -> Data.Name.global ~module_name:"Array" ~exported_name:"Array"
    | Value -> Data.Name.global ~module_name:"Json.Encode" ~exported_name:"Value"

  let of_name name = List.find_opt (fun known -> Data.Name.equal (name_of known) name) all

  let fits known name =
    match of_name name with Some found -> equal found known | None -> false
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

type operator =
  | Built_in of string
  | Function of { operator : string; function_ : string }
      (** The function that means it, which no other module can name. *)

(** What a module exposes besides the declarations written in it. *)
type natives = { type_names : string list; operators : operator list }

let natives_of module_name =
  let function_ (operator, function_) = Function { operator; function_ } in
  match module_name with
  | "Basics" ->
      {
        type_names = List.map name_of_builtin [ Int; Float; Bool ];
        operators =
          List.map function_ [ ("|>", "apR"); ("<|", "apL"); (">>", "composeR"); ("<<", "composeL") ]
          @ List.map (fun operator -> Built_in (Data.Operator.lexeme operator)) Data.Operator.all;
      }
  | "Char" -> { type_names = [ name_of_builtin Char ]; operators = [] }
  | "String" -> { type_names = [ name_of_builtin String ]; operators = [] }
  | "List" -> { type_names = []; operators = [ function_ ("::", "cons") ] }
  | _ -> { type_names = []; operators = [] }

let constructors_of type_name =
  List.find_opt (fun (declared : Canonical.Typedecl.t) -> String.equal (Data.Name.base declared.name) type_name) types
  |> Option.fold ~none:[] ~some:(fun (declared : Canonical.Typedecl.t) ->
         List.map (fun (ctor : Canonical.Typedecl.type_ctor) -> Data.Name.base ctor.id) declared.ctors)

let constructors =
  List.concat_map
    (fun (declared : Canonical.Typedecl.t) ->
      List.map (fun (ctor : Canonical.Typedecl.type_ctor) -> ctor.id) declared.ctors)
    types
