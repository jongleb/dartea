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

let scalar : t -> Data.Library.Type.t option = function
  | TInt -> Some Int
  | TFloat -> Some Float
  | TChar -> Some Char
  | TBool -> Some Bool
  | TStr -> Some String
  | TUnit -> Some Unit
  | TVar _ | TFun _ | TTup _ | TCustom _ | TRecord _ | TRowExtend _ | TRowEmpty -> None

module Carried = struct
  type refusal = Unspecified | Extended_record | Unknown_value of Typed.Type.t [@@deriving show]

  let rec of_type typ : (Data.Carried.t, refusal) result =
    let open Result.Syntax in
    let every parse items =
      List.fold_right
        (fun item rest ->
          let+ item = parse item and+ rest = rest in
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
        Data.Carried.Tuple parts
    | TRecord row ->
        let* fields = Option.to_result ~none:Extended_record (Row.closed row) in
        let field (label, typ) =
          let+ carried = of_type typ in
          (label, carried)
        in
        let+ fields = every field fields in
        Data.Carried.Record fields
    | TCustom (name, arguments) -> begin
        match (Data.Library.Type.of_name name, arguments) with
        | Some Value, [] -> Ok Json
        | Some Maybe, [ held ] ->
            let+ held = of_type held in
            Data.Carried.Maybe held
        | Some List, [ item ] ->
            let+ item = of_type item in
            Data.Carried.List item
        | Some Array, [ item ] ->
            let+ item = of_type item in
            Data.Carried.Array item
        | (Some _ | None), _ -> Error (Unknown_value typ)
      end
    | TVar _ -> Error Unspecified
    | TChar | TFun _ | TRowExtend _ | TRowEmpty -> Error (Unknown_value typ)
end

let bool_constructor value =
  Data.Library.Constructor.name (if value then True else False)

let bool_of_constructor name =
  Option.bind (Data.Library.Constructor.of_name name) (function
    | True -> Some true
    | False -> Some false
    | Less | Equal | Greater | Just -> None)

let concrete_type name arguments =
  match (Data.Library.Type.of_name name, arguments) with
  | Some Int, [] -> TInt
  | Some Float, [] -> TFloat
  | Some Char, [] -> TChar
  | Some Bool, [] -> TBool
  | Some String, [] -> TStr
  | Some Unit, [] -> TUnit
  | (Some _ | None), _ -> TCustom (name, arguments)

let type_parameters =
  List.map
    (fun (builtin, parameters) -> (Data.Library.Type.name builtin, parameters))
    [ (Int, 0); (Float, 0); (Bool, 0); (Char, 0); (String, 0); (Unit, 0); (List, 1) ]

let types : Canonical.Typedecl.t list =
  let constructor value = { Canonical.Typedecl.id = bool_constructor value; data = []; region = Data.Region.nowhere } in
  [
    {
      name = Data.Library.Type.name Bool;
      params = [];
      region = Data.Region.nowhere;
      ctors = List.map constructor [ true; false ];
    };
  ]

(** What a module exposes besides the declarations written in it. *)
type natives = {
  types : (string * string list) list;  (** Each with its constructors. *)
  operators : (string * Data.Name.t) list;  (** Each with the name it means. *)
}

let natives_of module_name =
  let lives_here name =
    match (name : Data.Name.t) with
    | Global home -> String.equal home.module_name module_name
    | Local _ -> false
  in
  let constructors_of name =
    List.find_opt (fun (declared : Canonical.Typedecl.t) -> Data.Name.equal declared.name name) types
    |> Option.fold ~none:[] ~some:Canonical.Typedecl.arities
    |> List.map (fun (constructor, _) -> Data.Name.base constructor)
  in
  let types =
    List.map Data.Library.Type.name [ Int; Float; Bool; Char; String ]
    |> List.filter lives_here
    |> List.map (fun name -> (Data.Name.base name, constructors_of name))
  in
  let arranged =
    List.map
      (fun operator -> (Data.Operator.Arranged.to_string operator, Data.Operator.Arranged.meaning operator))
      Data.Operator.Arranged.all
    |> List.filter (fun (_, meaning) -> lives_here meaning)
  in
  let built_in =
    if lives_here (Data.Library.Type.name Int) then
      List.map (fun (operator, _) -> (operator, Data.Name.local operator)) values
    else []
  in
  { types; operators = arranged @ built_in }

let constructors = List.concat_map Canonical.Typedecl.arities types |> List.map fst
