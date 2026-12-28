module J = Ast

let arrow params body = J.Arrow { params; body = J.ArrowExpr body }
let value_param = "value"
let path_param = "path"
let given_param = "given"
let value = J.Identifier value_param
let path = J.Identifier path_param
let given = J.Identifier given_param

let check_with ~helper arguments =
  arrow [ value_param; path_param ] (J.call (J.Identifier helper) ([ value; path ] @ arguments))

let primitive ~fits ~wanted =
  check_with ~helper:Runtime.flag_prim [ arrow [ given_param ] fits; J.string wanted ]
let typeof_is kind = J.binary J.StrictEqual (J.Unary { op = J.Typeof; arg = given }) (J.string kind)

let rec decoder (carried : Primitives.Carried.t) =
  match carried with
  | Int ->
      primitive ~fits:(J.call (J.member (J.Identifier "Number") "isInteger") [ given ]) ~wanted:"an INT"
  | Float -> primitive ~fits:(typeof_is "number") ~wanted:"a FLOAT"
  | Bool -> primitive ~fits:(typeof_is "boolean") ~wanted:"a BOOL"
  | String -> primitive ~fits:(typeof_is "string") ~wanted:"a STRING"
  | Unit -> arrow [] (J.Literal J.Null)
  | Json -> arrow [ value_param ] value
  | Maybe held -> check_with ~helper:Runtime.flag_maybe [ decoder held ]
  | List item -> check_with ~helper:Runtime.flag_list [ decoder item ]
  | Array item -> check_with ~helper:Runtime.flag_array [ decoder item ]
  | Tuple parts -> check_with ~helper:Runtime.flag_tuple [ J.Array (List.map decoder parts) ]
  | Record fields ->
      check_with ~helper:Runtime.flag_record
        [ J.Object (List.map (fun (label, field) -> J.Field (label, decoder field)) fields) ]

type encoding = J.expr option

let encoded (enc : encoding) (payload : J.expr) =
  match enc with None -> payload | Some fn -> J.call fn [ payload ]

let rec encoder (carried : Primitives.Carried.t) : encoding =
  let convert body = Some (arrow [ value_param ] body) in
  let unless_kept encodings body = if List.for_all Option.is_none encodings then None else convert body in
  let each helper item =
    let encode = Option.value (encoder item) ~default:(arrow [ given_param ] given) in
    convert (J.call (J.Identifier helper) [ encode; value ])
  in
  match carried with
  | Int | Float | Bool | String | Json -> None
  | Unit -> convert (J.Literal J.Null)
  | Maybe held ->
      convert
        (J.Conditional
           {
             test = J.binary J.StrictEqual (J.Unary { op = J.Typeof; arg = value }) (J.string "object");
             consequent = encoded (encoder held) (J.member value "_0");
             alternate = J.Literal J.Null;
           })
  | List item -> each Runtime.port_list item
  | Array item -> each Runtime.port_array item
  | Tuple parts ->
      let encodings = List.map encoder parts in
      unless_kept encodings
        (J.Array (List.mapi (fun index encoding -> encoded encoding (J.at_index value index)) encodings))
  | Record fields ->
      let encodings = List.map (fun (label, field) -> (label, encoder field)) fields in
      unless_kept (List.map snd encodings)
        (J.Object
           (List.map
              (fun (label, encoding) -> J.Field (label, encoded encoding (J.member value label)))
              encodings))
