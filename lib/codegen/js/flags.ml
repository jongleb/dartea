module J = Ast

let arrow params body =
  J.Arrow { params = List.map Runtime.Local.to_string params; body = J.ArrowExpr body }

let value = Names.local Value
let given = Names.local Given

let check_with ~helper arguments =
  arrow [ Value; Path ] (J.call (J.Identifier (Runtime.Engine.to_string helper)) ([ value; Names.local Path ] @ arguments))

let primitive ~fits ~wanted =
  check_with ~helper:Flag_prim [ arrow [ Given ] fits; J.string wanted ]

let rec decoder (carried : Data.Carried.t) =
  match carried with
  | Int ->
      primitive ~fits:(J.call (J.read (J.global Number) Is_integer) [ given ]) ~wanted:"an INT"
  | Float -> primitive ~fits:(J.is_of_kind Number given) ~wanted:"a FLOAT"
  | Bool -> primitive ~fits:(J.is_of_kind Boolean given) ~wanted:"a BOOL"
  | String -> primitive ~fits:(J.is_of_kind String given) ~wanted:"a STRING"
  | Unit -> arrow [] (J.Literal J.Null)
  | Json -> arrow [ Value ] value
  | Maybe held -> check_with ~helper:Flag_maybe [ decoder held ]
  | List item -> check_with ~helper:Flag_list [ decoder item ]
  | Array item -> check_with ~helper:Flag_array [ decoder item ]
  | Tuple parts -> check_with ~helper:Flag_tuple [ J.Array (List.map decoder parts) ]
  | Record fields ->
      check_with ~helper:Flag_record
        [ J.Object (List.map (fun (label, field) -> J.Field (label, decoder field)) fields) ]

type encoding = J.expr option

let encoded (enc : encoding) (payload : J.expr) =
  match enc with None -> payload | Some fn -> J.call fn [ payload ]

let rec encoder (carried : Data.Carried.t) : encoding =
  let convert body = Some (arrow [ Value ] body) in
  let unless_kept encodings body = if List.for_all Option.is_none encodings then None else convert body in
  let each helper item =
    let encode = Option.value (encoder item) ~default:(arrow [ Given ] given) in
    convert (J.call (J.Identifier (Runtime.Engine.to_string helper)) [ encode; value ])
  in
  match carried with
  | Int | Float | Bool | String | Json -> None
  | Unit -> convert (J.Literal J.Null)
  | Maybe held ->
      convert
        (J.Conditional
           {
             test = J.is_of_kind Object value;
             consequent = encoded (encoder held) (J.member value (Runtime.Family.member Payload 0));
             alternate = J.Literal J.Null;
           })
  | List item -> each Port_list item
  | Array item -> each Port_array item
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
