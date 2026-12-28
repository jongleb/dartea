module J = Ast
module O = Optimized

type shapes = Data.Name.t -> O.Typedecl.t option

(** How a type that the runtime stores in its own way is written. *)
type native = Internals | Function | Entries of Runtime.debug

let helper debug = Names.runtime_reference (Runtime.debug debug)

let rec of_type instances ~(shapes : shapes) ~parameters (typ : O.Type.t) =
  let native_of name =
    match Data.Name.to_string name with
    | "Dict.Dict" -> Some (Entries Runtime.Dict)
    | "Set.Set" -> Some (Entries Runtime.Set)
    | "Array.Array" -> Some (Entries Runtime.Array)
    | "Platform.Program" -> Some Function
    | "Platform.Cmd.Cmd" | "Platform.Sub.Sub" | "Platform.Task" | "Json.Encode.Value"
    | "Json.Decode.Decoder" | "VirtualDom.Node" | "VirtualDom.Attribute" ->
        Some Internals
    | _ -> None
  in
  let inside = of_type instances ~shapes ~parameters in
  let made debug arguments = J.call (helper debug) arguments in
  let array items = J.Array (List.map inside items) in
  match typ with
  | TInt | TFloat -> helper Number
  | TChar -> helper Char
  | TStr -> helper Text
  | TBool -> helper Bool
  | TUnit -> helper Unit
  | TFun _ -> helper Function
  | TTup items -> made Tuple [ array items ]
  | TRecord _ | TRowExtend _ | TRowEmpty ->
      let fields = O.Type.Row.by_name (O.Type.Row.flat typ) in
      made Record [ J.Object (List.map (fun (label, field) -> J.Field (label, inside field)) fields) ]
  | TVar variable ->
      O.Type.By_variable.find_opt variable parameters
      |> Option.value ~default:(Names.runtime_reference Runtime.debug_to_string)
  | TCustom (name, [ item ]) when Data.Name.equal name Typed.Type.list_name -> made List [ inside item ]
  | TCustom (name, arguments) -> begin
      match native_of name with
      | Some Internals -> helper Internals
      | Some Function -> helper Function
      | Some (Entries debug) -> made debug (List.map inside arguments)
      | None ->
          Option.fold (shapes name)
            ~none:(Names.runtime_reference Runtime.debug_to_string)
            ~some:(fun shape ->
              let printer = of_shape instances ~shapes shape in
              if List.is_empty arguments then printer else J.call printer (List.map inside arguments))
    end

and of_shape instances ~shapes (shape : O.Typedecl.t) =
  let name = "$show$" ^ Names.type_ident shape.name in
  let define () =
    let written = List.mapi (fun at _ -> "show" ^ string_of_int at) shape.params in
    let parameters =
      List.combine shape.params (List.map (fun name -> J.Identifier name) written) |> O.Type.By_variable.of_list
    in
    let payloads =
      List.filter_map
        (fun (ctor : O.Typedecl.ctor) ->
          if List.is_empty ctor.payload then None
          else
            Some (J.Field (Data.Name.base ctor.id, J.Array (List.map (of_type instances ~shapes ~parameters) ctor.payload))))
        shape.ctors
    in
    let arrow params body = J.Arrow { params; body = J.ArrowExpr body } in
    let printer = arrow [ "value" ] (J.call (helper Variant) [ J.Object payloads; J.Identifier "value" ]) in
    J.ConstDecl { name; init = (if List.is_empty written then printer else arrow written printer) }
  in
  Instances.instance instances name define

(** A function of [Debug] that needs the type of what it writes. *)
type call = To_string | Log

let callee instances ~shapes (callee : O.Expr.t) arguments =
  let call_of name =
    match Data.Name.to_string name with "Debug.toString" -> Some To_string | "Debug.log" -> Some Log | _ -> None
  in
  let subject call =
    let written =
      match (call, arguments) with
      | To_string, (subject : O.Expr.t) :: _ | Log, _ :: subject :: _ -> Some subject.typ
      | (To_string | Log), _ -> None
    in
    let expected =
      match (call, callee.typ) with
      | To_string, TFun (subject, _) | Log, TFun (_, TFun (subject, _)) -> Some subject
      | (To_string | Log), _ -> None
    in
    match written with Some (TVar _) | None -> expected | Some _ -> written
  in
  let ( let* ) = Option.bind in
  let* call = Option.bind (O.Expr.ident_of callee) call_of in
  let* typ = subject call in
  let printer = of_type instances ~shapes ~parameters:O.Type.By_variable.empty typ in
  Some (match call with To_string -> printer | Log -> J.call (helper Logger) [ printer ])
