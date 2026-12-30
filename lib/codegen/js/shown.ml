module J = Ast
module O = Optimized

let rec of_type (instances : Instances.t) ~parameters (typ : O.Type.t) =
  let inside = of_type instances ~parameters in
  let made printer arguments = J.call (Names.runtime_reference printer) arguments in
  let array items = J.Array (List.map inside items) in
  match typ with
  | TInt | TFloat -> Names.runtime_reference Show_number
  | TChar -> Names.runtime_reference Show_char
  | TStr -> Names.runtime_reference Show_text
  | TBool -> Names.runtime_reference Show_bool
  | TUnit -> Names.runtime_reference Show_unit
  | TFun _ -> Names.runtime_reference Show_function
  | TTup items -> made Show_tuple [ array items ]
  | TRecord _ | TRowExtend _ | TRowEmpty ->
      let fields = O.Type.Row.by_name (O.Type.Row.flat typ) in
      made Show_record [ J.Object (List.map (fun (label, field) -> J.Field (label, inside field)) fields) ]
  | TVar variable ->
      O.Type.By_variable.find_opt variable parameters
      |> Option.value ~default:(Names.runtime_reference Debug_to_string)
  | TCustom (name, arguments) -> begin
      let entries printer = made printer (List.map inside arguments) in
      match Data.Library.Type.of_name name with
      | Some List -> entries Show_list
      | Some Dict -> entries Show_dict
      | Some Set -> entries Show_set
      | Some Array -> entries Show_array
      | Some Program -> Names.runtime_reference Show_function
      | Some (Cmd | Sub | Task | Value | Decoder | Node | Attribute) -> Names.runtime_reference Show_internals
      | Some (Int | Float | Bool | Char | String | Unit | Maybe | Shader | Texture | Vec2 | Vec3 | Vec4 | Mat4) | None ->
          Option.fold (instances.shapes name)
            ~none:(Names.runtime_reference Debug_to_string)
            ~some:(fun shape ->
              let printer = of_shape instances shape in
              if List.is_empty arguments then printer else J.call printer (List.map inside arguments))
    end

and of_shape instances (shape : O.Typedecl.t) =
  let name = Runtime.Instance.to_string Show ^ Names.type_ident shape.name in
  let define () =
    let written = List.mapi (fun at _ -> Runtime.Family.member Printer at) shape.params in
    let parameters =
      List.combine shape.params (List.map (fun name -> J.Identifier name) written) |> O.Type.By_variable.of_list
    in
    let payload (ctor : O.Typedecl.ctor) =
      let printers = J.Array (List.map (of_type instances ~parameters) ctor.payload) in
      J.Field (Data.Name.base ctor.id, Flags.arrow [] printers)
    in
    let printer =
      match O.Typedecl.wrapper shape.ctors with
      | Some (name, held) ->
          J.call (Names.runtime_reference Show_wrapper)
            [ J.string (Data.Name.base name); Flags.arrow [] (of_type instances ~parameters held) ]
      | None ->
          J.call (Names.runtime_reference Show_variant)
            [ J.Object (List.map payload (List.filter Instances.carries_payload shape.ctors)) ]
    in
    J.ConstDecl { name; init = (if List.is_empty written then printer else J.Arrow { params = written; body = J.ArrowExpr printer }) }
  in
  Instances.instance instances name define

let callee instances (callee : O.Expr.t) arguments =
  let printer_of subject expected =
    let typ =
      match (subject : O.Expr.t option) with
      | Some { typ = TVar _; _ } | None -> expected
      | Some { typ; _ } -> typ
    in
    of_type instances ~parameters:O.Type.By_variable.empty typ
  in
  match
    (Option.bind (O.Expr.ident_of callee) Data.Library.Function.of_name, O.Type.parameters callee.typ)
  with
  | Some To_string, subject :: _ -> Some (printer_of (List.nth_opt arguments 0) subject)
  | Some Log, _ :: subject :: _ ->
      Some (J.call (Names.runtime_reference Show_logger) [ printer_of (List.nth_opt arguments 1) subject ])
  | _ -> None
