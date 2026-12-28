type t =
  | Outgoing of Primitives.Carried.t
  | Incoming of Primitives.Carried.t

let check ~name (typ : Typed.Type.t) =
  let variable typ =
    match Typed.Type.head typ with
    | TVar variable -> Some variable
    | TInt | TFloat | TChar | TBool | TStr | TUnit | TFun _ | TTup _ | TCustom _ | TRecord _
    | TRowExtend _ | TRowEmpty ->
        None
  in
  let effect_of typ =
    match Typed.Type.head typ with
    | TCustom (Data.Name.Global { module_name = "Platform.Cmd"; exported_name = "Cmd" }, [ message ]) ->
        `Command (variable message)
    | TCustom (Data.Name.Global { module_name = "Platform.Sub"; exported_name = "Sub" }, [ message ]) ->
        `Subscription (variable message)
    | TFun _ -> `More
    | TCustom _ | TVar _ | TInt | TFloat | TChar | TBool | TStr | TUnit | TTup _ | TRecord _
    | TRowExtend _ | TRowEmpty ->
        `Neither
  in
  let carried typ =
    Primitives.Carried.of_type typ
    |> Result.map_error (fun part -> Reporting.Type_error.Uncarried { name; part })
  in
  let misshapen fault = Error (Reporting.Type_error.Bad_port { name; fault }) in
  match Typed.Type.head typ with
  | TFun (taken, produced) -> begin
      match (effect_of produced, Typed.Type.head taken) with
      | `Command (Some _), _ -> Result.map (fun carried -> Outgoing carried) (carried taken)
      | `Command None, _ -> misshapen Silent_message
      | `Subscription (Some message), TFun (received, into)
        when Option.fold ~none:false ~some:(Typed.Variable.equal Typed.Type.equal message) (variable into) ->
          Result.map (fun carried -> Incoming carried) (carried received)
      | `Subscription _, _ -> misshapen Crooked_subscription
      | `More, _ -> misshapen Several_values
      | `Neither, _ -> misshapen Neither_effect
    end
  | TCustom _ | TVar _ | TInt | TFloat | TChar | TBool | TStr | TUnit | TTup _ | TRecord _
  | TRowExtend _ | TRowEmpty ->
      misshapen Neither_effect

let wire port (declaration : Canonical.Declaration.t) =
  let body_part = declaration.body_part in
  let at expr = Data.Located.at body_part.name.region expr in
  let call fn arg = at (Canonical.Expr.Expr_apply { fn; arg }) in
  let direction =
    match port with Outgoing _ -> Data.Kernel.Port.Outgoing | Incoming _ -> Data.Kernel.Port.Incoming
  in
  let kernel = at (Canonical.Expr.Expr_kernel (Data.Kernel.Port.kernel direction)) in
  let name = at (Canonical.Expr.Expr_string body_part.name.thing) in
  { declaration with body_part = { body_part with expr = call (call kernel name) body_part.expr } }
