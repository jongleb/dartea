type t =
  | Outgoing of Typed.Type.t
  | Incoming of Typed.Type.t

let of_type ~name (typ : Typed.Type.t) =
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
  let misshapen fault = Error (Reporting.Type_error.Bad_port { name; fault }) in
  match Typed.Type.head typ with
  | TFun (taken, produced) -> begin
      match (effect_of produced, Typed.Type.head taken) with
      | `Command (Some _), _ -> Ok (Outgoing taken)
      | `Command None, _ -> misshapen Silent_message
      | `Subscription (Some message), TFun (carried, into)
        when Option.fold ~none:false ~some:(Typed.Variable.equal Typed.Type.equal message) (variable into) ->
          Ok (Incoming carried)
      | `Subscription _, _ -> misshapen Crooked_subscription
      | `More, _ -> misshapen Several_values
      | `Neither, _ -> misshapen Neither_effect
    end
  | TCustom _ | TVar _ | TInt | TFloat | TChar | TBool | TStr | TUnit | TTup _ | TRecord _
  | TRowExtend _ | TRowEmpty ->
      misshapen Neither_effect

let rec refused_part (typ : Typed.Type.t) : Reporting.Type_error.uncarried option =
  match Typed.Type.head typ with
  | TInt | TFloat | TBool | TStr | TUnit -> None
  | TTup parts -> List.find_map refused_part parts
  | TRecord row ->
      Option.fold ~none:(Some Reporting.Type_error.Extended_record)
        ~some:(List.find_map (fun (_, part) -> refused_part part))
        (Typed.Type.Row.closed row)
  | TCustom (name, arguments) ->
      Primitives.Known_type.of_name name
      |> Option.fold ~none:(Some (Reporting.Type_error.Unknown_value typ)) ~some:(fun _ ->
             List.find_map refused_part arguments)
  | TVar _ -> Some Unspecified
  | TChar | TFun _ | TRowExtend _ | TRowEmpty -> Some (Unknown_value typ)

let check ~name typ =
  Result.bind (of_type ~name typ) (fun port ->
      let (Outgoing carried | Incoming carried) = port in
      Option.fold ~none:(Ok port)
        ~some:(fun part -> Error (Reporting.Type_error.Uncarried { name; part }))
        (refused_part carried))
