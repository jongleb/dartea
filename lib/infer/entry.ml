let declaration = "main"

type start = Still | Program of { flags : Data.Carried.t }
type t = { module_name : string; start : start; region : Data.Region.t }

let of_declarations ~module_name declarations =
  let start typ =
    let unknown = Error (Reporting.Type_error.Bad_main { found = typ }) in
    match Typed.Type.head typ with
    | TCustom (name, arguments) -> begin
        match (Data.Library.Type.of_name name, arguments) with
        | Some Node, _ -> Ok Still
        | Some Program, flags :: _ ->
            Primitives.Carried.of_type flags
            |> Result.map (fun flags -> Program { flags })
            |> Result.map_error (fun part -> Reporting.Type_error.Bad_flags { part })
        | (Some _ | None), _ -> unknown
      end
    | TVar _ | TInt | TFloat | TChar | TBool | TStr | TUnit | TFun _ | TTup _ | TRecord _ | TRowExtend _
    | TRowEmpty ->
        unknown
  in
  List.find_opt
    (fun (found : Typed.Declaration.t) -> String.equal (Data.Located.unwrap found.name) declaration)
    declarations
  |> Option.map (fun (found : Typed.Declaration.t) ->
         let region = found.name.region in
         start (Typed.Type.zonk found.typ)
         |> Result.map (fun start -> { module_name; start; region })
         |> Result.map_error (Reporting.Error.type_ ~region))
