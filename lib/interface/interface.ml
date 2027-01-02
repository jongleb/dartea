module Exports = Canonical.Exports

type value = { name : Data.Name.t; scheme : Typed.Type.scheme }

type t = {
  module_name : string;
  values : value list;
  types : Canonical.Typedecl.t list;
  type_aliases : Canonical.Typealias.t Data.Name.Map.t;
      (** Every alias the module and its imports know, so importers can expand them. *)
}

let known_aliases interfaces =
  List.fold_left
    (fun known interface -> Data.Name.Map.union (fun _ first _ -> Some first) known interface.type_aliases)
    Data.Name.Map.empty interfaces

let arity (value : value) =
  let (Typed.Type.Scheme (_, ty)) = value.scheme in
  Typed.Type.arrows ty

let types interface =
  List.map
    (fun (value : value) ->
      let (Typed.Type.Scheme (_, ty)) = value.scheme in
      (value.name, ty))
    interface.values

let qualify ~module_name ~declared_types name =
  match name with
  | Data.Name.Local text when Exports.Names.mem text declared_types ->
      Data.Name.global ~module_name ~exported_name:text
  | Data.Name.Local _ | Data.Name.Global _ -> name

let rec inferred_type ~qualify (ty : Typed.Type.t) : Typed.Type.t =
  let go = inferred_type ~qualify in
  match ty with
  | TCustom (name, arguments) -> TCustom (qualify name, List.map go arguments)
  | TVar _ | TInt | TFloat | TChar | TBool | TStr | TUnit | TRowEmpty | TFun _
  | TTup _ | TRecord _ | TRowExtend _ ->
      Typed.Type.map_children go ty

let rec written_type ~qualify (t : Canonical.Typedef.Impl.t) :
    Canonical.Typedef.Impl.t =
  let open Canonical.Typedef in
  let body =
    match t.body with
    | Kind.Tkind_concrete written ->
        Kind.Tkind_concrete (Data.Located.map qualify written)
    | Kind.Tkind_record { values; row_type } ->
        Kind.Tkind_record
          {
            values =
              List.map
                (fun (row : Type_record_row.t) ->
                  { row with body = written_type ~qualify row.body })
                values;
            row_type;
          }
    | Kind.Tkind_tuple items ->
        Kind.Tkind_tuple (List.map (written_type ~qualify) items)
    | Kind.Tkind_function { arguments; result } ->
        Kind.Tkind_function
          {
            arguments = List.map (written_type ~qualify) arguments;
            result = written_type ~qualify result;
          }
    | (Kind.Tkind_var _ | Kind.Tkind_unit) as leaf -> leaf
  in
  { parameters = List.map (written_type ~qualify) t.parameters; body }

let of_module ~(values : (string * Typed.Type.scheme) list)
    (m : Canonical.Module.t) : t =
  let module_name = m.name in
  let global name = Data.Name.global ~module_name ~exported_name:name in
  let qualify =
    qualify ~module_name ~declared_types:(Exports.declared_types m)
  in
  let exports = Exports.of_module m in
  let exported_typedecl name exposure (td : Canonical.Typedecl.t) =
    let ctors =
      match exposure with
      | Exports.Ctors_hidden -> []
      | Exports.Alias | Exports.Ctors_exposed _ ->
          List.map
            (fun (ctor : Canonical.Typedecl.type_ctor) ->
              {
                ctor with
                Canonical.Typedecl.id = global (Data.Name.base ctor.id);
                data = List.map (written_type ~qualify) ctor.data;
              })
            td.ctors
    in
    { td with name = global name; ctors }
  in
  let exported_alias name (ta : Canonical.Typealias.t) =
    { ta with name = global name; typedef = written_type ~qualify ta.typedef }
  in
  let exported_value (name, Typed.Type.Scheme (parameters, ty)) =
    {
      name = global name;
      scheme = Typed.Type.Scheme (parameters, inferred_type ~qualify ty);
    }
  in
  let types =
    Exports.By_name.fold
      (fun name exposure types ->
        Option.fold ~none:types
          ~some:(fun td -> exported_typedecl name exposure td :: types)
          (Canonical.Module.String_map.find_opt name m.type_declarations))
      exports.types []
  in
  {
    module_name;
    values =
      List.filter (fun (name, _) -> Exports.Names.mem name exports.terms) values
      |> List.map exported_value;
    types = List.rev types;
    type_aliases =
      Canonical.Module.String_map.fold
        (fun name ta aliases -> Data.Name.Map.add (global name) (exported_alias name ta) aliases)
        m.type_aliases Data.Name.Map.empty;
  }
