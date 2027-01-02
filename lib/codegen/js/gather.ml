let free e = Optimized.Expr.free_variables ~bound:Data.Name.Set.empty e

let map_of ~own ~imported ~bound (e : Optimized.Expr.t) =
  let step_row (step : Optimized.Expr.t) =
    let row ~item ~rest (body : Optimized.Expr.t) =
      match body.expr with
      | Expr_cons { head; tail = { expr = Expr_ident name; _ } }
        when Data.Name.equal name (Data.Name.local (Data.Located.unwrap rest))
             && not (Data.Name.Set.mem name (free head)) ->
          Some (item, head)
      | _ -> None
    in
    match step.expr with
    | Expr_lambda { params = [ item; rest ]; body } -> row ~item ~rest:rest.name body
    | _ ->
        let callee, arguments = Optimized.Expr.spine step in
        let rec steady (e : Optimized.Expr.t) =
          match e.expr with
          | Expr_ident _ | Expr_string _ | Expr_int _ | Expr_char _ | Expr_float _ | Expr_unit -> true
          | Expr_access { expr; _ } -> steady expr
          | _ -> false
        in
        let given (decl : Optimized.Declaration.t) =
          let decl = Optimized.Declaration.merge_lambdas decl in
          let count = List.length arguments in
          match List.drop count decl.params with
          | [ item; rest ] when List.for_all steady arguments ->
              let values =
                Data.Name.Map.of_list
                  (List.combine (List.map Optimized.Declaration.parameter (List.take count decl.params)) arguments)
              in
              let outer = Optimized.Expr.union_map free arguments in
              let rec fill (e : Optimized.Expr.t) =
                let held = Option.bind (Optimized.Expr.ident_of e) (fun name -> Data.Name.Map.find_opt name values) in
                Option.value held ~default:(Optimized.Expr.map_children e ~f:fill)
              in
              let rec inner (e : Optimized.Expr.t) =
                Optimized.Expr.union_map
                  (fun (binders, child) -> Data.Name.Set.union binders (inner child))
                  (Optimized.Expr.scoped_children e)
              in
              let local = inner decl.body in
              let clear =
                Data.Name.Set.disjoint (Data.Name.Set.add (Optimized.Declaration.parameter item) local) outer
                && Data.Name.Set.disjoint local (Optimized.Declaration.bound decl)
              in
              Option.bind (row ~item:{ Optimized.Expr.name = item.name; typ = item.typ } ~rest:rest.name decl.body)
                (fun (item, head) -> if clear then Some (item, fill head) else None)
          | _ -> None
        in
        Option.bind (Optimized.Expr.ident_of callee) (fun name ->
            if Data.Name.Set.mem name bound then None else Option.bind (Data.Name.Map.find_opt name own) given)
  in
  let folds (typ : Typed.Type.t) =
    match Typed.Type.zonk typ with
    | TFun (TFun (item, TFun (TVar into, TVar out)), TFun (TVar start, TFun (source, TVar result))) ->
        let built variable = Int.equal (Typed.Variable.identity into) (Typed.Variable.identity variable) in
        let hidden part = Typed.Type.fold_variables (fun hidden variable -> hidden && not (built variable)) true part in
        List.for_all built [ out; start; result ]
        && Option.is_none (Typed.Variable.constraint_of into)
        && hidden item && hidden source
    | _ -> false
  in
  let typ name =
    match Data.Name.Map.find_opt name own with
    | Some decl -> Some decl.Optimized.Declaration.typ
    | None -> imported name
  in
  match Optimized.Expr.spine e with
  | ( ({ expr = Expr_ident fold; _ } as folder),
      [ step; ({ expr = Expr_list []; _ } as start); source ] )
    when (not (Data.Name.Set.mem fold bound)) && Option.fold ~none:false ~some:folds (typ fold) ->
      Option.map
        (fun ((item : Optimized.Expr.expr_lambda_param), (head : Optimized.Expr.t)) ->
          let items = Typed.Type.TCustom (Typed.Type.list_name, [ item.typ ]) in
          let value name typ : Optimized.Expr.t = { typ; expr = Expr_ident (Data.Name.local name) } in
          let param name typ : Optimized.Expr.expr_lambda_param = { name = Data.Located.at Data.Region.nowhere name; typ } in
          let pair step result = Typed.Type.TFun (item.typ, TFun (step, result)) in
          let collect : Optimized.Expr.t =
            {
              typ = pair items items;
              expr =
                Expr_lambda
                  {
                    params = [ param "item" item.typ; param "rest" items ];
                    body = { typ = items; expr = Expr_cons { head = value "item" item.typ; tail = value "rest" items } };
                  };
            }
          in
          let into = { folder with typ = TFun (collect.typ, TFun (items, TFun (source.typ, items))) } in
          let list = Optimized.Expr.apply into [ collect; { start with typ = items }; source ] in
          let row : Optimized.Expr.t =
            { typ = TFun (item.typ, head.typ); expr = Expr_lambda { params = [ item ]; body = head } }
          in
          let map : Optimized.Expr.t =
            { typ = TFun (row.typ, TFun (items, e.typ)); expr = Expr_ident (Html_calls.Known.name List_map) }
          in
          Optimized.Expr.apply map [ row; list ])
        (step_row step)
  | _ -> None
