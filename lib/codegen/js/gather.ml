let free e = Optimized.Expr.free_variables ~bound:Data.Name.Set.empty e

(** A function that puts one row in front of the rows that it is given. *)
type step = {
  known : Optimized.Declaration.param list;
  item : Optimized.Expr.expr_lambda_param;
  row : Optimized.Expr.t;
}

let step_of (decl : Optimized.Declaration.t) =
  let decl = Optimized.Declaration.merge_lambdas decl in
  let count = List.length decl.params - 2 in
  match (List.drop count decl.params, decl.body.expr) with
  | [ item; rest ], Expr_cons { head; tail = { expr = Expr_ident name; _ } }
    when Data.Name.equal name (Optimized.Declaration.parameter rest) && not (Data.Name.Set.mem name (free head)) ->
      Some { known = List.take count decl.params; item = { name = item.name; typ = item.typ }; row = head }
  | _ -> None

(** A map that stands for a fold, and the names that are open inside it. *)
type map = { map : Optimized.Expr.t; bound : Data.Name.Set.t }

let map_of ~step ~own ~imported ~bound (e : Optimized.Expr.t) =
  let row_of (given : Optimized.Expr.t) =
    match given.expr with
    | Expr_lambda _ ->
        let written : Optimized.Declaration.t =
          { name = Data.Located.dummy "step"; params = []; body = given; typ = given.typ }
        in
        Option.map (fun { item; row; _ } -> (bound, item, row)) (step_of written)
    | _ ->
        let callee, arguments = Optimized.Expr.spine given in
        let rec steady (e : Optimized.Expr.t) =
          match e.expr with
          | Expr_ident _ | Expr_string _ | Expr_int _ | Expr_char _ | Expr_float _ | Expr_unit -> true
          | Expr_access { expr; _ } -> steady expr
          | _ -> false
        in
        let filled name { known; item; row } =
          let parameters = List.map Optimized.Declaration.parameter known in
          let outer = Optimized.Expr.union_map free arguments in
          let local =
            Data.Name.Set.add (Data.Name.local (Data.Located.unwrap item.name)) (Optimized.Expr.binders row)
          in
          if
            List.compare_lengths parameters arguments = 0
            && List.for_all steady arguments
            && Data.Name.Set.disjoint local outer
            && List.for_all (fun parameter -> not (Data.Name.Set.mem parameter local)) parameters
          then
            let values = Data.Name.Map.of_list (List.combine parameters arguments) in
            let rec fill (e : Optimized.Expr.t) =
              match Option.bind (Optimized.Expr.ident_of e) (fun name -> Data.Name.Map.find_opt name values) with
              | Some value -> value
              | None -> Optimized.Expr.map_children e ~f:fill
            in
            Some (Data.Name.Set.add name bound, item, fill row)
          else None
        in
        Option.bind (Optimized.Expr.ident_of callee) (fun name ->
            if Data.Name.Set.mem name bound then None else Option.bind (step name) (filled name))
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
      [ given; ({ expr = Expr_list []; _ } as start); source ] )
    when (not (Data.Name.Set.mem fold bound)) && Option.fold ~none:false ~some:folds (typ fold) ->
      Option.map
        (fun (bound, (item : Optimized.Expr.expr_lambda_param), (head : Optimized.Expr.t)) ->
          let items = Typed.Type.list_of item.typ in
          let value name typ : Optimized.Expr.t = { typ; expr = Expr_ident (Data.Name.local name) } in
          let param name typ : Optimized.Expr.expr_lambda_param = { name = Data.Located.dummy name; typ } in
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
          { map = Optimized.Expr.apply map [ row; list ]; bound })
        (row_of given)
  | _ -> None
