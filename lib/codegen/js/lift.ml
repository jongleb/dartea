type row = Named of Data.Name.t | Written of Optimized.Expr.t

let declarations decls =
  let rec binders (e : Optimized.Expr.t) =
    List.fold_left
      (fun found (bound, child) -> Data.Name.Set.union found (Data.Name.Set.union bound (binders child)))
      Data.Name.Set.empty (Optimized.Expr.scoped_children e)
  in
  let rec nodes (e : Optimized.Expr.t) = e :: List.concat_map nodes (Optimized.Expr.children e)
  in
  let row_of ~local ({ row; _ } : Blocks.mapped) =
    match row.expr with
    | Expr_lambda { params; body } -> begin
        let callee, arguments = Optimized.Expr.spine body in
        let names = Optimized.Expr.bound_by_lambda params in
        let kept = List.length arguments - List.length params in
        let trailing = List.filteri (fun index _ -> index >= kept) arguments in
        let leading = List.filteri (fun index _ -> index < kept) arguments in
        let passed =
          kept >= 0
          && List.for_all2
               (fun (argument : Optimized.Expr.t) (param : Optimized.Expr.expr_lambda_param) ->
                 Option.fold ~none:false
                   ~some:(Data.Name.equal (Data.Name.local (Data.Located.unwrap param.name)))
                   (Optimized.Expr.ident_of argument))
               trailing params
          && List.for_all
               (fun argument ->
                 Data.Name.Set.disjoint names
                   (Optimized.Expr.free_variables ~bound:Data.Name.Set.empty argument))
               leading
        in
        match Optimized.Expr.ident_of callee with
        | Some name when passed && local name -> Some (Named name)
        | Some _ when passed -> None
        | Some _ | None -> Some (Written row)
      end
    | _ ->
        Option.bind
          (Optimized.Expr.ident_of (fst (Optimized.Expr.spine row)))
          (fun name -> if local name then Some (Named name) else None)
  in
  let chain_from name (e : Optimized.Expr.t) =
    let rec walk (e : Optimized.Expr.t) =
      match e.expr with
      | Expr_ident held when Data.Name.equal held name -> Some []
      | Expr_access { expr; field } ->
          Option.map (fun fields -> fields @ [ Data.Located.unwrap field ]) (walk expr)
      | _ -> None
    in
    walk e
  in
  let lift_declaration (decl : Optimized.Declaration.t) =
    let decl = Optimized.Declaration.merge_lambdas decl in
    let home = Data.Located.unwrap decl.name in
    let bound =
      Data.Name.Set.union (binders decl.body)
        (Data.Name.Set.of_list
           (List.map
              (fun (param : Optimized.Declaration.param) ->
                Data.Name.local (Data.Located.unwrap param.name))
              decl.params))
    in
    let local name = Data.Name.Set.mem name bound in
    let everything = nodes decl.body in
    let rows =
      List.concat_map
        (fun node ->
          Option.fold ~none:[]
            ~some:(fun (_, holes) ->
              List.filter_map
                (fun (hole : Blocks.hole) ->
                  match hole.kind with
                  | Rows _ -> Option.bind (Blocks.map_call hole.value) (row_of ~local)
                  | Text | Attribute | Attributes | Slot _ | Event _ | Children _ | Subtree -> None)
                holes)
            (Blocks.of_expression ~declared:(Fun.const None) node))
        everything
    in
    let written = List.filter_map (function Written e -> Some e | Named _ -> None) rows in
    let defined =
      List.filter_map
        (fun (node : Optimized.Expr.t) ->
          match node.expr with
          | Expr_let { binding; _ } -> begin
              match binding.bind_body.body.expr with
              | Expr_lambda _ -> Some (Optimized.Expr.let_name binding, binding.bind_body.body)
              | _ -> None
            end
          | _ -> None)
        everything
    in
    let grouped =
      List.concat_map
        (fun (node : Optimized.Expr.t) ->
          match node.expr with
          | Expr_let_group { bindings; _ } ->
              List.map Optimized.Expr.let_name (Non_empty_list.to_list bindings)
          | _ -> [])
        everything
    in
    let liftable name =
      let found = List.filter (fun (held, _) -> Data.Name.equal held name) defined in
      match found with
      | [ (_, lambda) ]
        when (not (List.exists (Data.Name.equal name) grouped))
             && not
                  (Data.Name.Set.mem name
                     (Optimized.Expr.free_variables ~bound:Data.Name.Set.empty lambda)) ->
          Some lambda
      | _ -> None
    in
    let rec grow chosen = function
      | [] -> chosen
      | name :: rest when Data.Name.Set.mem name chosen -> grow chosen rest
      | name :: rest ->
          Option.fold ~none:(grow chosen rest)
            ~some:(fun lambda ->
              let inner =
                Data.Name.Set.elements
                  (Data.Name.Set.filter local
                     (Optimized.Expr.free_variables ~bound:Data.Name.Set.empty lambda))
              in
              grow (Data.Name.Set.add name chosen) (inner @ rest))
            (liftable name)
    in
    let seeds =
      List.filter_map (function Named name -> Some name | Written _ -> None) rows
      @ List.concat_map
          (fun lambda ->
            Data.Name.Set.elements
              (Data.Name.Set.filter local
                 (Optimized.Expr.free_variables ~bound:Data.Name.Set.empty lambda)))
          written
    in
    let chosen = grow Data.Name.Set.empty seeds in
    let made = ref [] in
    let lift ~name (lambda : Optimized.Expr.t) =
      match lambda.expr with
      | Expr_lambda { params; body } ->
          let region =
            Option.fold ~none:(Data.Located.region decl.name)
              ~some:(fun (param : Optimized.Expr.expr_lambda_param) -> Data.Located.region param.name)
              (List.nth_opt params 0)
          in
          let captured =
            Data.Name.Set.elements
              (Data.Name.Set.filter local
                 (Optimized.Expr.free_variables ~bound:Data.Name.Set.empty lambda))
          in
          let capture body name =
            let rec uses found (e : Optimized.Expr.t) =
              match chain_from name e with
              | Some fields -> (fields, e) :: found
              | None -> List.fold_left uses found (Optimized.Expr.children e)
            in
            let seen = uses [] body in
            let rec prefix shorter longer =
              match (shorter, longer) with
              | [], _ -> true
              | one :: rest, other :: others -> String.equal one other && prefix rest others
              | _ :: _, [] -> false
            in
            let chains = List.sort_uniq (List.compare String.compare) (List.map fst seen) in
            let minimal =
              List.filter
                (fun chain ->
                  not
                    (List.exists
                       (fun other -> List.length other < List.length chain && prefix other chain)
                       chains))
                chains
            in
            let rec down (node : Optimized.Expr.t) steps =
              match (steps, node.expr) with
              | 0, _ -> node
              | _, Expr_access { expr; _ } -> down expr (steps - 1)
              | _, _ -> node
            in
            let kept =
              List.filter_map
                (fun chain ->
                  List.find_map
                    (fun (fields, node) ->
                      if prefix chain fields then
                        Some (chain, down node (List.length fields - List.length chain))
                      else None)
                    seen)
                minimal
            in
            let base = Data.Name.base name in
            List.map
              (fun (fields, (e : Optimized.Expr.t)) ->
                (name, fields, e, String.concat "$" (base :: fields)))
              kept
          in
          let captures = List.concat_map (capture body) captured in
          let rec replace (e : Optimized.Expr.t) =
            let swapped =
              List.find_map
                (fun (root, fields, _, param) ->
                  Option.bind (chain_from root e) (fun found ->
                      if List.equal String.equal found fields then
                        Some { e with expr = Expr_ident (Data.Name.local param) }
                      else None))
                captures
            in
            Option.fold ~none:(Optimized.Expr.map_children e ~f:replace) ~some:Fun.id swapped
          in
          let leading =
            List.map
              (fun (_, _, (e : Optimized.Expr.t), param) ->
                { Optimized.Declaration.name = Data.Located.at region param; typ = e.typ })
              captures
          in
          let typ =
            List.fold_right
              (fun (_, _, (e : Optimized.Expr.t), _) result -> Optimized.Type.TFun (e.typ, result))
              captures lambda.typ
          in
          made :=
            {
              Optimized.Declaration.name = Data.Located.at region name;
              params =
                leading
                @ List.map
                    (fun (param : Optimized.Expr.expr_lambda_param) ->
                      { Optimized.Declaration.name = param.name; typ = param.typ })
                    params;
              body = replace body;
              typ;
            }
            :: !made;
          Optimized.Expr.apply
            { typ; expr = Expr_ident (Data.Name.local name) }
            (List.map (fun (_, _, e, _) -> e) captures)
      | _ -> lambda
    in
    let count = ref 0 in
    let rec rewrite lifted (e : Optimized.Expr.t) =
      if List.memq e written then begin
        let name = home ^ "$_" ^ string_of_int !count in
        incr count;
        lift ~name (Optimized.Expr.map_children e ~f:(rewrite lifted))
      end
      else
        match e.expr with
        | Expr_ident name ->
            Option.value ~default:e (Data.Name.Map.find_opt name lifted)
        | Expr_let { binding; body } when Data.Name.Set.mem (Optimized.Expr.let_name binding) chosen ->
            let name = Optimized.Expr.let_name binding in
            let lambda =
              Optimized.Expr.map_children binding.bind_body.body ~f:(rewrite lifted)
            in
            let called = lift ~name:(home ^ "$" ^ Data.Name.base name) lambda in
            rewrite (Data.Name.Map.add name called lifted) body
        | _ -> Optimized.Expr.map_children e ~f:(rewrite lifted)
    in
    let body = rewrite Data.Name.Map.empty decl.body in
    match !made with [] -> None | made -> Some (List.rev made @ [ { decl with body } ])
  in
  List.concat_map
    (fun decl -> Option.value ~default:[ decl ] (lift_declaration decl))
    decls
