let erase typedecls =
  let erased (decl : Optimized.Typedecl.t) =
    match Optimized.Typedecl.layout decl.ctors with Bare { id; _ } -> Some id | Tagged _ -> None
  in
  let wrappers = Data.Name.Set.of_list (List.filter_map erased typedecls) in
  let is_wrapper name = Data.Name.Set.mem name wrappers in
  let rec pattern (p : Optimized.Pattern.t) =
    match p.pattern with
    | P_T_ctor (name, [ held ]) when is_wrapper name -> pattern held
    | _ -> Optimized.Pattern.map_children p ~f:pattern
  in
  let rec expression (e : Optimized.Expr.t) =
    match (e.expr, e.typ) with
    | Expr_apply { fn = { expr = Expr_ident name; _ }; arg }, _ when is_wrapper name ->
        { e with expr = Expr_cast (expression arg) }
    | Expr_ident name, TFun (taken, made) when is_wrapper name ->
        let held = "held" in
        let body = { Optimized.Expr.typ = taken; expr = Expr_ident (Data.Name.local held) } in
        let params = [ { Optimized.Expr.name = Data.Located.dummy held; typ = taken } ] in
        { e with expr = Expr_lambda { params; body = { typ = made; expr = Expr_cast body } } }
    | Expr_pattern { expr; pattern_data_items }, _ ->
        let case (case : Optimized.Expr.expr_pattern_case) =
          { Optimized.Expr.pattern = pattern case.pattern; expr = expression case.expr }
        in
        { e with expr = Expr_pattern { expr = expression expr; pattern_data_items = List.map case pattern_data_items } }
    | _ -> Optimized.Expr.map_children e ~f:expression
  in
  fun (decl : Optimized.Declaration.t) -> { decl with body = expression decl.body }
