type key = Item | Field of string | Index

type t = { at : int; chain : string list; key : key }

let of_declaration ~(mapping : Blocks.mapping) (decl : Optimized.Declaration.t) =
  let equal_key one other =
    match (one, other) with
    | Item, Item | Index, Index -> true
    | Field field, Field other_field -> String.equal field other_field
    | (Item | Field _ | Index), _ -> false
  in
  let equal one other =
    Int.equal one.at other.at
    && List.equal String.equal one.chain other.chain
    && equal_key one.key other.key
  in
  let compared (e : Optimized.Expr.t) =
    let sides operator left right =
      match (operator : Data.Operator.t) with
      | Equal | Not_equal -> Some (left, right)
      | Add | Subtract | Multiply | Divide | Integer_divide | Power | Append | Less
      | Less_or_equal | Greater | Greater_or_equal | Conjunction | Disjunction ->
          None
    in
    match e.expr with
    | Expr_binop { name; operands = left, right } -> sides name left right
    | Expr_constr _ | Expr_let _ | Expr_let_group _ | Expr_if_then_else _ | Expr_record _
    | Expr_record_update _ | Expr_apply _ | Expr_ident _ | Expr_pattern _ | Expr_accessor _
    | Expr_access _ | Expr_record_extend _ | Expr_record_select _ | Expr_record_empty
    | Expr_unit | Expr_kernel _ | Expr_lambda _ | Expr_char _ | Expr_string _ | Expr_int _
    | Expr_float _ | Expr_list _ | Expr_cons _ | Expr_tuple _ ->
        Option.bind (Optimized.Expr.operator_application e) (fun (operator, left, right) ->
            sides operator left right)
  in
  let decl = Optimized.Declaration.merge_lambdas decl in
  let names =
    List.map
      (fun (param : Optimized.Declaration.param) ->
        Data.Name.local (Data.Located.unwrap param.name))
      decl.params
  in
  let leading = List.length names - Blocks.takes mapping in
  let front = List.filteri (fun index _ -> index < leading) names in
  let trailing = List.filteri (fun index _ -> index >= leading) names in
  let keys =
    match (mapping, trailing) with
    | Each, [ item ] -> Some (item, [ (item, Item) ])
    | Indexed, [ index; item ] -> Some (item, [ (index, Index); (item, Item) ])
    | (Each | Indexed), _ -> None
  in
  let found (item, whole) =
    let key_of (e : Optimized.Expr.t) =
      let named =
        match e.expr with
        | Expr_ident name ->
            List.find_map
              (fun (held, key) -> if Data.Name.equal held name then Some key else None)
              whole
        | Expr_access { expr = { expr = Expr_ident name; _ }; field }
          when Data.Name.equal name item ->
            Some (Field (Data.Located.unwrap field))
        | Expr_constr _ | Expr_binop _ | Expr_let _ | Expr_let_group _ | Expr_if_then_else _
        | Expr_record _ | Expr_record_update _ | Expr_apply _ | Expr_pattern _ | Expr_accessor _
        | Expr_access _ | Expr_record_extend _ | Expr_record_select _ | Expr_record_empty
        | Expr_unit | Expr_kernel _ | Expr_lambda _ | Expr_char _ | Expr_string _ | Expr_int _
        | Expr_float _ | Expr_list _ | Expr_cons _ | Expr_tuple _ ->
            None
      in
      match e.typ with
      | TInt | TFloat | TChar | TStr | TBool -> named
      | TVar _ | TUnit | TFun _ | TTup _ | TCustom _ | TRecord _ | TRowExtend _ | TRowEmpty ->
          None
    in
    let rec chain_of (e : Optimized.Expr.t) =
      match e.expr with
      | Expr_ident name ->
          Option.map (fun at -> (at, [])) (List.find_index (Data.Name.equal name) front)
      | Expr_access { expr; field } ->
          Option.map
            (fun (at, fields) -> (at, fields @ [ Data.Located.unwrap field ]))
            (chain_of expr)
      | Expr_constr _ | Expr_binop _ | Expr_let _ | Expr_let_group _ | Expr_if_then_else _
      | Expr_record _ | Expr_record_update _ | Expr_apply _ | Expr_pattern _ | Expr_accessor _
      | Expr_record_extend _ | Expr_record_select _ | Expr_record_empty | Expr_unit
      | Expr_kernel _ | Expr_lambda _ | Expr_char _ | Expr_string _ | Expr_int _
      | Expr_float _ | Expr_list _ | Expr_cons _ | Expr_tuple _ ->
          None
    in
    let aim_of one other =
      Option.bind (chain_of one) (fun (at, chain) ->
          Option.map (fun key -> { at; chain; key }) (key_of other))
    in
    let rec walk (aims, escaped) (e : Optimized.Expr.t) =
      let aimed =
        Option.bind (compared e) (fun (one, other) ->
            Option.fold ~none:(aim_of other one) ~some:Option.some (aim_of one other))
      in
      match (aimed, e.expr) with
      | Some aim, _ -> (aim :: aims, escaped)
      | None, Expr_ident name ->
          Option.fold ~none:(aims, escaped)
            ~some:(fun at -> (aims, at :: escaped))
            (List.find_index (Data.Name.equal name) front)
      | None, _ -> List.fold_left walk (aims, escaped) (Optimized.Expr.children e)
    in
    let aims, escaped = walk ([], []) decl.body in
    List.fold_left
      (fun kept aim ->
        if List.mem aim.at escaped || List.exists (equal aim) kept then kept else kept @ [ aim ])
      [] (List.rev aims)
  in
  Option.fold ~none:[] ~some:found keys

let expression aim =
  let item = Ast.Identifier Runtime.item in
  let get =
    match aim.key with
    | Item -> Ast.Arrow { params = [ Runtime.item ]; body = Ast.ArrowExpr item }
    | Field field -> Ast.Arrow { params = [ Runtime.item ]; body = Ast.ArrowExpr (Ast.member item field) }
    | Index ->
        Ast.Arrow
          {
            params = [ Runtime.item; Runtime.position ];
            body = Ast.ArrowExpr (Ast.Identifier Runtime.position);
          }
  in
  let pick =
    match aim.chain with
    | [] -> []
    | chain ->
        [
          Forms.field Pick
            (Ast.Arrow
               { params = [ Runtime.item ]; body = Ast.ArrowExpr (List.fold_left Ast.member item chain) });
        ]
  in
  Ast.Object ([ Forms.field At (Ast.int aim.at); Forms.field Get get ] @ pick)
