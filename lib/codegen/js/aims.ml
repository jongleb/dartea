type key = Item | Field of string | Index

type held = Bare | Inside_just

type t = { at : int; param : Data.Name.t; picker : Optimized.Expr.t; key : key; held : held }

let just = Data.Name.global ~module_name:(Prelude.name Prelude.Maybe) ~exported_name:"Just"

let of_declaration ~declared ~(mapping : Blocks.mapping) (decl : Optimized.Declaration.t) =
  let equal_key one other =
    match (one, other) with
    | Item, Item | Index, Index -> true
    | Field field, Field other_field -> String.equal field other_field
    | (Item | Field _ | Index), _ -> false
  in
  let equal_held one other =
    match (one, other) with
    | Bare, Bare | Inside_just, Inside_just -> true
    | (Bare | Inside_just), _ -> false
  in
  let rec same_picker (one : Optimized.Expr.t) (other : Optimized.Expr.t) =
    match (one.expr, other.expr) with
    | Expr_ident name, Expr_ident other_name -> Data.Name.equal name other_name
    | Expr_access { expr; field }, Expr_access { expr = other_expr; field = other_field } ->
        String.equal (Data.Located.unwrap field) (Data.Located.unwrap other_field)
        && same_picker expr other_expr
    | Expr_apply { fn; arg }, Expr_apply { fn = other_fn; arg = other_arg } ->
        same_picker fn other_fn && same_picker arg other_arg
    | Expr_accessor field, Expr_accessor other_field ->
        String.equal (Data.Located.unwrap field) (Data.Located.unwrap other_field)
    | Expr_constr { name; arguments }, Expr_constr { name = other_name; arguments = other_arguments }
      ->
        Data.Name.equal name other_name && List.equal same_picker arguments other_arguments
    | Expr_int number, Expr_int other_number -> Int.equal number other_number
    | Expr_string text, Expr_string other_text | Expr_char text, Expr_char other_text ->
        String.equal text other_text
    | ( ( Expr_ident _ | Expr_access _ | Expr_apply _ | Expr_accessor _ | Expr_constr _ | Expr_int _
        | Expr_string _ | Expr_char _ | Expr_binop _ | Expr_let _ | Expr_let_group _
        | Expr_if_then_else _ | Expr_record _ | Expr_record_update _ | Expr_pattern _
        | Expr_record_extend _ | Expr_record_select _ | Expr_record_empty | Expr_unit
        | Expr_kernel _ | Expr_lambda _ | Expr_float _ | Expr_list _ | Expr_cons _ | Expr_tuple _ ),
        _ ) ->
        false
  in
  let equal one other =
    Int.equal one.at other.at && same_picker one.picker other.picker && equal_key one.key other.key
    && equal_held one.held other.held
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
  let primitive (e : Optimized.Expr.t) =
    match e.typ with
    | TInt | TFloat | TChar | TStr | TBool -> Some e
    | TVar _ | TUnit | TFun _ | TTup _ | TCustom _ | TRecord _ | TRowExtend _ | TRowEmpty -> None
  in
  let rec substitute name ~by (e : Optimized.Expr.t) =
    match e.expr with
    | Expr_ident found when Data.Name.equal found name -> by
    | _ -> Optimized.Expr.map_children e ~f:(substitute name ~by)
  in
  let named (param : Optimized.Declaration.param) = Data.Name.local (Data.Located.unwrap param.name) in
  let rec analyze ~seen ~front ~keys (body : Optimized.Expr.t) =
    let in_front name =
      List.find_map (fun (held, entry) -> if Data.Name.equal held name then Some entry else None) front
    in
    let rec key_of (e : Optimized.Expr.t) =
      let wrapped inner =
        Option.bind (primitive inner) (fun inner ->
            Option.bind (key_of inner) (fun (key, held) ->
                match held with Bare -> Some (key, Inside_just) | Inside_just -> None))
      in
      let of_name name =
        List.find_map (fun (held, key) -> if Data.Name.equal held name then Some key else None) keys
      in
      match e.expr with
      | Expr_ident name -> Option.map (fun key -> (key, Bare)) (of_name name)
      | Expr_access { expr = { expr = Expr_ident name; _ }; field } -> begin
          match of_name name with
          | Some Item -> Some (Field (Data.Located.unwrap field), Bare)
          | Some (Field _ | Index) | None -> None
        end
      | Expr_constr { name; arguments = [ inner ] } when Data.Name.equal name just -> wrapped inner
      | Expr_apply { fn = { expr = Expr_ident name; _ }; arg } when Data.Name.equal name just ->
          wrapped arg
      | Expr_constr _ | Expr_binop _ | Expr_let _ | Expr_let_group _ | Expr_if_then_else _
      | Expr_record _ | Expr_record_update _ | Expr_apply _ | Expr_pattern _ | Expr_accessor _
      | Expr_access _ | Expr_record_extend _ | Expr_record_select _ | Expr_record_empty
      | Expr_unit | Expr_kernel _ | Expr_lambda _ | Expr_char _ | Expr_string _ | Expr_int _
      | Expr_float _ | Expr_list _ | Expr_cons _ | Expr_tuple _ ->
          None
    in
    let keyed (e : Optimized.Expr.t) =
      Option.bind (key_of e) (fun (key, held) ->
          match held with
          | Bare -> Option.map (fun _ -> (key, held)) (primitive e)
          | Inside_just -> Some (key, held))
    in
    let rec reached (e : Optimized.Expr.t) =
      let all parts =
        List.fold_left
          (fun found part -> Option.bind found (fun found -> Option.map (( @ ) found) (reached part)))
          (Some []) parts
      in
      match e.expr with
      | Expr_ident (Local _ as name) -> Option.map (fun _ -> [ name ]) (in_front name)
      | Expr_ident (Global _) | Expr_accessor _ | Expr_int _ | Expr_string _ | Expr_char _
      | Expr_float _ | Expr_unit ->
          Some []
      | Expr_access { expr; _ } -> reached expr
      | Expr_apply { fn; arg } -> all [ fn; arg ]
      | Expr_constr { arguments; _ } -> all arguments
      | Expr_binop { operands = left, right; _ } -> all [ left; right ]
      | Expr_let _ | Expr_let_group _ | Expr_if_then_else _ | Expr_record _ | Expr_record_update _
      | Expr_pattern _ | Expr_record_extend _ | Expr_record_select _ | Expr_record_empty
      | Expr_kernel _ | Expr_lambda _ | Expr_list _ | Expr_cons _ | Expr_tuple _ ->
          None
    in
    let picked (e : Optimized.Expr.t) =
      match reached e with
      | Some (name :: rest) when List.for_all (Data.Name.equal name) rest ->
          Option.map
            (fun (at, param, outer) -> (at, param, substitute name ~by:outer e))
            (in_front name)
      | Some _ | None -> None
    in
    let aim_of one other =
      Option.bind (picked one) (fun (at, param, picker) ->
          Option.map (fun (key, held) -> { at; param; picker; key; held }) (keyed other))
    in
    let rec walk (aims, escaped) (e : Optimized.Expr.t) =
      let aimed =
        Option.bind (compared e) (fun (one, other) ->
            Option.fold ~none:(aim_of other one) ~some:Option.some (aim_of one other))
      in
      let called =
        let fn, arguments = Optimized.Expr.spine e in
        Option.bind (Optimized.Expr.ident_of fn) (fun name ->
            if List.exists (Data.Name.equal name) seen then None
            else
              Option.bind (declared name) (fun callee ->
                  let callee = Optimized.Declaration.merge_lambdas callee in
                  if List.is_empty arguments || List.compare_lengths callee.params arguments <> 0
                  then None
                  else Some (name, callee, arguments)))
      in
      match (aimed, called, e.expr) with
      | Some aim, _, _ -> (aim :: aims, escaped)
      | None, Some (name, callee, arguments), _ ->
          let inner_front, inner_keys, (aims, escaped) =
            List.fold_left2
              (fun (inner_front, inner_keys, found) (param : Optimized.Declaration.param) argument ->
                match (key_of argument, picked argument) with
                | Some (key, Bare), _ -> (inner_front, (named param, key) :: inner_keys, found)
                | (Some (_, Inside_just) | None), Some entry ->
                    ((named param, entry) :: inner_front, inner_keys, found)
                | (Some (_, Inside_just) | None), None -> (inner_front, inner_keys, walk found argument))
              ([], [], (aims, escaped)) callee.params arguments
          in
          let inner_aims, inner_escaped =
            analyze ~seen:(name :: seen) ~front:inner_front ~keys:inner_keys callee.body
          in
          (inner_aims @ aims, inner_escaped @ escaped)
      | None, None, Expr_ident name ->
          Option.fold ~none:(aims, escaped)
            ~some:(fun (at, _, _) -> (aims, at :: escaped))
            (in_front name)
      | None, None, _ -> List.fold_left walk (aims, escaped) (Optimized.Expr.children e)
    in
    walk ([], []) body
  in
  let decl = Optimized.Declaration.merge_lambdas decl in
  let leading = List.length decl.params - Blocks.takes mapping in
  let front =
    List.filteri (fun index _ -> index < leading) decl.params
    |> List.mapi (fun at (param : Optimized.Declaration.param) ->
           let name = named param in
           (name, (at, name, { Optimized.Expr.typ = param.typ; expr = Expr_ident name })))
  in
  let trailing = List.map named (List.filteri (fun index _ -> index >= leading) decl.params) in
  let keys =
    match (mapping, trailing) with
    | Each, [ item ] -> Some [ (item, Item) ]
    | Indexed, [ index; item ] -> Some [ (index, Index); (item, Item) ]
    | (Each | Indexed), _ -> None
  in
  let found keys =
    let aims, escaped =
      analyze ~seen:[ Optimized.Declaration.name_of decl ] ~front ~keys decl.body
    in
    List.fold_left
      (fun kept aim ->
        if List.exists (Int.equal aim.at) escaped || List.exists (equal aim) kept then kept else kept @ [ aim ])
      [] (List.rev aims)
  in
  Option.fold ~none:[] ~some:found keys

let expression ~emit env aim =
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
    match (aim.picker.expr, aim.held) with
    | Expr_ident _, Bare -> []
    | _, (Bare | Inside_just) ->
        let inner, param = Env.bind_one env aim.param in
        let statements, value = emit inner aim.picker in
        let returned =
          match aim.held with
          | Bare -> [ Ast.Return (Some value) ]
          | Inside_just ->
              let held = Env.temp inner in
              let subject = Ast.Identifier held in
              [
                Ast.ConstDecl { name = held; init = value };
                Ast.Return
                  (Some
                     (Ast.Conditional
                        {
                          test = Decisions.test_expr inner subject (After_typed.Exhaustive.Decision_tree.Test_tag just);
                          consequent =
                            Decisions.occ_expr subject [ After_typed.Exhaustive.Occurrence.Payload 0 ];
                          alternate = Ast.Identifier "undefined";
                        }));
              ]
        in
        [ Forms.field Pick (Ast.arrow_of_body [ param ] (statements @ returned)) ]
  in
  Ast.Object ([ Forms.field At (Ast.int aim.at); Forms.field Get get ] @ pick)
