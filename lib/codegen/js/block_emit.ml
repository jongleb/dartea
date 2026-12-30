module J = Ast
module O = Optimized
module Scope = Data.Name.Map

let locals_of env (holes : Blocks.hole list) =
  let js_of name =
    match Env.jid_env env name with J.Identifier js -> Some js | _ -> None
  in
  let free =
    List.fold_left
      (fun seen (hole : Blocks.hole) ->
        Data.Name.Set.union seen (O.Expr.free_variables ~bound:Data.Name.Set.empty hole.value))
      Data.Name.Set.empty holes
  in
  Data.Name.Set.elements free
  |> List.filter_map (fun found ->
         if Scope.mem found env.Env.scope then
           Option.map (fun js -> (found, js)) (js_of found)
         else None)

let guarded_group ~at ~watched body =
  let held index = J.at_index (Names.field (Names.local Block_state) Deps) (at + index) in
  let stale index seen = J.binary J.StrictNotEqual (held index) seen in
  let test =
    match List.mapi stale watched with
    | [] -> J.bool true
    | first :: rest -> List.fold_left (fun found one -> J.binary J.Or found one) first rest
  in
  let remember index seen = J.ExprStmt (J.Assignment { left = held index; right = seen }) in
  [ J.If { test; consequent = List.mapi remember watched @ body; alternate = None } ]

let emit_rows ~emit_value ~emit_values env ({ mapping; row; items } : Blocks.mapped) =
  let arity name = Names.arity_of env.Env.names name in
  let fn, arguments = Blocks.row_call ~arity ~mapping row in
  let statements, values = emit_values env ((fn :: arguments) @ [ items ]) in
  let aimed table name =
    let noted declaration =
      match
        Aims.of_declaration
          ~declared:(fun name -> Scope.find_opt name env.Env.declared)
          ~mapping declaration
      with
      | [] -> None
      | found -> Some (Forms.aim table ~fn:name ~mapping (J.Array (List.map (Aims.expression ~emit:emit_value env) found)))
    in
    Option.fold
      ~none:(Option.bind (Scope.find_opt name env.Env.declared) noted)
      ~some:Option.some
      (Forms.aim_for table ~fn:name ~mapping)
  in
  let aims =
    Option.bind env.Env.forms (fun table -> Option.bind (O.Expr.ident_of fn) (aimed table))
    |> Option.fold ~none:[] ~some:(fun name -> [ J.Identifier name ])
  in
  match values with
  | made :: rest ->
      let given = List.length rest - 1 in
      let front = List.filteri (fun index _ -> index < given) rest in
      let last = List.filteri (fun index _ -> index = given) rest in
      let called = (made :: J.Array front :: last) in
      (statements, J.Array (called @ aims))
  | [] -> (statements, J.Array [])

let emit_hole ~emit_value ~emit_values env (hole : Blocks.hole) =
  match (hole.kind, Blocks.map_call hole.value) with
  | Rows _, Some mapped -> emit_rows ~emit_value ~emit_values env mapped
  | (Rows _ | Text | Attribute | Attributes | Slot _ | Event _ | Children _ | Subtree), (Some _ | None) ->
      emit_value env hole.value

let guard_of env (hole : Blocks.hole) =
  let declared name = Scope.find_opt name env.Env.declared in
  let meanings = Scope.mapi (fun name _ -> Reads.Part (Reads.Read.whole name)) env.Env.scope in
  Blocks.Guard.of_expression ~declared ~meanings hole.value

let emit_watched ~emit_value ~emit_values env index (hole : Blocks.hole) =
  let statements, value = emit_hole ~emit_value ~emit_values env hole in
  let put =
    J.ExprStmt
      (J.call (Names.local Put)
         [ Names.local Block_state; J.int index; value ])
  in
  let watched =
    let seen ({ root; fields } : Reads.Read.t) = List.fold_left J.member (Env.jid_env env root) fields in
    match guard_of env hole with
    | Blocks.Guard.On reads -> List.map seen reads
    | Blocks.Guard.Once -> [ J.bool true ]
    | Blocks.Guard.Always -> []
  in
  (watched, statements @ [ put ])

let emit_refreshes ~emit_value ~emit_values env (holes : Blocks.hole list) =
  let watched = List.mapi (emit_watched ~emit_value ~emit_values env) holes in
  let written seen = String.concat "," (List.map To_string.expr_to_string seen) in
  let rec sweep at pending taken =
    match pending with
    | [] -> List.rev taken
    | ([], body) :: rest -> sweep at rest (([], at, body) :: taken)
    | (seen, body) :: rest ->
        let key = written seen in
        let alike, others =
          List.partition (fun (kept, _) -> String.equal key (written kept)) rest
        in
        let body = List.concat (body :: List.map snd alike) in
        sweep (at + List.length seen) others ((seen, at, body) :: taken)
  in
  sweep 0 watched []
  |> List.concat_map (fun (watched, at, body) ->
         match watched with [] -> body | _ -> guarded_group ~at ~watched body)

let refresher_of ~emit_value ~emit_values env locals (holes : Blocks.hole list) =
  let carrier = Names.local Carrier in
  let unpack index (_, js) =
    J.ConstDecl { name = js; init = J.member carrier (Runtime.Family.member Carried index) }
  in
  let body = emit_refreshes ~emit_value ~emit_values env holes in
  J.Arrow
    {
      params = [ Runtime.Local.to_string Block_state; Runtime.Local.to_string Put; Runtime.Local.to_string Carrier ];
      body = J.ArrowBlock (List.mapi unpack locals @ body);
    }

let emit ~emit_value ~emit_values env (e : O.Expr.t) : (J.stmt list * J.expr) option =
  let shape table (form, holes) =
    let guards = Blocks.Guard.slots (List.map (guard_of env) holes) in
    let name = Forms.name table (Forms.of_form ~guards form holes) in
    let locals = locals_of env holes in
    let refresher =
      Forms.refresher table (refresher_of ~emit_value ~emit_values env locals holes)
    in
    let carried =
      List.mapi (fun index (found, _) -> J.Field (Runtime.Family.member Carried index, Env.jid_env env found)) locals
    in
    ( [],
      J.Object
        ([
           J.Field (Runtime.Field.to_string Tag, J.string Runtime.block);
           Forms.field Form (J.Identifier name);
           Forms.field Refresh (J.Identifier refresher);
         ]
        @ carried) )
  in
  Option.bind env.Env.forms (fun table ->
      let declared name =
        if Scope.mem name env.Env.scope then None else Scope.find_opt name env.Env.declared
      in
      Option.map (shape table) (Blocks.of_expression ~declared e))
