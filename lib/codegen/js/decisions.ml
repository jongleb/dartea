module J = Ast
module DT = After_typed.Exhaustive.Decision_tree
module Occ = After_typed.Exhaustive.Occurrence
module DS = After_typed.Exhaustive.Share

let occ_expr root (o : Occ.t) : J.expr =
  List.fold_left
    (fun e step ->
      match step with
      | Occ.Payload i -> J.member e (Runtime.Family.member Payload i)
      | Occ.Index i -> J.at_index e i
      | Occ.Field f -> J.member e f
      | Occ.Hd -> Names.field e Head
      | Occ.Tl -> Names.field e Tail)
    root o

let ctor_literal name =
  match Primitives.bool_of_constructor name with
  | Some truth -> J.Bool truth
  | None -> J.String (Names.nullary_text name)

let js_eq left literal = J.binary J.StrictEqual left (J.Literal literal)

let test_expr env occ_e (test : DT.test) : J.expr =
  match test with
  | DT.Test_ctor name -> js_eq occ_e (ctor_literal name)
  | DT.Test_tag name ->
      if Names.omits_tag env.Env.names name then J.is_of_kind Object occ_e
      else js_eq (Names.field occ_e Tag) (J.String (Data.Name.base name))
  | DT.Test_int n -> js_eq occ_e (J.Int n)
  | DT.Test_str s -> js_eq occ_e (J.String s)
  | DT.Test_chr c -> js_eq occ_e (J.String c)
  | DT.Test_nil -> js_eq occ_e (J.Int 0)
  | DT.Test_cons -> J.binary J.StrictNotEqual occ_e (J.int 0)

(** What a [switch] looks at: [By_either] is for a type with both payload and nullary constructors. *)
type discriminant = By_tag | By_value | By_either

let switch_key env (test : DT.test) : (discriminant * J.literal) option =
  match test with
  | DT.Test_tag n when not (Names.omits_tag env.Env.names n) ->
      Some (By_tag, J.String (Data.Name.base n))
  | DT.Test_tag _ -> None
  | DT.Test_ctor n when not (Names.is_bool_constructor n) ->
      Some (By_value, J.String (Names.nullary_text n))
  | DT.Test_int n -> Some (By_value, J.Int n)
  | DT.Test_str s -> Some (By_value, J.String s)
  | DT.Test_chr c -> Some (By_value, J.String c)
  | DT.Test_ctor _ | DT.Test_nil | DT.Test_cons -> None

let widest_chain = 8

let switch_plan env occ_e (branches : (DT.test * DT.t) list) : (J.expr * (J.literal * DT.t) list) option =
  let agree one other =
    match (one, other) with
    | By_tag, By_tag -> By_tag
    | By_value, By_value -> By_value
    | (By_tag | By_value | By_either), (By_tag | By_value | By_either) -> By_either
  in
  let keyed (test, subtree) =
    Option.map (fun (kind, literal) -> (kind, (literal, subtree))) (switch_key env test)
  in
  let kinds, cases = List.split (List.filter_map keyed branches) in
  match kinds with
  | first :: (_ :: _ as rest) when List.compare_lengths cases branches = 0 -> begin
      match List.fold_left agree first rest with
      | By_tag -> Some (Names.field occ_e Tag, cases)
      | By_value -> Some (occ_e, cases)
      | By_either when List.compare_length_with cases widest_chain <= 0 -> None
      | By_either ->
          let test = J.is_of_kind Object occ_e in
          Some (J.Conditional { test; consequent = Names.field occ_e Tag; alternate = occ_e }, cases)
    end
  | _ -> None

let match_failure =
  [
    J.Throw
      (J.New
         {
           callee = J.global Error;
           args = [ J.string "Pattern match failed" ];
         });
  ]

(** Where control goes after a branch of a match. *)
type exit = Leaves | Falls_through

let lower env root ~exit ~taken (plan : DS.t) (tree : DT.t) : J.stmt list =
  let fresh family index = Names.fresh env.Env.names (Runtime.Family.member family index) in
  let labels = List.map (fun (id, _) -> (id, fresh Shared_branch id)) (DS.nodes plan) in
  let exit, taken, close =
    match (exit, labels) with
    | Leaves, _ | Falls_through, [] -> (exit, taken, Fun.id)
    | Falls_through, _ :: _ ->
        let label = fresh Match_end 0 in
        ( Leaves,
          (fun env action -> taken env action @ [ J.Break label ]),
          fun body -> [ J.Labeled { label; body } ] )
  in
  let rec branch node =
    match DS.id_of plan node with Some id -> [ J.Break (List.assoc id labels) ] | None -> whole node
  and whole = function
    | DT.Fail -> match_failure
    | DT.Leaf { action; bindings } ->
        let env, bound =
          Env.bind_binds env (List.map (fun (name, occurrence) -> (Data.Name.local name, occ_expr root occurrence)) bindings)
        in
        bound @ taken env action
    | DT.Switch { occurrence; branches; default } -> begin
        let subject = occ_expr root occurrence in
        let plan = match exit with Leaves -> switch_plan env subject branches | Falls_through -> None in
        match plan with
        | Some (discriminant, cases) ->
            let case (literal, node) = { J.test = Some (J.Literal literal); consequent = branch node } in
            let default_case node = { J.test = None; consequent = branch node } in
            let default = Option.to_list (Option.map default_case default) in
            [ J.Switch { discriminant; cases = List.map case cases @ default } ]
        | None ->
            let rec chain = function
              | [] -> Option.fold ~none:match_failure ~some:branch default
              | [ (_, node) ] when Option.is_none default -> branch node
              | (test, node) :: rest ->
                  [
                    J.If
                      {
                        test = test_expr env subject test;
                        consequent = branch node;
                        alternate = Some (chain rest);
                      };
                  ]
            in
            chain branches
      end
  in
  close
    (List.fold_right
       (fun (id, node) inside -> J.Labeled { label = List.assoc id labels; body = inside } :: whole node)
       (DS.nodes plan) (whole tree))
