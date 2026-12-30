module J = Ast
module O = Optimized

type t = {
  types : (Data.Name.t, O.Typedecl.t) Hashtbl.t;
  shapes : Data.Name.t -> O.Typedecl.t option;  (** Every type of the program, down to its hidden constructors. *)
  claimed : (string, unit) Hashtbl.t;
  copiers : (string list, string) Hashtbl.t;  (** The function that copies a record, by the labels. *)
  mutable define : J.stmt list;
}

let create ~shapes typedecls =
  let types = Hashtbl.create 16 in
  List.iter
    (fun (decl : O.Typedecl.t) -> Hashtbl.replace types decl.name decl)
    typedecls;
  { types; shapes; claimed = Hashtbl.create 16; copiers = Hashtbl.create 16; define = [] }

let declarations instances = List.rev instances.define

let instance instances name define =
  if not (Hashtbl.mem instances.claimed name) then begin
    Hashtbl.replace instances.claimed name ();
    let definition = define () in
    instances.define <- definition :: instances.define
  end;
  J.Identifier name

let expansion_budget = 8

let is_list_type name = Data.Name.equal name Typed.Type.list_name

let layout_of instances (name : Data.Name.t) arguments =
  Option.bind (Hashtbl.find_opt instances.types name) (fun decl ->
      Option.map O.Typedecl.layout (O.Typedecl.constructors decl ~arguments))

let carries_payload (ctor : O.Typedecl.ctor) = not (List.is_empty ctor.payload)

let every_key keys =
  List.fold_right
    (fun key collected ->
      Option.bind collected (fun rest ->
          Option.map (fun key -> key :: rest) key))
    keys (Some [])

let is_numeric_variable variable =
  match Typed.Variable.constraint_of variable with
  | Some Data.Constraint.Number -> true
  | Some
      ( Data.Constraint.Comparable | Data.Constraint.Appendable
      | Data.Constraint.Comp_appendable )
  | None ->
      false

type product = Tuple | Record [@@deriving to_string]

let rec key (ty : O.Type.t) : string option =
  let applied_to head arguments =
    Option.map
      (fun keys -> String.concat "$" (head :: keys))
      (every_key (List.map key arguments))
  in
  match ty with
  | O.Type.TInt | O.Type.TFloat | O.Type.TChar | O.Type.TStr | O.Type.TBool
  | O.Type.TUnit ->
      Option.map (fun known -> Data.Name.base (Data.Library.Type.name known)) (Primitives.scalar ty)
  | O.Type.TTup components -> applied_to (string_of_product Tuple) components
  | O.Type.TCustom (name, arguments) ->
      applied_to (Names.type_ident name) arguments
  | O.Type.TRecord row ->
      Option.bind (O.Type.Row.closed row) (fun fields ->
          let label (label, part) =
            Option.map (fun found -> label ^ "$" ^ found) (key part)
          in
          Option.map
            (fun keys -> String.concat "$" (string_of_product Record :: keys))
            (every_key (List.map label fields)))
  | O.Type.TVar variable ->
      if is_numeric_variable variable then
        Some (Data.Constraint.name Data.Constraint.Number)
      else None
  | O.Type.TFun _ | O.Type.TRowExtend _ | O.Type.TRowEmpty -> None

let compared_in_place instances =
  let rec within wrappers (operand : O.Type.t) =
    match operand with
    | O.Type.TInt | O.Type.TFloat | O.Type.TChar | O.Type.TStr | O.Type.TBool
    | O.Type.TUnit ->
        true
    | O.Type.TVar variable -> is_numeric_variable variable
    | O.Type.TCustom (name, _) when is_list_type name || Data.Name.Set.mem name wrappers -> false
    | O.Type.TCustom (name, arguments) ->
        Option.fold (layout_of instances name arguments) ~none:false ~some:(function
          | O.Typedecl.Bare { held; _ } -> within (Data.Name.Set.add name wrappers) held
          | O.Typedecl.Tagged ctors -> not (List.exists carries_payload ctors))
    | O.Type.TFun _ | O.Type.TTup _ | O.Type.TRecord _ | O.Type.TRowExtend _
    | O.Type.TRowEmpty ->
        false
  in
  within Data.Name.Set.empty

let product_parts (ty : O.Type.t) =
  let at index subject = J.at_index subject index in
  let field label subject = J.member subject label in
  match ty with
  | O.Type.TTup components ->
      Some (List.mapi (fun index part -> (at index, part)) components)
  | O.Type.TRecord row ->
      Option.map
        (List.map (fun (label, part) -> (field label, part)))
        (O.Type.Row.closed row)
  | O.Type.TVar _ | O.Type.TInt | O.Type.TFloat | O.Type.TChar | O.Type.TStr
  | O.Type.TBool | O.Type.TUnit | O.Type.TFun _ | O.Type.TCustom _
  | O.Type.TRowExtend _ | O.Type.TRowEmpty ->
      None

let parts_within_budget ~budget operand =
  match product_parts operand with
  | Some parts when List.length parts <= budget -> Some parts
  | Some _ | None -> None

let conjunction = function
  | [] -> J.bool true
  | first :: rest -> List.fold_left (J.binary J.And) first rest

let strictly = function
  | J.LessThanOrEqual -> J.LessThan
  | J.GreaterThanOrEqual -> J.GreaterThan
  | operator -> operator

let operator_admits_equality = function
  | J.LessThanOrEqual | J.GreaterThanOrEqual -> true
  | J.Plus | J.Minus | J.Multiply | J.Divide | J.Modulo | J.Exponent | J.BitOr
  | J.BitAnd | J.BitXor | J.ShiftLeft | J.ShiftRight | J.ShiftRightZf | J.Equal | J.NotEqual | J.StrictEqual | J.StrictNotEqual | J.LessThan
  | J.GreaterThan | J.And | J.Or ->
      false

let structurally instances ~budget operand ~in_place ~combining ~otherwise =
  if compared_in_place instances operand then in_place ()
  else
    match parts_within_budget ~budget operand with
    | Some parts -> combining ~budget:(budget - List.length parts) parts
    | None -> otherwise ()

let arrow parameters body =
  J.Arrow { params = List.map Runtime.Local.to_string parameters; body = J.ArrowBlock body }

let define instances name body =
  instance instances name (fun () -> J.ConstDecl { name; init = body () })

let copier instances labels =
  let name =
    match Hashtbl.find_opt instances.copiers labels with
    | Some name -> name
    | None ->
        let name = Runtime.Family.member Copy (Hashtbl.length instances.copiers) in
        Hashtbl.replace instances.copiers labels name;
        name
  in
  define instances name (fun () ->
      let field label = J.Field (label, J.member (Names.local Value) label) in
      J.arrow_of_body [ Runtime.Local.to_string Value ] [ J.Return (Some (J.Object (List.map field labels))) ])

let define_for instances prefix ~keyed_by body =
  Option.map (fun found -> define instances (Runtime.Instance.to_string prefix ^ found) body) (key keyed_by)

(** How a part of a type leads back to the type. *)
type recursion = Itself | In_list | Through_others | Absent

(** How two values compare one part of their payloads. *)
type comparison =
  | Now of J.expr
  | Later of J.expr list  (** Both sides wait among the pending ones. *)
  | Items_later of J.expr  (** The items wait, and the lengths are compared now. *)

let recursion_of instances (operand : O.Type.t) part =
  let rec reach found ty =
    match O.Type.head ty with
    | O.Type.TCustom (name, arguments) when not (Data.Name.Set.mem name found) ->
        let ctors =
          Option.bind (Hashtbl.find_opt instances.types name) (O.Typedecl.constructors ~arguments)
          |> Option.value ~default:[]
        in
        let held = List.concat_map (fun (ctor : O.Typedecl.ctor) -> ctor.payload) ctors in
        List.fold_left reach (Data.Name.Set.add name found) (arguments @ held)
    | inner -> List.fold_left reach found (O.Type.children inner)
  in
  let itself ty = Option.equal String.equal (key operand) (key ty) in
  match (operand, part) with
  | O.Type.TCustom (name, _), _ when not (Data.Name.Set.mem name (reach Data.Name.Set.empty part)) -> Absent
  | O.Type.TCustom _, _ when itself part -> Itself
  | O.Type.TCustom _, O.Type.TCustom (list, [ element ]) when is_list_type list && itself element -> In_list
  | O.Type.TCustom _, _ -> Through_others
  | _ -> Absent

let head_of subject = Names.field (Names.local subject) Head

let walking_both_lists step =
  let is_cons subject = J.binary J.StrictNotEqual (Names.local subject) (J.int 0) in
  [
    J.VarDecl { name = Runtime.Local.to_string Left; init = Some (Names.local Xs) };
    J.VarDecl { name = Runtime.Local.to_string Right; init = Some (Names.local Ys) };
    J.While
      {
        test = J.binary J.And (is_cons Left) (is_cons Right);
        body =
          step
          @ [
              J.assign (Runtime.Local.to_string Left) (Names.field (Names.local Left) Tail);
              J.assign (Runtime.Local.to_string Right) (Names.field (Names.local Right) Tail);
            ];
      };
  ]

let returning_first_difference name order =
  [
    J.ConstDecl { name; init = order };
    J.returning_when
      (J.binary J.StrictNotEqual (J.Identifier name) (J.int 0))
      (J.Identifier name);
  ]

let list_append () =
  let cell head tail = J.Object [ J.Field (Runtime.Field.to_string Head, head); J.Field (Runtime.Field.to_string Tail, tail) ] in
  let assign target value =
    J.ExprStmt (J.Assignment { left = target; right = value })
  in
  arrow
    Runtime.Local.[ Xs; Ys ]
    [
      J.returning_when
        (J.binary J.StrictEqual (Names.local Xs) (J.int 0))
        (Names.local Ys);
      J.ConstDecl
        { name = Runtime.Local.to_string Root; init = cell (head_of Xs) (Names.local Ys) };
      J.VarDecl { name = Runtime.Local.to_string Last; init = Some (Names.local Root) };
      J.VarDecl
        { name = Runtime.Local.to_string Rest; init = Some (Names.field (Names.local Xs) Tail) };
      J.While
        {
          test = J.binary J.StrictNotEqual (Names.local Rest) (J.int 0);
          body =
            [
              J.ConstDecl
                {
                  name = Runtime.Local.to_string Copied;
                  init = cell (head_of Rest) (Names.local Ys);
                };
              assign (Names.field (Names.local Last) Tail) (Names.local Copied);
              J.assign (Runtime.Local.to_string Last) (Names.local Copied);
              J.assign (Runtime.Local.to_string Rest) (Names.field (Names.local Rest) Tail);
            ];
        };
      J.Return (Some (Names.local Root));
    ]

let rec equality_of instances ~budget (operand : O.Type.t) left right =
  structurally instances ~budget operand
    ~in_place:(fun () -> J.binary J.StrictEqual left right)
    ~combining:(fun ~budget parts ->
      let compare (read, part) =
        equality_of instances ~budget part (read left) (read right)
      in
      conjunction (List.map compare parts))
    ~otherwise:(fun () ->
      J.call
        (Option.value
           (equality_instance instances operand)
           ~default:(Names.runtime_reference Equal))
        [ left; right ])

and three_way_of instances (operand : O.Type.t) left right =
  if compared_in_place instances operand then
    J.Conditional
      {
        test = J.binary J.StrictEqual left right;
        consequent = J.int 0;
        alternate =
          J.Conditional
            {
              test = J.binary J.LessThan left right;
              consequent = J.Unary { op = J.Negative; arg = J.int 1 };
              alternate = J.int 1;
            };
      }
  else
    J.call
      (Option.value
         (ordering_instance instances operand)
         ~default:(Names.runtime_reference Compare))
      [ left; right ]

and ordering_of instances ~budget ~operator (operand : O.Type.t) left right =
  structurally instances ~budget operand
    ~in_place:(fun () -> J.binary operator left right)
    ~combining:(fun ~budget parts ->
      let rec lexicographic = function
        | [] -> J.bool (operator_admits_equality operator)
        | [ (read, last) ] ->
            ordering_of instances ~budget ~operator last (read left)
              (read right)
        | (read, part) :: rest ->
            J.Conditional
              {
                test = equality_of instances ~budget part (read left) (read right);
                consequent = lexicographic rest;
                alternate =
                  ordering_of instances ~budget ~operator:(strictly operator)
                    part (read left) (read right);
              }
      in
      lexicographic parts)
    ~otherwise:(fun () ->
      J.binary operator
        (J.call
           (Option.value
              (ordering_instance instances operand)
              ~default:(Names.runtime_reference Compare))
           [ left; right ])
        (J.int 0))

and equality_instance instances (operand : O.Type.t) =
  match operand with
  | O.Type.TCustom (name, [ element ]) when is_list_type name ->
      define_for instances List_equality ~keyed_by:element
        (list_equality instances element)
  | O.Type.TCustom (name, arguments) ->
      Option.bind (layout_of instances name arguments) (fun layout ->
          match layout with
          | O.Typedecl.Tagged ctors ->
              define_for instances Equality ~keyed_by:operand (variant_equality instances operand ctors)
          | O.Typedecl.Bare { held; _ } -> begin
              match recursion_of instances operand held with
              | Itself | In_list | Through_others -> None
              | Absent -> define_for instances Equality ~keyed_by:operand (product_equality instances [ (Fun.id, held) ])
            end)
  | O.Type.TTup _ | O.Type.TRecord _ ->
      Option.bind (product_parts operand) (fun parts ->
          define_for instances Equality ~keyed_by:operand
            (product_equality instances parts))
  | O.Type.TVar _ | O.Type.TInt | O.Type.TFloat | O.Type.TChar | O.Type.TStr
  | O.Type.TBool | O.Type.TUnit | O.Type.TFun _ | O.Type.TRowExtend _
  | O.Type.TRowEmpty ->
      None

and ordering_instance instances (operand : O.Type.t) =
  match operand with
  | O.Type.TCustom (name, [ element ]) when is_list_type name ->
      define_for instances List_order ~keyed_by:element
        (list_order instances element)
  | O.Type.TTup _ ->
      Option.bind (product_parts operand) (fun parts ->
          define_for instances Order ~keyed_by:operand
            (product_order instances parts))
  | O.Type.TVar _ | O.Type.TInt | O.Type.TFloat | O.Type.TChar | O.Type.TStr
  | O.Type.TBool | O.Type.TUnit | O.Type.TFun _ | O.Type.TCustom _
  | O.Type.TRecord _ | O.Type.TRowExtend _ | O.Type.TRowEmpty ->
      None

and list_equality instances element () =
  arrow
    Runtime.Local.[ Xs; Ys ]
    (walking_both_lists
      [
        J.returning_when
          (J.Unary
             {
               op = J.Not;
               arg =
                 equality_of instances ~budget:expansion_budget element
                   (head_of Left) (head_of Right);
             })
          (J.bool false);
      ]
    @ [
        J.Return
          (Some
             (J.binary J.StrictEqual (Names.local Left)
                (Names.local Right)));
      ])

and list_order instances element () =
  let exhaustion subject other =
    J.Conditional
      {
        test = J.binary J.StrictNotEqual (Names.local subject) (J.int 0);
        consequent = J.int 1;
        alternate =
          J.Conditional
            {
              test = J.binary J.StrictNotEqual (Names.local other) (J.int 0);
              consequent = J.Unary { op = J.Negative; arg = J.int 1 };
              alternate = J.int 0;
            };
      }
  in
  arrow
    Runtime.Local.[ Xs; Ys ]
    (walking_both_lists
      (returning_first_difference (Runtime.Local.to_string Ordering)
         (three_way_of instances element (head_of Left) (head_of Right)))
    @ [ J.Return (Some (exhaustion Left Right)) ])

and product_equality instances parts () =
  let compare (read, part) =
    equality_of instances ~budget:max_int part
      (read (Names.local A))
      (read (Names.local B))
  in
  arrow Runtime.Local.[ A; B ] [ J.Return (Some (conjunction (List.map compare parts))) ]

and product_order instances parts () =
  let compare index (read, part) =
    returning_first_difference
      (Runtime.Family.member Order index)
      (three_way_of instances part
         (read (Names.local A))
         (read (Names.local B)))
  in
  arrow
    Runtime.Local.[ A; B ]
    (List.concat (List.mapi compare parts) @ [ J.Return (Some (J.int 0)) ])

and variant_equality instances operand ctors () =
  let identical = J.binary J.StrictEqual (Names.local A) (Names.local B) in
  let returning_unless test result =
    J.returning_when (J.Unary { op = J.Not; arg = test }) result
  in
  let compare_payload (ctor : O.Typedecl.ctor) =
    let compare index part =
      let side subject = J.member (Names.local subject) (Runtime.Family.member Payload index) in
      let sides = [ side A; side B ] in
      match recursion_of instances operand part with
      | Itself -> Later sides
      | In_list -> Items_later (J.call (Names.runtime_reference List_pending) (sides @ [ Names.local Pending ]))
      | Through_others -> Now (J.call (Names.runtime_reference Equal) sides)
      | Absent -> Now (equality_of instances ~budget:expansion_budget part (side A) (side B))
    in
    List.mapi compare ctor.payload
  in
  let payloads = List.map (fun ctor -> (ctor, compare_payload ctor)) (List.filter carries_payload ctors) in
  let answer comparisons =
    let now = List.filter_map (function Now test -> Some test | Later _ | Items_later _ -> None) comparisons in
    let items = List.filter_map (function Items_later test -> Some test | Now _ | Later _ -> None) comparisons in
    match List.concat_map (function Later sides -> sides | Now _ | Items_later _ -> []) comparisons with
    | [] -> [ J.Return (Some (conjunction (now @ items))) ]
    | later ->
        let guard = if List.is_empty now then [] else [ returning_unless (conjunction now) (J.bool false) ] in
        let push = J.ExprStmt (J.call (J.read (Names.local Pending) Push) later) in
        guard @ [ push; J.Return (Some (conjunction items)) ]
  in
  let tag subject = Names.field (Names.local subject) Tag in
  let rec cases = function
    | [] -> []
    | [ (_, comparisons) ] -> [ { J.test = None; consequent = answer comparisons } ]
    | ((ctor : O.Typedecl.ctor), comparisons) :: rest ->
        { J.test = Some (J.string (Data.Name.base ctor.id)); consequent = answer comparisons } :: cases rest
  in
  let guards =
    [
      returning_unless (J.is_of_kind Object (Names.local A)) identical;
      returning_unless (J.is_of_kind Object (Names.local B)) (J.bool false);
    ]
  in
  let body =
    match payloads with
    | [] -> [ J.Return (Some identical) ]
    | [ (_, comparisons) ] -> guards @ answer comparisons
    | _ :: _ :: _ ->
        guards
        @ [
            J.returning_when (J.binary J.StrictNotEqual (tag A) (tag B)) (J.bool false);
            J.Switch { discriminant = tag A; cases = cases payloads };
          ]
  in
  let waits = function Later _ | Items_later _ -> true | Now _ -> false in
  if List.exists (fun (_, comparisons) -> List.exists waits comparisons) payloads then
    J.call (Names.runtime_reference Deep_equal) [ arrow Runtime.Local.[ A; B; Pending ] body ]
  else arrow Runtime.Local.[ A; B ] body

let append_instance instances (operand : O.Type.t) =
  match operand with
  | O.Type.TCustom (name, [ _ ]) when is_list_type name ->
      Some (define instances
           (Runtime.Instance.to_string Append ^ Data.Name.base (Data.Library.Type.name List))
           list_append)
  | O.Type.TVar _ | O.Type.TInt | O.Type.TFloat | O.Type.TChar | O.Type.TStr
  | O.Type.TBool | O.Type.TUnit | O.Type.TFun _ | O.Type.TTup _
  | O.Type.TCustom _ | O.Type.TRecord _ | O.Type.TRowExtend _
  | O.Type.TRowEmpty ->
      None

let append instances (operand : O.Type.t) left right =
  match operand with
  | O.Type.TStr -> J.binary J.Plus left right
  | O.Type.TVar _ | O.Type.TInt | O.Type.TFloat | O.Type.TChar | O.Type.TBool
  | O.Type.TUnit | O.Type.TFun _ | O.Type.TTup _ | O.Type.TCustom _
  | O.Type.TRecord _ | O.Type.TRowExtend _ | O.Type.TRowEmpty ->
      J.call
        (Option.value
           (append_instance instances operand)
           ~default:(Names.runtime_reference Append))
        [ left; right ]

let equality instances operand left right =
  equality_of instances ~budget:expansion_budget operand left right

let inequality instances operand left right =
  if compared_in_place instances operand then J.binary J.StrictNotEqual left right
  else J.Unary { op = J.Not; arg = equality instances operand left right }

let order instances operand operator left right =
  ordering_of instances ~budget:expansion_budget ~operator operand left right

let integer_division left right =
  J.binary J.BitOr (J.binary J.Divide left right) (J.int 0)

let lower instances ~(operand : O.Type.t) :
    Data.Operator.t -> J.expr -> J.expr -> J.expr = function
  | Add -> J.binary J.Plus
  | Subtract -> J.binary J.Minus
  | Multiply -> J.binary J.Multiply
  | Divide -> J.binary J.Divide
  | Integer_divide -> integer_division
  | Power -> J.binary J.Exponent
  | Append -> append instances operand
  | Equal -> equality instances operand
  | Not_equal -> inequality instances operand
  | Less -> order instances operand J.LessThan
  | Less_or_equal -> order instances operand J.LessThanOrEqual
  | Greater -> order instances operand J.GreaterThan
  | Greater_or_equal -> order instances operand J.GreaterThanOrEqual
  | Conjunction -> J.binary J.And
  | Disjunction -> J.binary J.Or

let reads_operands_twice instances (operand : O.Type.t)
    (operator : Data.Operator.t) =
  let expands () =
    (not (compared_in_place instances operand))
    && Option.is_some (parts_within_budget ~budget:expansion_budget operand)
  in
  match operator with
  | Equal | Not_equal | Less | Less_or_equal | Greater | Greater_or_equal ->
      expands ()
  | Add | Subtract | Multiply | Divide | Integer_divide | Power | Append
  | Conjunction | Disjunction ->
      false
