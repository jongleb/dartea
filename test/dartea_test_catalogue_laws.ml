open QCheck2

type typ =
  | Named of string * typ list
  | Arrow of typ * typ
  | Tuple of typ list
  | Record of (string * typ) list
  | Variable of { identity : int; constrained : Data.Constraint.t option }

type entry = { written : string; takes : typ list; gives : typ }

module Held = Map.Make (Int)

let rec typ_of (typ : Typed.Type.t) =
  match Typed.Type.head typ with
  | TInt -> Named ("Int", [])
  | TFloat -> Named ("Float", [])
  | TChar -> Named ("Char", [])
  | TBool -> Named ("Bool", [])
  | TStr -> Named ("String", [])
  | TUnit -> Tuple []
  | TFun (taken, given) -> Arrow (typ_of taken, typ_of given)
  | TTup items -> Tuple (List.map typ_of items)
  | TCustom (name, arguments) -> Named (Data.Name.to_string name, List.map typ_of arguments)
  | (TRecord _ | TRowExtend _ | TRowEmpty) as row ->
      Record (List.map (fun (label, field) -> (label, typ_of field)) (Typed.Type.Row.by_name (Typed.Type.Row.flat row)))
  | TVar variable ->
      Variable { identity = Typed.Variable.identity variable; constrained = Typed.Variable.constraint_of variable }

let rec entry written = function
  | Arrow (taken, rest) ->
      let inside = entry written rest in
      { inside with takes = taken :: inside.takes }
  | (Named _ | Tuple _ | Record _ | Variable _) as gives -> { written; takes = []; gives }

let interfaces =
  let inner = [ "Elm.JsArray"; "Html.Split"; "Url.Parser.Internal"; "WebGL.Internal" ] in
  lazy
    (let ordered =
       match Canonical.Module.in_dependency_order (Lazy.force Dartea.Compiler.prelude_modules) with
       | Ok ordered -> ordered
       | Error (Canonical.Module.Import_cycle modules) -> failwith (String.concat " " modules)
     in
     List.fold_left
       (fun (dependencies, interfaces) module_ ->
         match
           Dartea.Compiler.resolved_against ~platform_kernel:Dartea.Compiler.Js_backend.platform_kernel dependencies module_
         with
         | Error _ -> failwith ("the prelude does not resolve: " ^ module_.name)
         | Ok resolved ->
             let imports = Dartea.Compiler.imported_interfaces resolved interfaces in
             let own = Infer.Declarations.interface_of resolved (Infer.Declarations.infer_toplevel ~imports resolved) in
             let known = List.concat_map (fun (interface : Interface.t) -> interface.type_aliases) imports in
             (resolved :: dependencies, { own with type_aliases = own.type_aliases @ known } :: interfaces))
       ([], []) ordered
     |> snd
     |> List.filter (fun (interface : Interface.t) -> not (List.mem interface.module_name inner)))

let constructors_of (declared : Canonical.Typedecl.t) =
  let parameters, constructors = Infer.Type_env.typedecl_payloads declared in
  let gives = Typed.Type.TCustom (declared.name, List.map (fun parameter -> Typed.Type.TVar parameter) parameters) in
  List.map
    (fun (name, payload) ->
      entry (Data.Name.to_string name)
        (typ_of (List.fold_right (fun taken given -> Typed.Type.TFun (taken, given)) payload gives)))
    constructors

let functions =
  lazy
    (List.concat_map
       (fun (interface : Interface.t) ->
         let known = Dartea_test_parity.recorded interface.module_name in
         List.filter_map
           (fun ({ name; scheme = Scheme (_, typ) } : Interface.value) ->
             if List.mem (Data.Name.base name) known then Some (entry (Data.Name.to_string name) (typ_of typ)) else None)
           interface.values)
       (Lazy.force interfaces)
    |> List.filter (fun { written; _ } ->
           (not (String.starts_with ~prefix:"Debug." written))
           && match written.[String.length written - 1] with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true | _ -> false))

let catalogue =
  lazy
    (Lazy.force functions
    @ List.concat_map
        (fun (interface : Interface.t) -> List.concat_map constructors_of interface.types)
        (Lazy.force interfaces))

let rec apply held = function
  | Named (name, arguments) -> Named (name, List.map (apply held) arguments)
  | Arrow (taken, given) -> Arrow (apply held taken, apply held given)
  | Tuple items -> Tuple (List.map (apply held) items)
  | Record fields -> Record (List.map (fun (label, field) -> (label, apply held field)) fields)
  | Variable { identity; _ } as variable -> Option.value ~default:variable (Held.find_opt identity held)

let rec comparable = function
  | Named (("Int" | "Float" | "Char" | "String"), []) -> true
  | Named ("List", [ item ]) -> comparable item
  | Tuple (_ :: _ as items) -> List.for_all comparable items
  | Named _ | Arrow _ | Tuple [] | Record _ | Variable _ -> false

let rec matched held (pattern, ground) =
  let fits typ (constrained : Data.Constraint.t) =
    match (constrained, typ) with
    | Number, Named (("Int" | "Float"), []) -> true
    | Comparable, _ -> comparable typ
    | Appendable, Named (("String" | "List"), _) -> true
    | Comp_appendable, Named (("String" | "List"), _) -> comparable typ
    | (Number | Appendable | Comp_appendable), _ -> false
  in
  let both held pairs = List.fold_left (fun held pair -> Option.bind held (fun held -> matched held pair)) (Some held) pairs in
  match (pattern, ground) with
  | Variable { identity; constrained }, _ -> begin
      match Held.find_opt identity held with
      | Some found -> if found = ground then Some held else None
      | None ->
          if Option.fold ~none:true ~some:(fits ground) constrained then Some (Held.add identity ground held) else None
    end
  | Named (one, ours), Named (other, theirs) when String.equal one other && List.compare_lengths ours theirs = 0 ->
      both held (List.combine ours theirs)
  | Arrow (taken, given), Arrow (taken', given') -> both held [ (taken, taken'); (given, given') ]
  | Tuple ours, Tuple theirs when List.compare_lengths ours theirs = 0 -> both held (List.combine ours theirs)
  | Record ours, Record theirs when List.equal String.equal (List.map fst ours) (List.map fst theirs) ->
      both held (List.combine (List.map snd ours) (List.map snd theirs))
  | (Named _ | Arrow _ | Tuple _ | Record _), _ -> None

let pick state items = List.nth items (Random.State.int state (List.length items))

let shuffled state items =
  List.map (fun item -> (Random.State.bits state, item)) items
  |> List.sort (fun (one, _) (other, _) -> Int.compare one other)
  |> List.map snd

let integer = Named ("Int", [])
let text = Named ("String", [])
let list item = Named ("List", [ item ])

let grounded state held typ =
  let choices (constrained : Data.Constraint.t option) =
    match constrained with
    | Some Number -> [ integer; Named ("Float", []) ]
    | Some Comparable -> [ integer; text; Named ("Float", []); Named ("Char", []); Tuple [ integer; text ]; list integer ]
    | Some (Appendable | Comp_appendable) -> [ text; list integer ]
    | None ->
        [ integer; text; Named ("Bool", []); Tuple []; list text; Tuple [ integer; text ]; Record [ ("a", integer); ("b", text) ] ]
  in
  let rec go held = function
    | Variable { identity; constrained } ->
        if Held.mem identity held then held else Held.add identity (pick state (choices constrained)) held
    | Named (_, inside) | Tuple inside -> List.fold_left go held inside
    | Arrow (taken, given) -> go (go held taken) given
    | Record fields -> List.fold_left (fun held (_, field) -> go held field) held fields
  in
  go held typ

let any_text =
  [ "\"\""; "\"a\""; "\"abc\""; "\" b a \""; "\"12\""; "\"-7.5e1\""; "\"0x1F\""; "\"A,b,,c\""; "\"é😀z\""; "\"a\\nb\\tc\""; "\"\\u{000D}\\u{000D}\\nß \\u{00A0}ΑΣ\\u{2028}\"";
    "\"[1,2,3]\""; "\"{\\\"a\\\":1,\\\"b\\\":\\\"x\\\"}\""; "\"null\""; "\"true\""; "\"\\\"q\\\"\"";
    "\"https://a.b:80/c/7?d=e&d=3#f\""; "\"%20%C3%A9+%zz\""; "\"[a-c]+\""; "\"(b)|(c)?\""; "\"-- x\\n{- y -} 5\"" ]

let every make items =
  List.fold_right (fun item rest -> Option.bind (make item) (fun made -> Option.map (List.cons made) rest)) items (Some [])

let applied written = function [] -> written | arguments -> Printf.sprintf "(%s)" (String.concat " " (written :: arguments))

let rec suffixes candidate =
  match List.rev candidate.takes with
  | [] -> [ candidate ]
  | last :: earlier -> candidate :: suffixes { candidate with takes = List.rev earlier; gives = Arrow (last, candidate.gives) }

let head = function
  | Named (name, _) -> name
  | Arrow _ -> "->"
  | Tuple _ -> "()"
  | Record _ -> "{}"
  | Variable _ -> "_"

let ends =
  lazy
    (let found = Hashtbl.create 256 in
     List.iter
       (fun candidate -> Hashtbl.add found (head candidate.gives) candidate)
       (List.concat_map suffixes (Lazy.force catalogue));
     found)

let literal state ~texts = function
  | Named ("Int", []) ->
      let number = pick state [ Random.State.int state 6; Random.State.int state 6; Random.State.int state 14 - 4; 31; 32; 63 ] in
      Some (if number < 0 then Printf.sprintf "(%d)" number else string_of_int number)
  | Named ("Float", []) ->
      Some (pick state [ "0.0"; "1.0"; "0.5"; "(-1.5)"; "2.75"; "(-0.1)"; "10.0"; "1.0e-3"; "1234.5678"; "(-3.0)" ])
  | Named ("Bool", []) -> Some (pick state [ "True"; "False" ])
  | Named ("Char", []) -> Some (pick state [ "'a'"; "'Z'"; "'0'"; "' '"; "'\\n'"; "'é'"; "'ß'"; "'\\u{00A0}'"; "'😀'"; "'-'"; "'/'" ])
  | Named ("String", []) -> Some (pick state texts)
  | Tuple [] -> Some "()"
  | Named _ | Arrow _ | Tuple _ | Record _ | Variable _ -> None

let rec made state ~texts ~scope ~fuel goal =
  let inside goal = made state ~texts ~scope ~fuel:(fuel - 1) goal in
  let from_scope () = match List.filter (fun (_, typ) -> typ = goal) scope with [] -> None | held -> Some (fst (pick state held)) in
  let plain () =
    match goal with
    | Arrow (taken, given) ->
        let name = Printf.sprintf "v%d" (List.length scope) in
        made state ~texts ~scope:((name, taken) :: scope) ~fuel:(fuel - 1) given
        |> Option.map (Printf.sprintf "(\\%s -> %s)" name)
    | Tuple (_ :: _ as items) ->
        every inside items |> Option.map (fun items -> Printf.sprintf "( %s )" (String.concat ", " items))
    | Record fields ->
        every (fun (label, field) -> Option.map (Printf.sprintf "%s = %s" label) (inside field)) fields
        |> Option.map (fun fields -> Printf.sprintf "{ %s }" (String.concat ", " fields))
    | Named ("List", [ item ]) ->
        every inside (List.init (Random.State.int state 4) (Fun.const item))
        |> Option.map (fun items -> Printf.sprintf "[ %s ]" (String.concat ", " items))
    | Named _ | Tuple [] | Variable _ -> literal state ~texts goal
  in
  let called () =
    if fuel < -2 then None
    else
      let known = Hashtbl.find_all (Lazy.force ends) in
      List.filter_map
        (fun candidate -> Option.map (fun held -> (candidate, held)) (matched Held.empty (candidate.gives, goal)))
        (known (head goal) @ if Random.State.int state 12 = 0 then known "_" else [])
      |> shuffled state
      |> List.sort (fun (one, _) (other, _) ->
             if fuel > 0 then 0 else List.compare_lengths one.takes other.takes)
      |> List.to_seq |> Seq.take 6
      |> Seq.find_map (fun (candidate, held) -> call state ~texts ~scope ~fuel held candidate)
  in
  let ways = if fuel > 0 && Random.State.int state 5 > 1 then [ called; from_scope; plain ] else [ from_scope; plain; called ] in
  List.find_map (fun way -> way ()) ways

and call state ~texts ~scope ~fuel held { written; takes; gives = _ } =
  let held = List.fold_left (grounded state) held takes in
  every (fun taken -> made state ~texts ~scope ~fuel:(fuel - 1) (apply held taken)) takes |> Option.map (applied written)

let open_types =
  lazy
    (List.concat_map
       (fun (interface : Interface.t) ->
         List.filter_map
           (fun (declared : Canonical.Typedecl.t) ->
             if List.is_empty declared.ctors then None else Some (Data.Name.to_string declared.name))
           interface.types)
       (Lazy.force interfaces)
    |> List.append [ "Int"; "Float"; "Bool"; "Char"; "String"; "List"; "Dict.Dict"; "Set.Set"; "Array.Array"; "Time.Posix" ])

let rec plain_to_see = function
  | Named (name, inside) -> List.mem name (Lazy.force open_types) && List.for_all plain_to_see inside
  | Tuple inside -> List.for_all plain_to_see inside
  | Record fields -> List.for_all (fun (_, field) -> plain_to_see field) fields
  | Arrow _ | Variable _ -> false

let rec observed state ~steps (written, typ) =
  if plain_to_see typ then Some (written, typ)
  else if steps = 0 then None
  else
    let taking candidate =
      List.mapi (fun at taken -> (at, taken)) candidate.takes
      |> List.filter_map (fun (at, taken) ->
             match taken with
             | Variable _ -> None
             | Named _ | Arrow _ | Tuple _ | Record _ ->
                 Option.map (fun held -> (candidate, at, held)) (matched Held.empty (taken, typ)))
    in
    Lazy.force catalogue
    |> List.concat_map taking |> shuffled state
    |> List.map (fun (candidate, at, held) -> (candidate, at, List.fold_left (grounded state) held (candidate.gives :: candidate.takes)))
    |> List.stable_sort (fun (one, _, held) (other, _, held') ->
           Bool.compare (plain_to_see (apply held' other.gives)) (plain_to_see (apply held one.gives)))
    |> List.to_seq |> Seq.take 5
    |> Seq.find_map (fun (candidate, at, held) ->
           every
             (fun (place, taken) ->
               if place = at then Some written else made state ~texts:any_text ~scope:[] ~fuel:1 (apply held taken))
             (List.mapi (fun place taken -> (place, taken)) candidate.takes)
           |> Fun.flip Option.bind (fun arguments ->
                  observed state ~steps:(steps - 1) (applied candidate.written arguments, apply held candidate.gives)))

let printers = Hashtbl.create 64

let shapes =
  lazy
    (List.concat_map
       (fun (interface : Interface.t) ->
         List.filter_map
           (fun (declared : Canonical.Typedecl.t) ->
             match constructors_of declared with
             | [] -> None
             | constructors -> Some (Data.Name.to_string declared.name, constructors))
           interface.types)
       (Lazy.force interfaces))

let rec printer typ =
  Option.fold
    ~none:(fun () ->
      let name = Printf.sprintf "show%d" (Hashtbl.length printers) in
      Hashtbl.add printers typ (name, []);
      let used = ref [] in
      let shown typ value =
        let name = printer typ in
        used := typ :: !used;
        Printf.sprintf "%s %s" name value
      in
      let body = printed ~shown typ in
      Hashtbl.replace printers typ (name, [ (Printf.sprintf "%s held =\n    %s\n" name body, !used) ]);
      name)
    ~some:(fun (name, _) () -> name)
    (Hashtbl.find_opt printers typ) ()

and printed ~shown typ =
  let items written item = Printf.sprintf "\"[\" ++ String.join \",\" (List.map (\\item -> %s) %s) ++ \"]\"" (shown item "item") written in
  match typ with
  | Named ("Int", []) -> "String.fromInt held"
  | Named ("Float", []) -> "String.fromFloat held"
  | Named ("Bool", []) -> "if held then \"True\" else \"False\""
  | Named ("Char", []) -> "\"'\" ++ String.fromChar held ++ \"'\""
  | Named ("String", []) -> "\"<\" ++ held ++ \">\""
  | Named ("List", [ item ]) -> items "held" item
  | Named ("Dict.Dict", [ key; value ]) -> items "(Dict.toList held)" (Tuple [ key; value ])
  | Named ("Set.Set", [ item ]) -> items "(Set.toList held)" item
  | Named ("Array.Array", [ item ]) -> items "(Array.toList held)" item
  | Named ("Time.Posix", []) -> "String.fromInt (Time.posixToMillis held)"
  | Named ("Json.Encode.Value", []) -> "Json.Encode.encode 0 held"
  | Tuple [] -> "\"()\""
  | Tuple inside ->
      let names = List.mapi (fun at typ -> (Printf.sprintf "item%d" at, typ)) inside in
      Printf.sprintf "let ( %s ) = held in %s"
        (String.concat ", " (List.map fst names))
        (String.concat " ++ \";\" ++ " (List.map (fun (name, typ) -> shown typ name) names))
  | Record fields ->
      String.concat " ++ \";\" ++ "
        ("\"\"" :: List.map (fun (label, field) -> Printf.sprintf "\"%s=\" ++ %s" label (shown field ("held." ^ label))) fields)
  | Named (name, _) ->
      Option.fold ~none:"\"?\""
        ~some:(fun constructors ->
          "case held of\n"
          ^ String.concat "\n"
              (List.map
                 (fun { written; takes; gives } ->
                   let held = Option.value ~default:Held.empty (matched Held.empty (gives, typ)) in
                   let names = List.mapi (fun at taken -> (Printf.sprintf "item%d" at, apply held taken)) takes in
                   Printf.sprintf "        %s ->\n            %s\n"
                     (String.concat " " (written :: List.map fst names))
                     (String.concat " ++ \" \" ++ "
                        (Printf.sprintf "\"%s\"" written :: List.map (fun (name, typ) -> Printf.sprintf "\"(\" ++ %s ++ \")\"" (shown typ name)) names)))
                 constructors))
        (List.assoc_opt name (Lazy.force shapes))
  | Arrow _ | Variable _ -> "\"?\""

let printers_of typs =
  let rec reached seen = function
    | [] -> seen
    | typ :: rest when List.mem_assoc typ seen -> reached seen rest
    | typ :: rest ->
        let (_ : string) = printer typ in
        let bodies = snd (Hashtbl.find printers typ) in
        reached ((typ, List.map fst bodies) :: seen) (List.concat_map snd bodies @ rest)
  in
  List.concat_map snd (reached [] typs)

let imports_of written =
  List.map (fun (interface : Interface.t) -> interface.module_name) (Lazy.force interfaces)
  |> List.sort String.compare
  |> List.filter (fun name -> Node_runner.contains ~needle:(name ^ ".") written && not (String.equal name "Basics"))
  |> List.map (( ^ ) "import ")
  |> String.concat "\n"

(** The types a program declares and the expressions it is asked for. *)
type program = { declared : string; questions : (string * typ) list }

let source { declared; questions } =
  let helpers = printers_of (List.map snd questions) in
  let asked = String.concat "\n" (List.map fst questions @ helpers) in
  Printf.sprintf
    "module Answers exposing (answers)\n\n%s\n\n\n%s\n\n%s\n\nanswers : Int -> String\nanswers asked =\n    case asked of\n%s        _ ->\n            \"\"\n"
    (imports_of (declared ^ asked)) declared
    (String.concat "\n\n" helpers)
    (String.concat ""
       (List.mapi (fun at (written, typ) -> Printf.sprintf "        %d ->\n            %s %s\n\n" at (printer typ) written) questions))

let gen_questions ~seen =
  let rec private_inside = function
    | Named (name, inside) ->
        List.exists (fun prefix -> String.starts_with ~prefix name) [ "VirtualDom."; "Math."; "WebGL." ]
        || List.exists private_inside inside
    | Tuple inside -> List.exists private_inside inside
    | Arrow _ | Variable _ -> false
    | Record fields -> List.exists (fun (_, field) -> private_inside field) fields
  in
  let question state ({ takes; gives; _ } as candidate) =
    let held = List.fold_left (grounded state) Held.empty (gives :: takes) in
    Option.bind (call state ~texts:any_text ~scope:[] ~fuel:(1 + Random.State.int state 3) held candidate) (fun written ->
        match seen with
        | `Consumed -> observed state ~steps:4 (written, apply held gives)
        | `Written when private_inside (apply held gives) -> None
        | `Written -> Some (Printf.sprintf "(Debug.toString %s)" written, text))
  in
  let rec asked state =
    Option.fold ~none:(fun () -> asked state) ~some:(fun asked () -> asked) (question state (pick state (Lazy.force functions))) ()
  in
  Gen.make_primitive ~gen:(fun state -> { declared = ""; questions = List.init 40 (fun _ -> asked state) }) ~shrink:(Fun.const Seq.empty)

let gen_own_types =
  let rec written = function
    | Named (name, []) -> name
    | Named (name, inside) -> Printf.sprintf "(%s %s)" name (String.concat " " (List.map written inside))
    | Tuple [] -> "()"
    | Tuple inside -> Printf.sprintf "( %s )" (String.concat ", " (List.map written inside))
    | Record fields ->
        Printf.sprintf "{ %s }" (String.concat ", " (List.map (fun (label, field) -> label ^ " : " ^ written field) fields))
    | Arrow (taken, given) -> Printf.sprintf "(%s -> %s)" (written taken) (written given)
    | Variable { identity; _ } -> Printf.sprintf "a%d" identity
  in
  let rec typ state ~own ~params ~depth =
    let inside () = typ state ~own ~params ~depth:(depth - 1) in
    let leaf () =
      pick state
        ([ integer; text; Named ("Float", []); Named ("Char", []); Named ("Bool", []); Tuple [] ]
        @ List.init params (fun identity -> Variable { identity; constrained = None }))
    in
    let nested =
      [
        (fun () -> list (inside ()));
        (fun () -> Named ("Maybe.Maybe", [ inside () ]));
        (fun () -> Named ("Result.Result", [ inside (); inside () ]));
        (fun () -> Named ("Dict.Dict", [ pick state [ integer; text; Named ("Char", []) ]; inside () ]));
        (fun () -> Named ("Set.Set", [ pick state [ integer; text ] ]));
        (fun () -> Named ("Array.Array", [ inside () ]));
        (fun () -> Tuple [ inside (); inside () ]);
        (fun () -> Tuple [ inside (); inside (); inside () ]);
        (fun () -> Record (List.init (Random.State.int state 4) (fun at -> ([| "z"; "b"; "type_"; "a1" |].(at), inside ()))));
        (fun () -> Arrow (inside (), inside ()));
        (fun () ->
          let name, count = pick state own in
          Named (name, List.init count (fun _ -> inside ())));
      ]
    in
    if depth <= 0 || Random.State.int state 3 = 0 then leaf () else pick state nested ()
  in
  let rec value state ~shapes ~depth goal =
    let inside = value state ~shapes ~depth:(depth - 1) in
    let several item = List.init (if depth <= 0 then 0 else Random.State.int state 4) (fun _ -> inside item) in
    let from_list name items = Printf.sprintf "(%s.fromList [ %s ])" name (String.concat ", " items) in
    match goal with
    | Named ("List", [ item ]) -> Printf.sprintf "[ %s ]" (String.concat ", " (several item))
    | Named ("Dict.Dict", [ key; item ]) -> from_list "Dict" (several (Tuple [ key; item ]))
    | Named ((("Set.Set" | "Array.Array") as name), [ item ]) -> from_list (Filename.remove_extension name) (several item)
    | Named ("Maybe.Maybe", [ item ]) -> pick state [ "Nothing"; Printf.sprintf "(Just %s)" (inside item) ]
    | Named ("Result.Result", [ error; item ]) ->
        pick state [ Printf.sprintf "(Err %s)" (inside error); Printf.sprintf "(Ok %s)" (inside item) ]
    | Named (name, arguments) when List.mem_assoc name shapes ->
        let constructors = List.assoc name shapes in
        let constructor, payload = if depth <= 0 then List.hd constructors else pick state constructors in
        let held = List.mapi (fun identity argument -> (identity, argument)) arguments |> Held.of_list in
        applied constructor (List.map (fun part -> inside (apply held part)) payload)
    | Tuple (_ :: _ as items) -> Printf.sprintf "( %s )" (String.concat ", " (List.map inside items))
    | Record fields ->
        Printf.sprintf "{ %s }" (String.concat ", " (List.map (fun (label, field) -> label ^ " = " ^ inside field) fields))
    | Arrow (_, given) -> Printf.sprintf "(\\_ -> %s)" (inside given)
    | Named _ | Tuple [] | Variable _ -> Option.value ~default:"()" (literal state ~texts:any_text goal)
  in
  let generated state =
    let own = List.init (1 + Random.State.int state 4) (fun at -> (Printf.sprintf "Own%d" at, Random.State.int state 3)) in
    let shapes =
      List.map
        (fun (name, params) ->
          let constructor at =
            let size = if at = 0 then 0 else Random.State.int state 4 in
            (Printf.sprintf "%s_%d" name at, List.init size (fun _ -> typ state ~own ~params ~depth:2))
          in
          (name, List.init (1 + Random.State.int state 4) constructor))
        own
    in
    let declaration (name, params) =
      Printf.sprintf "type %s\n    = %s\n"
        (String.concat " " (name :: List.init params (Printf.sprintf "a%d")))
        (String.concat "\n    | "
           (List.map
              (fun (constructor, payload) -> String.concat " " (constructor :: List.map written payload))
              (List.assoc name shapes)))
    in
    let question () =
      let goal = typ state ~own ~params:0 ~depth:3 in
      let shown = value state ~shapes ~depth:4 goal in
      ( pick state
          [
            Printf.sprintf "(Debug.toString %s)" shown;
            Printf.sprintf "(String.concat (List.map Debug.toString [ %s ]))" shown;
            Printf.sprintf "(%s |> Debug.toString)" shown;
            Printf.sprintf "(let held = %s in Debug.toString ( held, 1 ))" shown;
          ],
        text )
    in
    { declared = String.concat "\n\n" (List.map declaration own); questions = List.init 40 (fun _ -> question ()) }
  in
  Gen.make_primitive ~gen:generated ~shrink:(Fun.const Seq.empty)

let answered ~folder ~prepare ~asked { questions; _ } =
  Sample.written ~folder ~path:"ask.cjs"
    (Printf.sprintf
       {|const vm = require("node:vm");
const silent = () => {};
Object.assign(console, { log: silent, warn: silent });
const answers = new Array(%d).fill("nothing");
const report = () => require("node:fs").writeFileSync("told", answers.map((answer) => JSON.stringify(answer)).join("\n"));
const asked = async () => {
  %s
  for (const at of answers.keys()) {
    try {
      globalThis.asked = at;
      vm.runInThisContext("ask(asked)", { timeout: 300 });
    } catch (problem) {
      answers[at] = problem.code === "ERR_SCRIPT_EXECUTION_TIMEOUT" ? "late" : "throws";
    }
  }
  setTimeout(() => { report(); process.exit(0); }, 50);
};
asked();
|}
       (List.length questions) prepare);
  Result.map (String.split_on_char '\n')
    (Dartea_test_elm_laws.output (Printf.sprintf "cd %s && %s && node --stack-size=900 ask.cjs 2>&1 && cat told" (Filename.quote folder) asked))

let by_elm ~elm =
  let folder =
    lazy
      (let folder = Sample.folder () in
       Sample.written ~folder ~path:"elm.json" Dartea_test_page_laws.elm_json;
       Unix.mkdir (Filename.concat folder "src") 0o755;
       Sample.written ~folder ~path:"src/Worker.elm"
         {|port module Worker exposing (main)

import Answers


port told : String -> Cmd msg


main : Program Int () ()
main =
    Platform.worker
        { init = \asked -> ( (), told (Answers.answers asked) )
        , update = \_ model -> ( model, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }
|};
       folder)
  in
  fun questions ->
    let folder = Lazy.force folder in
    Sample.written ~folder ~path:"src/Answers.elm" (source questions);
    answered ~folder questions
      ~asked:(Printf.sprintf "{ %s make src/Worker.elm --output=elm.js > log 2>&1 || { cat log; exit 1; }; }" (Filename.quote elm))
      ~prepare:
        {|const { Elm } = require("./elm.js");
  globalThis.ask = (at) => Elm.Worker.init({ flags: at }).ports.told.subscribe((answer) => { answers[at] = answer; });|}

let by_dartea ~size questions =
  let outcome =
    Dartea.Compiler.compile_modules ~entry:None
      (Project.Sources.of_list [ Node_runner.source "Answers.elm" (source questions) ])
  in
  match outcome.errors with
  | error :: _ ->
      Error
        (Reporting.Report.to_string ~colours:false
           (Reporting.Sources.report (Reporting.Sources.of_list outcome.sources) error))
  | [] ->
      let folder = Sample.folder () in
      List.iter
        (fun (file : Dartea.Delivery.file) -> Sample.written ~folder ~path:file.path file.content)
        (Dartea.Delivery.Esm_folder.files ~entry:None ~output:"." ~size ~chunks:[] (Node_runner.output_of outcome));
      answered ~folder questions ~asked:"true"
        ~prepare:
          (Printf.sprintf "const { answers: told } = await import(\"./%s\");\n  globalThis.ask = (at) => { answers[at] = told(at); };"
             (Codegen_js.Of_optimized.module_file "Answers"))

let agree ~name ~gen one other =
  let count = Option.fold ~none:5 ~some:int_of_string (Sys.getenv_opt "DARTEA_CATALOGUE_LAWS") in
  Test.make ~name ~count ~print:source gen (fun ({ questions; _ } as program) ->
      let answers by =
        Result.bind (by program) (fun answers ->
            if List.compare_lengths answers questions = 0 then Ok answers else Error (String.concat "\n" answers))
      in
      let apart answer = String.equal answer "\"late\"" || Node_runner.contains ~needle:"NaN" answer in
      match (answers one, answers other) with
      | Error report, _ | _, Error report -> Test.fail_reportf "refused:\n%s" report
      | Ok wanted, Ok found ->
          let differ =
            List.map2 (fun (written, _) answers -> (written, answers)) questions (List.combine wanted found)
            |> List.filter (fun (_, (one, other)) -> not (String.equal one other || List.exists apart [ one; other ]))
          in
          if List.is_empty differ then true
          else
            Test.fail_reportf "%s"
              (String.concat "\n"
                 (List.map (fun (written, (one, other)) -> Printf.sprintf "%s\n  wanted %s\n  found  %s" written one other) differ)))

let gen_page =
  let telling name = Named ("VirtualDom." ^ name, [ integer ]) in
  let texts = [ "\"a\""; "\"abc\""; "\"b1\""; "\"title\""; "\"value\""; "\"id\""; "\"x-y\"" ] in
  let scope =
    [
      ("model.turn", integer);
      ("model.told", list integer);
      ("(\"w\" ++ String.fromInt model.turn)", text);
      ("(modBy 2 model.turn == 0)", Named ("Bool", []));
    ]
  in
  let giving name =
    lazy
      (List.filter_map
         (fun candidate -> Option.map (fun held -> (candidate, held)) (matched Held.empty (candidate.gives, telling name)))
         (Hashtbl.find_all (Lazy.force ends) ("VirtualDom." ^ name)))
  in
  let nodes = giving "Node" and attributes = giving "Attribute" in
  let rec one state from =
    let candidate, held = pick state (Lazy.force from) in
    match call state ~texts ~scope ~fuel:(1 + Random.State.int state 3) held candidate with
    | Some written -> written
    | None -> one state from
  in
  let listed state size from = String.concat "\n                , " (List.init size (fun _ -> one state from)) in
  let shown state =
    Printf.sprintf "[ VirtualDom.node \"i\" [ %s ] []\n                , %s ]"
      (listed state (1 + Random.State.int state 4) attributes)
      (listed state (1 + Random.State.int state 3) nodes)
  in
  let source state =
    let branch pattern = Printf.sprintf "            %s ->\n                %s\n" pattern (shown state) in
    let screens = "case modBy 9 model.turn // 3 of\n" ^ String.concat "\n" (List.map branch [ "0"; "1"; "_" ]) in
    Printf.sprintf
      {|module Main exposing (main)

%s


main =
    Browser.sandbox { init = { turn = 0, told = [] }, update = update, view = view }


update : Int -> { turn : Int, told : List Int } -> { turn : Int, told : List Int }
update number model =
    { turn = model.turn + 1, told = number :: model.told }


view : { turn : Int, told : List Int } -> Html.Html Int
view model =
    VirtualDom.node "main" []
        (VirtualDom.node "button" [ Html.Events.onClick 7 ] []
            :: VirtualDom.node "pre" [] [ VirtualDom.text (String.join "," (List.map String.fromInt model.told)) ]
            :: screen model
        )


screen : { turn : Int, told : List Int } -> List (Html.Html Int)
screen model =
        %s
|}
      (imports_of ("Browser. Html. Html.Events. VirtualDom. String. List. " ^ screens)) screens
  in
  Gen.map2
    (fun source touches -> { Dartea_test_page_laws.source; touches })
    (Gen.make_primitive ~gen:source ~shrink:(Fun.const Seq.empty))
    (Gen.list_size (Gen.int_range 2 12)
       (Gen.map2
          (fun place event -> { Dartea_test_page_laws.place; event; settle = `Wait })
          (Gen.oneof [ Gen.return 0; Gen.int_range 0 60 ])
          (Gen.oneof_weighted [ (8, Gen.return "click"); (1, Gen.oneof_list [ "input"; "change"; "mousedown"; "submit"; "a"; "abc" ]) ])))

let suite =
  let seed = Option.fold ~none:0 ~some:int_of_string (Sys.getenv_opt "DARTEA_SEED") in
  agree ~name:"every function of the library answers the same when minified" ~gen:(gen_questions ~seen:`Consumed) (by_dartea ~size:Readable) (by_dartea ~size:Minified)
  :: agree ~name:"a value of any declared type is written the same when minified" ~gen:gen_own_types (by_dartea ~size:Readable) (by_dartea ~size:Minified)
  :: Option.fold ~none:[]
       ~some:(fun elm ->
         [
           agree ~name:"every function of the library answers as Elm's does" ~gen:(gen_questions ~seen:`Consumed) (by_elm ~elm) (by_dartea ~size:Readable);
           agree ~name:"every value of the library is written as Elm writes it" ~gen:(gen_questions ~seen:`Written) (by_elm ~elm) (by_dartea ~size:Readable);
           agree ~name:"a value of any declared type is written as Elm writes it" ~gen:gen_own_types (by_elm ~elm) (by_dartea ~size:Readable);
         ])
       (Sys.getenv_opt "DARTEA_ELM")
  @ Dartea_test_page_laws.against_elm [ ("a page of any nodes and attributes shows what Elm's shows", `Worn, gen_page) ]
  |> QCheck_ounit.to_ounit2_test_list ~rand:(Random.State.make [| seed |])
