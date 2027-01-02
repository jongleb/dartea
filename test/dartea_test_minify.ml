open OUnit2

let run source =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"script.js" source;
  let channel =
    Unix.open_process_in
      (Printf.sprintf "node %s 2>&1" (Filename.quote (Filename.concat folder "script.js")))
  in
  let printed = Node_runner.read_all channel in
  let (_ : Unix.process_status) = Unix.close_process_in channel in
  String.trim printed

let behaves name ~renamed source =
  name
  >:: fun _ ->
  let minified = Codegen_js.Minify.minified Script source in
  assert_equal ~printer:Fun.id ~msg:minified (run source) (run minified);
  match Str.search_forward (Str.regexp ("\\b" ^ renamed ^ "\\b")) minified 0 with
  | _ -> assert_failure ("the local " ^ renamed ^ " is still there: " ^ minified)
  | exception Not_found -> ()

let shorthand =
  {|const lengthy = 1;
const another = { lengthy, other: lengthy + 1 };
const { lengthy: picked, other = 5, missing = lengthy * 7 } = another;
console.log(JSON.stringify(another), picked, other, missing);
|}

let shadowing =
  {|const outerValue = 10;
const counted = (outerValue) => {
  const inner = (extra) => outerValue + extra;
  return inner(1);
};
const kept = () => outerValue;
for (let outerValue = 0; outerValue < 2; outerValue += 1) console.log("loop", outerValue);
console.log(counted(3), kept());
|}

let lexing =
  {|const pattern = /^java\/script:[a-z]*/gi;
const divided = 10 / 2 / 5;
const label = `count ${divided + `${1 + 1}`} and ${pattern.source}`;
const quoted = "a // not a comment /* nor this */";
/* a block comment */
// a line comment
console.log(label, quoted, pattern.test("JAVA/SCRIPT:x"), typeof undefined, - -1, + +1);
|}

let statements =
  {|const answer = (given) => {
  if (given > 2) {
    return
  }
  let found = 0;
  outer: for (const each of [1, 2, 3]) {
    switch (each) {
      case 2:
        continue outer;
      default:
        found += each;
    }
  }
  try {
    throw new Error("thrown " + found);
  } catch (problem) {
    return problem.message;
  } finally {
    found = -1;
  }
};
function hoisted(count) { return count > 0 ? hoisted(count - 1) + 1 : 0; }
const items = function* (count) { for (let at = 0; at < count; at += 1) yield at; };
const later = async (value) => (await Promise.resolve(value)) * 2;
const holder = { get value() { return 4; }, method(more) { return more + 1; }, ["computed" + 1]: 2 };
console.log(answer(1), answer(3), hoisted(3), [...items(3)], holder.value, holder.method(1), holder.computed1);
later(21).then((doubled) => console.log(doubled, globalThis.Number.isFinite(doubled)));
|}

let literals =
  {|const truthy = (flagged) => {
  const blank = () => { if (flagged) ; };
  blank();
  return flagged === true ? true.toString() : String(false);
};
const shadowed = (undefined) => undefined;
const holder = { true: 1, false: 2, undefined: 3 };
const missing = [undefined, typeof undefined, 2 ** (true ? 1 : 0), !true, -false];
console.log(truthy(true), truthy(false), shadowed(7), holder.true + holder.false + holder.undefined, JSON.stringify(missing), missing[0] === void 0);
|}

module Bundle = struct
  open QCheck2

  (** How a function of a module calls one of a module before it. *)
  type road = By_name | Through_parameter

  (** What keeps the walls of a module. *)
  type wall =
    | Counts_fields  (** A later line takes the module whole. *)
    | Counts_parameter  (** It takes a module before it whole, by a name of its own. *)
    | Field_changes
    | Returns_early
    | Reads_nothing  (** A later line reads a field that is not there. *)
    | Changes_a_field
  [@@deriving enumerate]

  type line =
    | Number of int
    | Calls of { road : road; before : int; field : int }
    | Shadows_a_module of int  (** Its parameter is named as a module before it. *)
    | Shadows_a_neighbour of int
    | Holds_lines of int  (** A function with constants of its own. *)
    | Second_name of { before : int; field : int }  (** Another name for a line above it, or for one of a module before. *)
    | Counts_calls of int  (** With a variable that the module keeps to itself. *)

  type module_ = { lines : line list; wall : wall option }

  let fields = [ "a"; "b"; "text"; "M5"; "length" ]
  let name at = Printf.sprintf "M%d" at
  let field at = List.nth fields (at mod List.length fields)

  let gen =
    let small = Gen.int_range 0 4 in
    let line =
      Gen.oneof_weighted
        [
          (2, Gen.map (fun n -> Number n) small);
          ( 4,
            Gen.map3
              (fun road before field -> Calls { road; before; field })
              (Gen.oneof_list [ By_name; Through_parameter ])
              small small );
          (1, Gen.map (fun before -> Shadows_a_module before) small);
          (2, Gen.map (fun at -> Shadows_a_neighbour at) small);
          (2, Gen.map (fun n -> Holds_lines n) small);
          (2, Gen.map (fun n -> Counts_calls n) small);
          (3, Gen.map2 (fun before field -> Second_name { before; field }) small small);
        ]
    in
    let wall = Gen.oneof_weighted [ (4, Gen.return None); (1, Gen.map Option.some (Gen.oneof_list all_of_wall)) ] in
    Gen.list_size (Gen.int_range 1 6)
      (Gen.map2 (fun lines wall -> { lines; wall }) (Gen.list_size (Gen.int_range 1 5) line) wall)

  let parameters at { lines; wall } =
    let through line = match line with Calls { road = Through_parameter; before; _ } when at > 0 -> Some (before mod at) | _ -> None in
    let whole = match wall with Some Counts_parameter when at > 0 -> [ 0 ] | Some _ | None -> [] in
    List.sort_uniq Int.compare (whole @ List.filter_map through lines)

  let source modules =
    let size before = List.length (List.nth modules before).lines in
    let written at ({ lines; wall } as module_) =
      let line place line =
        let own = field place in
        let body =
          match line with
          | Calls { road; before; field = wanted } when at > 0 ->
              let before = before mod at in
              let base = match road with By_name -> name before | Through_parameter -> Printf.sprintf "P%d" before in
              Printf.sprintf "(x) => %s.%s(x + 1) * 2" base (field (wanted mod size before))
          | Number n | Calls { field = n; _ } -> Printf.sprintf "(x) => x + %d" n
          | Shadows_a_module n when at > 0 ->
              let module_ = name (n mod at) in
              Printf.sprintf "(%s) => ({ %s, b: %s }).b" module_ module_ module_
          | Shadows_a_neighbour n when place > 0 ->
              let neighbour = field (n mod place) in
              Printf.sprintf "(x) => { const inner = ((%s) => %s * 3)(x); return %s(inner); }" neighbour neighbour neighbour
          | Shadows_a_module n | Shadows_a_neighbour n -> Printf.sprintf "(text) => text - %d" n
          | Second_name { field = n; _ } when place > 0 -> field (n mod place)
          | Second_name { before; field = wanted } when at > 0 ->
              Printf.sprintf "%s.%s" (name (before mod at)) (field (wanted mod size (before mod at)))
          | Second_name { field = n; _ } -> Printf.sprintf "(x) => x * %d" n
          | Counts_calls _ -> Printf.sprintf "(x) => (count%d += 1) + x" place
          | Holds_lines n -> Printf.sprintf "(x) => { const a = x + %d; const b = a * 2; const hold = { a, b }; return hold.a + hold.b; }" n
        in
        let before = match line with Counts_calls n -> Printf.sprintf "let count%d = %d;\n" place n | _ -> "" in
        let keyword = match wall with Some Field_changes when place = 0 -> "let" | Some _ | None -> "const" in
        Printf.sprintf "%s%s %s = %s;" before keyword own body
      in
      let parameters = parameters at module_ in
      let early = match wall with Some Returns_early -> [ "if (globalThis.never) return {};" ] | Some _ | None -> [] in
      let taken =
        match wall with
        | Some Counts_parameter when at > 0 -> [ "console.log(Object.keys(P0).length);" ]
        | Some Field_changes -> [ "a = ((before) => (x) => before(x) + 1)(a);" ]
        | Some _ | None -> []
      in
      let after =
        match wall with
        | Some Counts_fields -> [ Printf.sprintf "console.log(Object.keys(%s).join());" (name at) ]
        | Some Reads_nothing -> [ Printf.sprintf "console.log(%s.nothing);" (name at) ]
        | Some Changes_a_field -> [ Printf.sprintf "%s.a = (x) => x - 50;" (name at) ]
        | Some (Counts_parameter | Field_changes | Returns_early) | None -> []
      in
      let source =
        List.map (fun before -> Printf.sprintf "import * as P%d from \"./%s.mjs\";" before (name before)) parameters
        @ early @ List.mapi line lines @ taken
        @ [ Printf.sprintf "export { %s };" (String.concat ", " (List.mapi (fun place _ -> field place) lines)) ]
      in
      String.concat "\n" (Codegen_js.Bundle.wrap { name = name at; source = String.concat "\n" source } :: after)
    in
    let shown =
      let calls at { lines; _ } = List.mapi (fun place _ -> Printf.sprintf "%s.%s(7)" (name at) (field place)) lines in
      List.concat (List.mapi calls modules)
    in
    String.concat "\n\n" (List.mapi written modules @ [ Printf.sprintf "console.log(%s);" (String.concat ", " shown) ])

  let walls modules =
    let held = List.mapi (fun at module_ -> (at, module_)) modules in
    let closed =
      List.filter_map
        (fun (at, { wall; _ }) -> match wall with Some Counts_parameter when at = 0 -> None | Some _ -> Some at | None -> None)
        held
    in
    let rec settle closed =
      let given = List.concat_map (fun (at, module_) -> if List.mem at closed then parameters at module_ else []) held in
      let more = List.sort_uniq Int.compare (closed @ given) in
      if List.compare_lengths more closed = 0 then List.length closed else settle more
    in
    settle (List.sort_uniq Int.compare closed)

  let law =
    Test.make ~name:"modules that lose their walls mean what they meant, and only those that may lose them do"
      ~count:(Sample.setting "DARTEA_BUNDLE_LAWS" ~default:60)
      ~print:source gen
      (fun modules ->
        let source = source modules in
        let minified = Codegen_js.Minify.minified Script source in
        let wanted = run source and actual = run minified in
        let standing = List.length (Str.split_delim (Str.regexp_string "})(") minified) - 1 in
        if not (String.equal wanted actual) then
          Test.fail_reportf "%s\nexpected:\n%s\nbut got:\n%s" minified wanted actual
        else if standing <> walls modules + 1 then
          Test.fail_reportf "%s\n%d walls expected, but %d stand" minified (walls modules) (standing - 1)
        else true)
end

let test_a_source_may_end_with_a_declaration _ =
  let minified source = String.trim (Codegen_js.Minify.minified Module source) in
  assert_equal ~printer:Fun.id "let A" (String.sub (minified "let lengthy;") 0 5);
  assert_equal ~printer:Fun.id "let A" (String.sub (minified "let lengthy") 0 5)

let suite =
  QCheck_ounit.to_ounit2_test_list [ Bundle.law ]
  @ [
    behaves "shorthand_properties_keep_their_keys" ~renamed:"picked" shorthand;
    behaves "inner_names_shadow_like_before" ~renamed:"outerValue" shadowing;
    behaves "regex_templates_and_comments_survive" ~renamed:"divided" lexing;
    behaves "statements_keep_their_meaning" ~renamed:"found" statements;
    ("a source may end with a declaration" >:: test_a_source_may_end_with_a_declaration);
    behaves "literals_shrink_without_changing" ~renamed:"flagged" literals;
  ]
