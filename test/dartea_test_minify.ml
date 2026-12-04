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

let suite =
  [
    behaves "shorthand_properties_keep_their_keys" ~renamed:"picked" shorthand;
    behaves "inner_names_shadow_like_before" ~renamed:"outerValue" shadowing;
    behaves "regex_templates_and_comments_survive" ~renamed:"divided" lexing;
    behaves "statements_keep_their_meaning" ~renamed:"found" statements;
    behaves "literals_shrink_without_changing" ~renamed:"flagged" literals;
  ]
