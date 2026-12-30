const $$curry = (f, args) => {
  const n = f.length === 0 ? 1 : f.length;
  if (args.length === n) return f(...args);
  if (args.length < n) {
    const missing = n - args.length;
    if (missing === 3) return (x, y, z) => f(...args, x, y, z);
    if (missing === 4) return (w, x, y, z) => f(...args, w, x, y, z);
    if (missing > 4) return (...more) => $$curry(f, [...args, ...more]);
    const [first, second] = args;
    if (n === 2) return (x) => f(first, x);
    if (n === 3) return missing === 1 ? (x) => f(first, second, x) : (x, y) => f(first, x, y);
    return missing === 1 ? (x) => f(...args, x) : (x, y) => f(...args, x, y);
  }
  return $$curry(f(...args.slice(0, n)), args.slice(n));
};

const $$apply1 = (f, x) => (f.length === 1 ? f(x) : $$curry(f, [x]));
const $$apply2 = (f, x, y) => (f.length === 2 ? f(x, y) : $$curry(f, [x, y]));
const $$apply3 = (f, x, y, z) => (f.length === 3 ? f(x, y, z) : $$curry(f, [x, y, z]));
const $$apply4 = (f, x, y, z, a) => (f.length === 4 ? f(x, y, z, a) : $$curry(f, [x, y, z, a]));
const $$apply5 = (f, x, y, z, a, b) => (f.length === 5 ? f(x, y, z, a, b) : $$curry(f, [x, y, z, a, b]));
const $$apply6 = (f, x, y, z, a, b, c) => (f.length === 6 ? f(x, y, z, a, b, c) : $$curry(f, [x, y, z, a, b, c]));
const $$apply7 = (f, x, y, z, a, b, c, d) => (f.length === 7 ? f(x, y, z, a, b, c, d) : $$curry(f, [x, y, z, a, b, c, d]));
const $$apply8 = (f, x, y, z, a, b, c, d, e) => (f.length === 8 ? f(x, y, z, a, b, c, d, e) : $$curry(f, [x, y, z, a, b, c, d, e]));
const $$apply9 = (f, x, y, z, a, b, c, d, e, g) => (f.length === 9 ? f(x, y, z, a, b, c, d, e, g) : $$curry(f, [x, y, z, a, b, c, d, e, g]));

const $$listMap = (f, xs) => {
  if (xs === 0) return 0;
  const root = { hd: $$apply1(f, xs.hd), tl: 0 };
  let last = root;
  for (let rest = xs.tl; rest !== 0; rest = rest.tl) {
    last = last.tl = { hd: $$apply1(f, rest.hd), tl: 0 };
  }
  return root;
};

const $$listIndexedMap = (f, xs) => {
  const root = { hd: undefined, tl: 0 };
  let last = root;
  let at = 0;
  for (let rest = xs; rest !== 0; rest = rest.tl) {
    last = last.tl = { hd: $$apply2(f, at, rest.hd), tl: 0 };
    at += 1;
  }
  return root.tl;
};

const $$listFilter = (keep, xs) => {
  const root = { hd: undefined, tl: 0 };
  let last = root;
  for (let rest = xs; rest !== 0; rest = rest.tl) {
    if ($$apply1(keep, rest.hd)) last = last.tl = { hd: rest.hd, tl: 0 };
  }
  return root.tl;
};

const $$listReverse = (xs) => {
  let made = 0;
  for (let rest = xs; rest !== 0; rest = rest.tl) made = { hd: rest.hd, tl: made };
  return made;
};

const $$listLength = (xs) => {
  let count = 0;
  for (let rest = xs; rest !== 0; rest = rest.tl) count += 1;
  return count;
};

const $$append = (xs, ys) => {
  if (typeof xs === "string") return xs + ys;
  if (xs === 0) return ys;
  const root = { hd: xs.hd, tl: ys };
  let last = root;
  for (let rest = xs.tl; rest !== 0; rest = rest.tl) {
    last = last.tl = { hd: rest.hd, tl: ys };
  }
  return root;
};

const $$entries = (dict) => {
  const found = [];
  const stack = [];
  let node = dict;
  for (;;) {
    while (typeof node === "object") {
      stack.push(node);
      node = node._3;
    }
    if (stack.length === 0) return found;
    node = stack.pop();
    found.push(node._1, node._2);
    node = node._4;
  }
};

const $$eq = (x, y) => {
  const pending = [x, y];
  while (pending.length > 0) {
    const right = pending.pop();
    const left = pending.pop();
    if (left === right) continue;
    if (typeof left === "function") throw new Error("Functions cannot be compared");
    if (typeof left !== "object" || left === null) return false;
    if (typeof right !== "object" || right === null) return false;
    if (left._0 === "$R" || left._0 === "$B") {
      const these = $$entries(left);
      const those = $$entries(right);
      if (these.length !== those.length) return false;
      for (let index = 0; index < these.length; index += 1) pending.push(these[index], those[index]);
      continue;
    }
    for (const key in left) pending.push(left[key], right[key]);
  }
  return true;
};

const $$deepEqual = (step) => (x, y) => {
  const pending = [x, y];
  while (pending.length > 0) {
    const right = pending.pop();
    const left = pending.pop();
    if (left !== right && !step(left, right, pending)) return false;
  }
  return true;
};

const $$listPending = (xs, ys, pending) => {
  let left = xs;
  let right = ys;
  while (left !== 0 && right !== 0 && left !== right) {
    pending.push(left.hd, right.hd);
    left = left.tl;
    right = right.tl;
  }
  return left === right;
};

const $$cmp = (x, y) => {
  if (typeof x !== "object" && typeof y !== "object") {
    return x === y ? 0 : x < y ? -1 : 1;
  }
  if (Array.isArray(x)) {
    for (let index = 0; index < x.length; index += 1) {
      const ordering = $$cmp(x[index], y[index]);
      if (ordering !== 0) return ordering;
    }
    return 0;
  }
  let left = x;
  let right = y;
  while (left !== 0 && right !== 0) {
    const ordering = $$cmp(left.hd, right.hd);
    if (ordering !== 0) return ordering;
    left = left.tl;
    right = right.tl;
  }
  return left !== 0 ? 1 : right !== 0 ? -1 : 0;
};

const $$modBy = (modulus, x) => {
  const answer = x % modulus;
  if (modulus === 0) throw new Error("modBy: division by zero");
  return (answer > 0 && modulus < 0) || (answer < 0 && modulus > 0)
    ? answer + modulus
    : answer;
};

const $$charToCode = (char) => char.codePointAt(0);

const $$listOf = (items) => {
  let list = 0;
  for (let index = items.length - 1; index >= 0; index -= 1) list = { hd: items[index], tl: list };
  return list;
};

const $$listItems = (xs) => {
  const items = [];
  for (let rest = xs; rest !== 0; rest = rest.tl) items.push(rest.hd);
  return items;
};

const $$unary = (f) => (f.length === 1 ? f : (x) => $$curry(f, [x]));
const $$binary = (f) => (f.length === 2 ? f : (x, y) => $$curry(f, [x, y]));

const $$listSort = (xs) => {
  const items = $$listItems(xs);
  const plain = (item) => typeof item === "number" && !Number.isNaN(item) && !Object.is(item, -0);
  return $$listOf(
    items.length > 16 && items.every(plain) ? Float64Array.from(items).sort() : items.sort($$cmp),
  );
};

const $$listSortBy = (key, xs) => {
  const keyOf = $$unary(key);
  return $$listOf($$listItems(xs).sort((one, other) => $$cmp(keyOf(one), keyOf(other))));
};

const $$listSortWith = (ordering, xs) => {
  const orderOf = $$binary(ordering);
  return $$listOf(
    $$listItems(xs).sort((one, other) => {
      const order = orderOf(one, other);
      return order === "EQ" ? 0 : order === "LT" ? -1 : 1;
    }),
  );
};

const $$digitsFrom = (text) => {
  const first = text.charCodeAt(0);
  return first === 43 || first === 45 ? 1 : 0;
};

const $$stringIsInt = (text) => {
  const start = $$digitsFrom(text);
  for (let index = start; index < text.length; index += 1) {
    const code = text.charCodeAt(index);
    if (code < 48 || 57 < code) return false;
  }
  return text.length > start;
};

const $$stringToInt = (text) => {
  let total = 0;
  for (let index = $$digitsFrom(text); index < text.length; index += 1) {
    total = 10 * total + text.charCodeAt(index) - 48;
  }
  return text.charCodeAt(0) === 45 ? -total : total;
};

const $$stringIsFloat = (text) => text !== "" && !/[\sxbo]/.test(text) && !Number.isNaN(+text);

const $$stringToList = (text) => $$listOf([...text]);

const $$stringFromList = (chars) => {
  let text = "";
  for (let rest = chars; rest !== 0; rest = rest.tl) text += rest.hd;
  return text;
};

const $$stringSplit = (separator, text) => $$listOf(text.split(separator));

const $$stringWords = (text) => $$listOf(text.trim().split(/\s+/));

const $$stringJoin = (separator, chunks) => $$listItems(chunks).join(separator);

const $$charFromCode = (code) =>
  0 <= code && code <= 0x10ffff ? String.fromCodePoint(code) : "\ufffd";

const $$debugSlashes = (text, quote) =>
  text
    .replace(/\\/g, "\\\\")
    .replace(/\n/g, "\\n")
    .replace(/\t/g, "\\t")
    .replace(/\r/g, "\\r")
    .replace(/\v/g, "\\v")
    .replace(/\0/g, "\\0")
    .replaceAll(quote, "\\" + quote);

const $$showArgument = (shown) =>
  !shown.includes(" ") || ("{([<\"".includes(shown[0]) && !shown.startsWith("<ctor>"))
    ? shown
    : "(" + shown + ")";

const $$debugPayload = (value) =>
  Object.keys(value)
    .filter((key) => /^_\d+$/.test(key))
    .sort((one, other) => Number(one.slice(1)) - Number(other.slice(1)))
    .map((key) => " " + $$showArgument($$debugToString(value[key])))
    .join("");

const $$debugToString = (value) => {
  if (typeof value === "function") return $$showFunction();
  if (typeof value === "boolean") return $$showBool(value);
  if (typeof value === "number") return $$showNumber(value);
  if (typeof value === "string") return $$showText(value);
  if (Array.isArray(value)) return "(" + value.map($$debugToString).join(",") + ")";
  if (typeof value !== "object" || value === null) return $$showInternals();
  if ("hd" in value && "tl" in value) return $$showList($$debugToString)(value);
  if ("TAG" in value) return value.TAG + $$debugPayload(value);
  if ("_0" in value) return "<ctor>" + $$debugPayload(value);
  return $$showRecord({})(value);
};

const $$debugLog = (tag, value) => $$showLogger($$debugToString)(tag, value);

const $$showNumber = (value) => String(value);
const $$showChar = (value) => "'" + $$debugSlashes(value, "'") + "'";
const $$showText = (value) => '"' + $$debugSlashes(value, '"') + '"';
const $$showBool = (value) => (value ? "True" : "False");
const $$showUnit = () => "()";
const $$showFunction = () => "<function>";
const $$showInternals = () => "<internals>";
const $$showTuple = (shows) => (value) => "(" + shows.map((show, at) => show(value[at])).join(",") + ")";

const $$showItems = (items, show) => "[" + items.map((item) => show(item)).join(",") + "]";

const $$showList = (show) => (value) => $$showItems($$listItems(value), show);

const $$showRecord = (shows) => (value) => {
  const fields = Object.keys(value)
    .map((label) => label + " = " + (shows[label] ?? $$debugToString)(value[label]));
  return fields.length === 0 ? "{}" : "{ " + fields.join(", ") + " }";
};

const $$dictEntries = (dict, entries = []) => {
  if (typeof dict === "string") return entries;
  $$dictEntries(dict._3, entries).push([dict._1, dict._2]);
  return $$dictEntries(dict._4, entries);
};

const $$showDict = (showKey, showValue) => (value) =>
  "Dict.fromList " + $$showItems($$dictEntries(value), $$showTuple([showKey, showValue]));

const $$showSet = (show) => (value) =>
  "Set.fromList " + $$showItems($$dictEntries(value).map(([key]) => key), show);

const $$arrayItems = (nodes) =>
  nodes.flatMap((node) => (node.TAG === "SubTree" ? $$arrayItems(node._0) : node._0));

const $$showArray = (show) => (value) =>
  "Array.fromList " + $$showItems([...$$arrayItems(value._2), ...value._3], show);

const $$showForeign = (value) => {
  if (value instanceof DataView) return "<" + value.byteLength + " bytes>";
  if (typeof File !== "undefined" && value instanceof File) return "<" + value.name + ">";
  return value instanceof RegExp ? "{}" : "<internals>";
};

const $$showVariant = (constructors) => (value) => {
  if (typeof value === "string") return value;
  const name = value?.TAG ?? Object.keys(constructors)[0];
  if (name === undefined) return $$showForeign(value);
  const shows = constructors[name]();
  let shown = name;
  for (let at = 0; at < shows.length; at += 1) shown += " " + $$showArgument(shows[at](value["_" + at]));
  return shown;
};

const $$showWrapper = (name, held) => (value) => name + " " + $$showArgument(held()(value));

const $$showLogger = (show) => (tag, value) => {
  console.log(tag + ": " + show(value));
  return value;
};

const $$debugTodo = (message) => {
  throw new Error("TODO: " + message);
};

export {
  $$curry,
  $$apply1,
  $$apply2,
  $$apply3,
  $$apply4,
  $$apply5,
  $$apply6,
  $$apply7,
  $$apply8,
  $$apply9,
  $$listOf,
  $$listMap,
  $$listIndexedMap,
  $$listFilter,
  $$listReverse,
  $$listLength,
  $$listSort,
  $$listSortBy,
  $$listSortWith,
  $$append,
  $$eq,
  $$deepEqual,
  $$listPending,
  $$cmp,
  $$modBy,
  $$charToCode,
  $$charFromCode,
  $$stringToList,
  $$stringIsInt,
  $$stringToInt,
  $$stringIsFloat,
  $$stringFromList,
  $$stringSplit,
  $$stringJoin,
  $$stringWords,
  $$debugToString,
  $$debugLog,
  $$debugTodo,
  $$showNumber,
  $$showChar,
  $$showText,
  $$showBool,
  $$showUnit,
  $$showFunction,
  $$showInternals,
  $$showTuple,
  $$showRecord,
  $$showList,
  $$showDict,
  $$showSet,
  $$showArray,
  $$showVariant,
  $$showWrapper,
  $$showLogger,
};
