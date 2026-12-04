const $$arrayCurry = (f, args) => {
  const n = f.length === 0 ? 1 : f.length;
  if (args.length === n) return f(...args);
  if (args.length < n) return (...more) => $$arrayCurry(f, [...args, ...more]);
  return $$arrayCurry(f(...args.slice(0, n)), args.slice(n));
};

const $$arrayApply1 = (f, x) => (f.length === 1 ? f(x) : $$arrayCurry(f, [x]));

const $$arrayApply2 = (f, x, y) => (f.length === 2 ? f(x, y) : $$arrayCurry(f, [x, y]));

const $$JsArray$empty = [];

const $$JsArray$singleton = (value) => [value];

const $$JsArray$length = (array) => array.length;

const $$JsArray$initialize = (size, offset, func) => {
  const result = new Array(size);
  for (let index = 0; index < size; index++) result[index] = $$arrayApply1(func, offset + index);
  return result;
};

const $$JsArray$initializeFromList = (max, list) => {
  const result = [];
  let rest = list;
  while (result.length < max && rest !== 0) {
    result.push(rest.hd);
    rest = rest.tl;
  }
  return [result, rest];
};

const $$JsArray$unsafeGet = (index, array) => array[index];

const $$JsArray$unsafeSet = (index, value, array) => array.with(index, value);

const $$JsArray$push = (value, array) => [...array, value];

const $$JsArray$foldl = (func, acc, array) => {
  for (let index = 0; index < array.length; index++) acc = $$arrayApply2(func, array[index], acc);
  return acc;
};

const $$JsArray$foldr = (func, acc, array) => {
  for (let index = array.length - 1; index >= 0; index--) acc = $$arrayApply2(func, array[index], acc);
  return acc;
};

const $$JsArray$map = (func, array) => array.map((value) => $$arrayApply1(func, value));

const $$JsArray$indexedMap = (func, offset, array) =>
  array.map((value, index) => $$arrayApply2(func, offset + index, value));

const $$JsArray$slice = (from, to, array) => array.slice(from, to);

const $$JsArray$appendN = (n, destination, source) =>
  destination.concat(source.slice(0, Math.max(0, n - destination.length)));

export {
  $$JsArray$empty,
  $$JsArray$singleton,
  $$JsArray$length,
  $$JsArray$initialize,
  $$JsArray$initializeFromList,
  $$JsArray$unsafeGet,
  $$JsArray$unsafeSet,
  $$JsArray$push,
  $$JsArray$foldl,
  $$JsArray$foldr,
  $$JsArray$map,
  $$JsArray$indexedMap,
  $$JsArray$slice,
  $$JsArray$appendN,
};
