const $$arrayCurry = (f, args) => {
  const n = f.length === 0 ? 1 : f.length;
  if (args.length === n) return f(...args);
  if (args.length < n) return (...more) => $$arrayCurry(f, [...args, ...more]);
  return $$arrayCurry(f(...args.slice(0, n)), args.slice(n));
};

const $$arrayUnary = (f) => (f.length === 1 ? f : (x) => $$arrayCurry(f, [x]));

const $$arrayBinary = (f) => (f.length === 2 ? f : (x, y) => $$arrayCurry(f, [x, y]));

const $$JsArray$empty = [];

const $$JsArray$singleton = (value) => [value];

const $$JsArray$length = (array) => array.length;

const $$JsArray$initialize = (size, offset, func) => {
  const call = $$arrayUnary(func);
  const result = new Array(size);
  for (let index = 0; index < size; index++) result[index] = call(offset + index);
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

const $$JsArray$unsafeSet = (index, value, array) => {
  const result = array.slice();
  result[index] = value;
  return result;
};

const $$JsArray$push = (value, array) => {
  const { length } = array;
  const result = new Array(length + 1);
  for (let index = 0; index < length; index++) result[index] = array[index];
  result[length] = value;
  return result;
};

const $$JsArray$foldl = (func, acc, array) => {
  const call = $$arrayBinary(func);
  for (let index = 0; index < array.length; index++) acc = call(array[index], acc);
  return acc;
};

const $$JsArray$foldr = (func, acc, array) => {
  const call = $$arrayBinary(func);
  for (let index = array.length - 1; index >= 0; index--) acc = call(array[index], acc);
  return acc;
};

const $$JsArray$map = (func, array) => {
  const call = $$arrayUnary(func);
  const result = new Array(array.length);
  for (let index = 0; index < array.length; index++) result[index] = call(array[index]);
  return result;
};

const $$JsArray$indexedMap = (func, offset, array) => {
  const call = $$arrayBinary(func);
  const result = new Array(array.length);
  for (let index = 0; index < array.length; index++) result[index] = call(offset + index, array[index]);
  return result;
};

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
