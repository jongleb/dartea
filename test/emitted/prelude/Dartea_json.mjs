const $$Json$isString = (value) => typeof value === "string";
const $$Json$isBool = (value) => typeof value === "boolean";
const $$Json$isNumber = (value) => typeof value === "number";
const $$Json$isInt = (value) => Number.isInteger(value);
const $$Json$isNull = (value) => value === null;
const $$Json$isArray = (value) => Array.isArray(value);
const $$Json$isObject = (value) =>
  typeof value === "object" && value !== null && !Array.isArray(value);
const $$Json$hasField = (name, value) => name in value;
const $$Json$unsafeField = (name, value) => value[name];
const $$Json$length = (value) => value.length;
const $$Json$unsafeIndex = (index, value) => value[index];
const $$Json$keys = (value) => {
  const keys = Object.keys(value);
  let list = 0;
  for (let index = keys.length - 1; index >= 0; index -= 1) list = { hd: keys[index], tl: list };
  return list;
};
const $$Json$identity = (value) => value;
const $$Json$stringify = (indent, value) => JSON.stringify(value, null, indent) ?? "null";
const $$Json$isValid = (text) => {
  try {
    JSON.parse(text);
    return true;
  } catch {
    return false;
  }
};
const $$Json$unsafeParse = (text) => JSON.parse(text);
const $$Json$problem = (text) => {
  try {
    JSON.parse(text);
    return "";
  } catch (error) {
    return error.message;
  }
};
const $$Json$emptyArray = [];
const $$Json$pushed = (item, array) => [...array, item];
const $$Json$emptyObject = {};
const $$Json$withField = (name, value, object) => ({ ...object, [name]: value });

export {
  $$Json$isString,
  $$Json$isBool,
  $$Json$isNumber,
  $$Json$isInt,
  $$Json$isNull,
  $$Json$isArray,
  $$Json$isObject,
  $$Json$hasField,
  $$Json$unsafeField,
  $$Json$length,
  $$Json$unsafeIndex,
  $$Json$keys,
  $$Json$identity,
  $$Json$stringify,
  $$Json$isValid,
  $$Json$unsafeParse,
  $$Json$problem,
  $$Json$emptyArray,
  $$Json$pushed,
  $$Json$emptyObject,
  $$Json$withField,
};
