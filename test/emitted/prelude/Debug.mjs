import * as Dartea_runtime from "./Dartea_runtime.mjs";
const toString = x => Dartea_runtime.$$debugToString(x);
const log = (a, b) => Dartea_runtime.$$debugLog(a, b);
const todo = x => Dartea_runtime.$$debugTodo(x);
export { log, toString, todo };
