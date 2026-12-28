import * as Dartea_runtime from "./Dartea_runtime.mjs";
import * as Dartea_browser from "./Dartea_browser.mjs";
const Posix = _0 => ({ _0: _0 });
const millisToPosix = eta1 => Posix(eta1);
const posixToMillis = stamp => {
  const millis = stamp._0;
  return millis;
};
const every = (interval, toMsg) => Dartea_browser.$$Time$every(interval, millis$1 => Dartea_runtime.$$apply1(toMsg, Posix(millis$1)));
export { every, millisToPosix, posixToMillis };
