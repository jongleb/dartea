import * as Dartea_runtime from "./Dartea_runtime.mjs";
import * as Dartea_browser from "./Dartea_browser.mjs";
import * as Task from "./Task.mjs";
const file = (mimes, toMsg) => Task.perform(toMsg, Dartea_browser.$$File$uploadOne(mimes));
const files = (mimes$1, toMsg$1) => Task.perform($p0 => {
  const f = $p0[0];
  const fs = $p0[1];
  return Dartea_runtime.$$apply2(toMsg$1, f, fs);
}, Dartea_browser.$$File$uploadOneOrMore(mimes$1));
export { file, files };
