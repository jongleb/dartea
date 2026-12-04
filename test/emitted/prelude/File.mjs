import * as Dartea_browser from "./Dartea_browser.mjs";
import * as Json$Decode from "./Json.Decode.mjs";
import * as Maybe from "./Maybe.mjs";
import * as Time from "./Time.mjs";
const decoder = Json$Decode.andThen(value => {
  const $s1 = Dartea_browser.$$File$fromValue(value);
  if (typeof $s1 === "object") {
    const file = $s1._0;
    return Json$Decode.succeed(file);
  } else {
    return Json$Decode.fail("Expecting a FILE");
  }
}, Json$Decode.value);
const toString = Dartea_browser.$$File$toString;
const toBytes = Dartea_browser.$$File$toBytes;
const toUrl = Dartea_browser.$$File$toUrl;
const name = Dartea_browser.$$File$name;
const mime = Dartea_browser.$$File$mime;
const size = Dartea_browser.$$File$size;
const lastModified = file$1 => Time.millisToPosix(Dartea_browser.$$File$lastModified(file$1));
export { decoder, lastModified, mime, name, size, toBytes, toString, toUrl };
