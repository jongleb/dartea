import * as Dartea_runtime from "./Dartea_runtime.mjs";
import * as Dict from "./Dict.mjs";
import * as Maybe from "./Maybe.mjs";
import * as $$String from "./String.mjs";
const custom = (key, func) => dict => Dartea_runtime.$$apply1(func, Maybe.withDefault(0, Dict.get(key, dict)));
const string = key$1 => custom(key$1, stringList => {
  if (stringList !== 0) {
    if (stringList.tl === 0) {
      const str = stringList.hd;
      return Maybe.Just(str);
    } else {
      return Maybe.Nothing;
    }
  } else {
    return Maybe.Nothing;
  }
});
const $$int = key$2 => custom(key$2, stringList$1 => {
  if (stringList$1 !== 0) {
    if (stringList$1.tl === 0) {
      const str$1 = stringList$1.hd;
      return $$String.toInt(str$1);
    } else {
      return Maybe.Nothing;
    }
  } else {
    return Maybe.Nothing;
  }
});
const $$enum = (key$3, dict$1) => custom(key$3, stringList$2 => {
  if (stringList$2 !== 0) {
    if (stringList$2.tl === 0) {
      const str$2 = stringList$2.hd;
      return Dict.get(str$2, dict$1);
    } else {
      return Maybe.Nothing;
    }
  } else {
    return Maybe.Nothing;
  }
});
const map = (func$1, $p1) => dict$2 => Dartea_runtime.$$apply1(func$1, Dartea_runtime.$$apply1($p1, dict$2));
const map2 = (func$2, $p1$1, $p2) => dict$3 => Dartea_runtime.$$apply2(func$2, Dartea_runtime.$$apply1($p1$1, dict$3), Dartea_runtime.$$apply1($p2, dict$3));
const map3 = (func$3, $p1$2, $p2$1, $p3) => dict$4 => Dartea_runtime.$$apply3(func$3, Dartea_runtime.$$apply1($p1$2, dict$4), Dartea_runtime.$$apply1($p2$1, dict$4), Dartea_runtime.$$apply1($p3, dict$4));
const map4 = (func$4, $p1$3, $p2$2, $p3$1, $p4) => dict$5 => Dartea_runtime.$$apply4(func$4, Dartea_runtime.$$apply1($p1$3, dict$5), Dartea_runtime.$$apply1($p2$2, dict$5), Dartea_runtime.$$apply1($p3$1, dict$5), Dartea_runtime.$$apply1($p4, dict$5));
const map5 = (func$5, $p1$4, $p2$3, $p3$2, $p4$1, $p5) => dict$6 => Dartea_runtime.$$apply5(func$5, Dartea_runtime.$$apply1($p1$4, dict$6), Dartea_runtime.$$apply1($p2$3, dict$6), Dartea_runtime.$$apply1($p3$2, dict$6), Dartea_runtime.$$apply1($p4$1, dict$6), Dartea_runtime.$$apply1($p5, dict$6));
const map6 = (func$6, $p1$5, $p2$4, $p3$3, $p4$2, $p5$1, $p6) => dict$7 => Dartea_runtime.$$apply6(func$6, Dartea_runtime.$$apply1($p1$5, dict$7), Dartea_runtime.$$apply1($p2$4, dict$7), Dartea_runtime.$$apply1($p3$3, dict$7), Dartea_runtime.$$apply1($p4$2, dict$7), Dartea_runtime.$$apply1($p5$1, dict$7), Dartea_runtime.$$apply1($p6, dict$7));
const map7 = (func$7, $p1$6, $p2$5, $p3$4, $p4$3, $p5$2, $p6$1, $p7) => dict$8 => Dartea_runtime.$$apply7(func$7, Dartea_runtime.$$apply1($p1$6, dict$8), Dartea_runtime.$$apply1($p2$5, dict$8), Dartea_runtime.$$apply1($p3$4, dict$8), Dartea_runtime.$$apply1($p4$3, dict$8), Dartea_runtime.$$apply1($p5$2, dict$8), Dartea_runtime.$$apply1($p6$1, dict$8), Dartea_runtime.$$apply1($p7, dict$8));
const map8 = (func$8, $p1$7, $p2$6, $p3$5, $p4$4, $p5$3, $p6$2, $p7$1, $p8) => dict$9 => Dartea_runtime.$$apply8(func$8, Dartea_runtime.$$apply1($p1$7, dict$9), Dartea_runtime.$$apply1($p2$6, dict$9), Dartea_runtime.$$apply1($p3$5, dict$9), Dartea_runtime.$$apply1($p4$4, dict$9), Dartea_runtime.$$apply1($p5$3, dict$9), Dartea_runtime.$$apply1($p6$2, dict$9), Dartea_runtime.$$apply1($p7$1, dict$9), Dartea_runtime.$$apply1($p8, dict$9));
export { custom, $$enum, $$int, map, map2, map3, map4, map5, map6, map7, map8, string };
