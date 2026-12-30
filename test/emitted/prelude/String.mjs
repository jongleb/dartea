import * as Dartea_runtime from "./Dartea_runtime.mjs";
import * as Basics from "./Basics.mjs";
import * as Bitwise from "./Bitwise.mjs";
import * as List from "./List.mjs";
import * as Maybe from "./Maybe.mjs";
const length = x => x.length;
const append = (a, b) => a + b;
const split = (a, b) => Dartea_runtime.$$stringSplit(a, b);
const toList = x => Dartea_runtime.$$stringToList(x);
const fromList = x => Dartea_runtime.$$stringFromList(x);
const takeLeft = (a, b) => b.slice(0, a);
const dropLeftBy = (a, b) => b.slice(a);
const isEmpty = text => text === "";
const reverse = text$1 => fromList(List.reverse(toList(text$1)));
const repeatHelp = (n, chunk, result) => {
  while (true) {
    if (n <= 0) {
      return result;
    } else {
      const $s1 = Bitwise.shiftRightBy(1, n);
      const $s2 = append(chunk, chunk);
      const $s3 = (Bitwise.and(n, 1) === 0) ? result : append(result, chunk);
      n = $s1;
      chunk = $s2;
      result = $s3;
      continue;
    }
  }
};
const repeat = (n$1, chunk$1) => repeatHelp(n$1, chunk$1, "");
const concat = chunks => List.foldr(append, "", chunks);
const join = (sep, chunks$1) => Dartea_runtime.$$stringJoin(sep, chunks$1);
const replace = (before, after, text$2) => Dartea_runtime.$$stringJoin(after, split(before, text$2));
const words = x => Dartea_runtime.$$stringWords(x);
const lines = text$3 => split("\n", Dartea_runtime.$$stringJoin("\n", split("\r", Dartea_runtime.$$stringJoin("\n", split("\r\n", text$3)))));
const clampIndex = (index, size) => {
  if (index < 0) {
    const $s4 = size + index;
    return (0 > $s4) ? 0 : $s4;
  } else {
    return (index < size) ? index : size;
  }
};
const slice = (start, end, text$4) => {
  const size$1 = length(text$4);
  const from = clampIndex(start, size$1);
  const to = clampIndex(end, size$1);
  if (from >= to) {
    return "";
  } else {
    return takeLeft(to - from, dropLeftBy(from, text$4));
  }
};
const left = (n$2, text$5) => {
  if (n$2 < 1) {
    return "";
  } else {
    return takeLeft(n$2, text$5);
  }
};
const right = (n$3, text$6) => {
  if (n$3 < 1) {
    return "";
  } else {
    const $s5 = length(text$6) - n$3;
    return dropLeftBy((0 > $s5) ? 0 : $s5, text$6);
  }
};
const dropLeft = (n$4, text$7) => {
  if (n$4 < 1) {
    return text$7;
  } else {
    return dropLeftBy(n$4, text$7);
  }
};
const dropRight = (n$5, text$8) => {
  if (n$5 < 1) {
    return text$8;
  } else {
    const $s6 = length(text$8) - n$5;
    return takeLeft((0 > $s6) ? 0 : $s6, text$8);
  }
};
const contains = (needle, text$9) => {
  if (needle === "") {
    return true;
  } else {
    return List.length(split(needle, text$9)) > 1;
  }
};
const startsWith = (prefix, text$10) => left(length(prefix), text$10) === prefix;
const endsWith = (suffix, text$11) => right(length(suffix), text$11) === suffix;
const indexesHelp = (size$2, position, chunks$2, found) => {
  while (true) {
    if (chunks$2 === 0) {
      return List.reverse(found);
    } else {
      const chunk$2 = chunks$2.hd;
      const rest = chunks$2.tl;
      const $s7 = size$2;
      const $s8 = (position + size$2) + length(chunk$2);
      const $s9 = rest;
      const $s10 = { hd: position, tl: found };
      size$2 = $s7;
      position = $s8;
      chunks$2 = $s9;
      found = $s10;
      continue;
    }
  }
};
const indexes = (needle$1, text$12) => {
  if (needle$1 === "") {
    return 0;
  } else {
    const $s11 = split(needle$1, text$12);
    if ($s11 === 0) {
      return 0;
    } else {
      const first = $s11.hd;
      const rest$1 = $s11.tl;
      return indexesHelp(length(needle$1), length(first), rest$1, 0);
    }
  }
};
const indices = (needle$2, text$13) => indexes(needle$2, text$13);
const isInt = x => Dartea_runtime.$$stringIsInt(x);
const toIntUnsafe = x => Dartea_runtime.$$stringToInt(x);
const toInt = text$14 => {
  if (isInt(text$14)) {
    return Maybe.Just(toIntUnsafe(text$14));
  } else {
    return Maybe.Nothing;
  }
};
const fromInt = x => String(x);
const isFloat = x => Dartea_runtime.$$stringIsFloat(x);
const toFloatUnsafe = x => Number(x);
const toFloat = text$15 => {
  if (isFloat(text$15)) {
    return Maybe.Just(toFloatUnsafe(text$15));
  } else {
    return Maybe.Nothing;
  }
};
const fromFloat = x => String(x);
const fromChar = $$char => fromList({ hd: $$char, tl: 0 });
const cons = ($$char$1, text$16) => append(fromList({ hd: $$char$1, tl: 0 }), text$16);
const uncons = text$17 => {
  const $s12 = toList(text$17);
  if ($s12 === 0) {
    return Maybe.Nothing;
  } else {
    const $$char$2 = $s12.hd;
    const rest$2 = $s12.tl;
    return Maybe.Just([$$char$2, fromList(rest$2)]);
  }
};
const map = (func, text$18) => fromList(List.map(func, toList(text$18)));
const filter = (isGood, text$19) => fromList(List.filter(isGood, toList(text$19)));
const foldl = (func$1, acc, text$20) => List.foldl(func$1, acc, toList(text$20));
const foldr = (func$2, acc$1, text$21) => List.foldr(func$2, acc$1, toList(text$21));
const any = (isGood$1, text$22) => List.any(isGood$1, toList(text$22));
const all = (isGood$2, text$23) => List.all(isGood$2, toList(text$23));
const toUpper = x => x.toUpperCase();
const toLower = x => x.toLowerCase();
const padLeft = (n$6, $$char$3, text$24) => append(repeatHelp(n$6 - length(text$24), fromList({ hd: $$char$3, tl: 0 }), ""), text$24);
const padRight = (n$7, $$char$4, text$25) => append(text$25, repeatHelp(n$7 - length(text$25), fromList({ hd: $$char$4, tl: 0 }), ""));
const pad = (n$8, $$char$5, text$26) => {
  const half = Basics.toFloat(n$8 - length(text$26)) / 2;
  return append(repeatHelp(Basics.ceiling(half), fromList({ hd: $$char$5, tl: 0 }), ""), append(text$26, repeatHelp(Basics.floor(half), fromList({ hd: $$char$5, tl: 0 }), "")));
};
const trimLeft = x => x.trimStart();
const trimRight = x => x.trimEnd();
const trim = x => x.trim();
export { all, any, append, concat, cons, contains, dropLeft, dropRight, endsWith, filter, foldl, foldr, fromChar, fromFloat, fromInt, fromList, indexes, indices, isEmpty, join, left, length, lines, map, pad, padLeft, padRight, repeat, replace, reverse, right, slice, split, startsWith, toFloat, toInt, toList, toLower, toUpper, trim, trimLeft, trimRight, uncons, words };
