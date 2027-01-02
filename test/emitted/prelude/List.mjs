import * as Dartea_runtime from "./Dartea_runtime.mjs";
import * as Basics from "./Basics.mjs";
import * as Maybe from "./Maybe.mjs";
const singleton = value => ({ hd: value, tl: 0 });
const repeatHelp = (result, n, value$1) => {
  while (true) {
    if (n <= 0) {
      return result;
    } else {
      result = { hd: value$1, tl: result };
      n = n - 1;
      continue;
    }
  }
};
const repeat = (n$1, value$2) => repeatHelp(0, n$1, value$2);
const rangeHelp = (lo, hi, list) => {
  while (true) {
    if (lo <= hi) {
      const $s1 = hi - 1;
      list = { hd: hi, tl: list };
      hi = $s1;
      continue;
    } else {
      return list;
    }
  }
};
const range = (lo$1, hi$1) => rangeHelp(lo$1, hi$1, 0);
const cons = (first, rest) => ({ hd: first, tl: rest });
const foldl = (func, acc, list$1) => {
  while (true) {
    if (list$1 === 0) {
      return acc;
    } else {
      const x = list$1.hd;
      const xs = list$1.tl;
      acc = Dartea_runtime.$$apply2(func, x, acc);
      list$1 = xs;
      continue;
    }
  }
};
const foldr = (func$1, acc$1, list$2) => foldl(func$1, acc$1, Dartea_runtime.$$listReverse(list$2));
const reverse = list$3 => Dartea_runtime.$$listReverse(list$3);
const map = (f, xs$1) => Dartea_runtime.$$listMap(f, xs$1);
const indexedMap = (f$1, xs$2) => Dartea_runtime.$$listIndexedMap(f$1, xs$2);
const filter = (isGood, list$4) => Dartea_runtime.$$listFilter(isGood, list$4);
const maybeCons = (f$2, mx, acc$2) => {
  const $s2 = f$2(mx);
  if (typeof $s2 === "object") {
    const value$3 = $s2._0;
    return { hd: value$3, tl: acc$2 };
  } else {
    return acc$2;
  }
};
const filterMap = (f$3, xs$3) => foldl(($s3, $s4) => maybeCons(f$3, $s3, $s4), 0, Dartea_runtime.$$listReverse(xs$3));
const length = xs$4 => Dartea_runtime.$$listLength(xs$4);
const any = (isOkay, list$5) => {
  while (true) {
    if (list$5 === 0) {
      return false;
    } else {
      const x$1 = list$5.hd;
      const xs$5 = list$5.tl;
      if (isOkay(x$1)) {
        return true;
      } else {
        list$5 = xs$5;
        continue;
      }
    }
  }
};
const member = (x$2, xs$6) => any(a => Dartea_runtime.$$eq(a, x$2), xs$6);
const all = (isOkay$1, list$6) => Basics.not(any(a$1 => Basics.not(isOkay$1(a$1)), list$6));
const maximum = list$7 => {
  if (list$7 !== 0) {
    const x$3 = list$7.hd;
    const xs$7 = list$7.tl;
    return Maybe.Just(foldl(Basics.max, x$3, xs$7));
  } else {
    return Maybe.Nothing;
  }
};
const minimum = list$8 => {
  if (list$8 !== 0) {
    const x$4 = list$8.hd;
    const xs$8 = list$8.tl;
    return Maybe.Just(foldl(Basics.min, x$4, xs$8));
  } else {
    return Maybe.Nothing;
  }
};
const sum = numbers => foldl((x$5, acc$3) => x$5 + acc$3, 0, numbers);
const product = numbers$1 => foldl((x$6, acc$4) => x$6 * acc$4, 1, numbers$1);
const append = (xs$9, ys) => {
  if (ys === 0) {
    return xs$9;
  } else {
    return foldl(cons, ys, Dartea_runtime.$$listReverse(xs$9));
  }
};
const concat = lists => foldl(append, 0, Dartea_runtime.$$listReverse(lists));
const concatMap = (f$4, list$9) => foldl(append, 0, Dartea_runtime.$$listReverse(Dartea_runtime.$$listMap(f$4, list$9)));
const intersperse = (sep, xs$10) => {
  if (xs$10 === 0) {
    return 0;
  } else {
    const hd = xs$10.hd;
    const tl = xs$10.tl;
    const step = (x$7, rest$1) => ({ hd: sep, tl: { hd: x$7, tl: rest$1 } });
    const spersed = foldl(step, 0, Dartea_runtime.$$listReverse(tl));
    return { hd: hd, tl: spersed };
  }
};
const map2Help = (f$5, xs$11, ys$1, acc$5) => {
  while (true) {
    if (xs$11 === 0) {
      return acc$5;
    } else {
      const x$8 = xs$11.hd;
      const xrest = xs$11.tl;
      if (ys$1 === 0) {
        return acc$5;
      } else {
        const y = ys$1.hd;
        const yrest = ys$1.tl;
        xs$11 = xrest;
        ys$1 = yrest;
        acc$5 = { hd: Dartea_runtime.$$apply2(f$5, x$8, y), tl: acc$5 };
        continue;
      }
    }
  }
};
const map2 = (f$6, xs$12, ys$2) => Dartea_runtime.$$listReverse(map2Help(f$6, xs$12, ys$2, 0));
const map3Help = (f$7, xs$13, ys$3, zs, acc$6) => {
  while (true) {
    const $s5 = [xs$13, ys$3, zs];
    if ($s5[0] !== 0) {
      if ($s5[1] !== 0) {
        if ($s5[2] !== 0) {
          const z = $s5[2].hd;
          const zrest = $s5[2].tl;
          const yrest$1 = $s5[1].tl;
          const xrest$1 = $s5[0].tl;
          const x$9 = $s5[0].hd;
          const y$1 = $s5[1].hd;
          xs$13 = xrest$1;
          ys$3 = yrest$1;
          zs = zrest;
          acc$6 = { hd: Dartea_runtime.$$apply3(f$7, x$9, y$1, z), tl: acc$6 };
          continue;
        } else {
          return acc$6;
        }
      } else {
        return acc$6;
      }
    } else {
      return acc$6;
    }
  }
};
const map3 = (f$8, xs$14, ys$4, zs$1) => Dartea_runtime.$$listReverse(map3Help(f$8, xs$14, ys$4, zs$1, 0));
const map4Help = (f$9, xs$15, ys$5, zs$2, ws, acc$7) => {
  while (true) {
    const $s6 = [[xs$15, ys$5], [zs$2, ws]];
    if ($s6[1][0] !== 0) {
      if ($s6[1][1] !== 0) {
        if ($s6[0][1] !== 0) {
          if ($s6[0][0] !== 0) {
            const x$10 = $s6[0][0].hd;
            const xrest$2 = $s6[0][0].tl;
            const yrest$2 = $s6[0][1].tl;
            const wrest = $s6[1][1].tl;
            const zrest$1 = $s6[1][0].tl;
            const z$1 = $s6[1][0].hd;
            const w = $s6[1][1].hd;
            const y$2 = $s6[0][1].hd;
            xs$15 = xrest$2;
            ys$5 = yrest$2;
            zs$2 = zrest$1;
            ws = wrest;
            acc$7 = { hd: Dartea_runtime.$$apply4(f$9, x$10, y$2, z$1, w), tl: acc$7 };
            continue;
          } else {
            return acc$7;
          }
        } else {
          return acc$7;
        }
      } else {
        return acc$7;
      }
    } else {
      return acc$7;
    }
  }
};
const map4 = (f$10, xs$16, ys$6, zs$3, ws$1) => Dartea_runtime.$$listReverse(map4Help(f$10, xs$16, ys$6, zs$3, ws$1, 0));
const map5Help = (f$11, xs$17, ys$7, zs$4, ws$2, vs, acc$8) => {
  while (true) {
    const $s7 = [[xs$17, ys$7], [zs$4, ws$2, vs]];
    if ($s7[1][0] !== 0) {
      if ($s7[1][1] !== 0) {
        if ($s7[1][2] !== 0) {
          if ($s7[0][1] !== 0) {
            if ($s7[0][0] !== 0) {
              const x$11 = $s7[0][0].hd;
              const xrest$3 = $s7[0][0].tl;
              const yrest$3 = $s7[0][1].tl;
              const vrest = $s7[1][2].tl;
              const wrest$1 = $s7[1][1].tl;
              const zrest$2 = $s7[1][0].tl;
              const z$2 = $s7[1][0].hd;
              const w$1 = $s7[1][1].hd;
              const v = $s7[1][2].hd;
              const y$3 = $s7[0][1].hd;
              xs$17 = xrest$3;
              ys$7 = yrest$3;
              zs$4 = zrest$2;
              ws$2 = wrest$1;
              vs = vrest;
              acc$8 = { hd: Dartea_runtime.$$apply5(f$11, x$11, y$3, z$2, w$1, v), tl: acc$8 };
              continue;
            } else {
              return acc$8;
            }
          } else {
            return acc$8;
          }
        } else {
          return acc$8;
        }
      } else {
        return acc$8;
      }
    } else {
      return acc$8;
    }
  }
};
const map5 = (f$12, xs$18, ys$8, zs$5, ws$3, vs$1) => Dartea_runtime.$$listReverse(map5Help(f$12, xs$18, ys$8, zs$5, ws$3, vs$1, 0));
const sort = xs$19 => Dartea_runtime.$$listSort(xs$19);
const sortBy = (toKey, xs$20) => Dartea_runtime.$$listSortBy(toKey, xs$20);
const sortWith = (ordering, xs$21) => Dartea_runtime.$$listSortWith(ordering, xs$21);
const isEmpty = xs$22 => {
  if (xs$22 === 0) {
    return true;
  } else {
    return false;
  }
};
const head = list$10 => {
  if (list$10 !== 0) {
    const x$12 = list$10.hd;
    return Maybe.Just(x$12);
  } else {
    return Maybe.Nothing;
  }
};
const tail = list$11 => {
  if (list$11 !== 0) {
    const xs$23 = list$11.tl;
    return Maybe.Just(xs$23);
  } else {
    return Maybe.Nothing;
  }
};
const takeHelp = (n$2, list$12, acc$9) => {
  while (true) {
    if (n$2 <= 0) {
      return acc$9;
    } else {
      if (list$12 === 0) {
        return acc$9;
      } else {
        const x$13 = list$12.hd;
        const xs$24 = list$12.tl;
        n$2 = n$2 - 1;
        list$12 = xs$24;
        acc$9 = { hd: x$13, tl: acc$9 };
        continue;
      }
    }
  }
};
const take = (n$3, list$13) => Dartea_runtime.$$listReverse(takeHelp(n$3, list$13, 0));
const drop = (n$4, list$14) => {
  while (true) {
    if (n$4 <= 0) {
      return list$14;
    } else {
      if (list$14 === 0) {
        return list$14;
      } else {
        const xs$25 = list$14.tl;
        n$4 = n$4 - 1;
        list$14 = xs$25;
        continue;
      }
    }
  }
};
const partition = (pred, list$15) => {
  const step$1 = (x$14, $p1) => {
  const trues = $p1[0];
  const falses = $p1[1];
  if (pred(x$14)) {
    return [{ hd: x$14, tl: trues }, falses];
  } else {
    return [trues, { hd: x$14, tl: falses }];
  }
};
  return foldl(step$1, [0, 0], Dartea_runtime.$$listReverse(list$15));
};
const unzip = pairs => {
  const step$2 = ($p0, $p1$1) => {
  const x$15 = $p0[0];
  const y$4 = $p0[1];
  const xs$26 = $p1$1[0];
  const ys$9 = $p1$1[1];
  return [{ hd: x$15, tl: xs$26 }, { hd: y$4, tl: ys$9 }];
};
  return foldl(step$2, [0, 0], Dartea_runtime.$$listReverse(pairs));
};
export { all, any, append, concat, concatMap, cons, drop, filter, filterMap, foldl, foldr, head, indexedMap, intersperse, isEmpty, length, map, map2, map3, map4, map5, maximum, member, minimum, partition, product, range, repeat, reverse, singleton, sort, sortBy, sortWith, sum, tail, take, unzip };
