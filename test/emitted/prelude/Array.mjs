import * as Basics from "./Basics.mjs";
import * as Bitwise from "./Bitwise.mjs";
import * as Elm$JsArray from "./Elm.JsArray.mjs";
import * as List from "./List.mjs";
import * as Maybe from "./Maybe.mjs";
import * as Tuple from "./Tuple.mjs";
const SubTree = _0 => ({ TAG: "SubTree", _0: _0 });
const Leaf = _0 => ({ TAG: "Leaf", _0: _0 });
const Array_elm_builtin = (_0, _1, _2, _3) => ({ _0: _0, _1: _1, _2: _2, _3: _3 });
const shiftStep = Basics.ceiling(Basics.logBase(2, Basics.toFloat(32)));
const bitMask = Bitwise.shiftRightZfBy(32 - shiftStep, 4294967295);
const empty = Array_elm_builtin(0, shiftStep, Elm$JsArray.empty, Elm$JsArray.empty);
const isEmpty = $p0 => {
  const len = $p0._0;
  return len === 0;
};
const length = $p0$1 => {
  const len$1 = $p0$1._0;
  return len$1;
};
const compressNodes = (nodes, acc) => {
  while (true) {
    const $s1 = Elm$JsArray.initializeFromList(32, nodes);
    const node = $s1[0];
    const remainingNodes = $s1[1];
    const newAcc = { hd: SubTree(node), tl: acc };
    if (remainingNodes === 0) {
      return List.reverse(newAcc);
    } else {
      const $s2 = remainingNodes;
      const $s3 = newAcc;
      nodes = $s2;
      acc = $s3;
      continue;
    }
  }
};
const treeFromBuilder = (nodeList, nodeListSize) => {
  while (true) {
    const newNodeSize = Basics.ceiling(Basics.toFloat(nodeListSize) / Basics.toFloat(32));
    if (newNodeSize === 1) {
      return Tuple.first(Elm$JsArray.initializeFromList(32, nodeList));
    } else {
      const $s4 = compressNodes(nodeList, 0);
      const $s5 = newNodeSize;
      nodeList = $s4;
      nodeListSize = $s5;
      continue;
    }
  }
};
const builderToArray = (reverseNodeList, builder) => {
  if (builder.nodeListSize === 0) {
    return Array_elm_builtin(Elm$JsArray.length(builder.tail), shiftStep, Elm$JsArray.empty, builder.tail);
  } else {
    const treeLen = builder.nodeListSize * 32;
    const depth = Basics.floor(Basics.logBase(Basics.toFloat(32), Basics.toFloat(treeLen - 1)));
    const correctNodeList = reverseNodeList ? List.reverse(builder.nodeList) : builder.nodeList;
    const tree = treeFromBuilder(correctNodeList, builder.nodeListSize);
    const $s6 = depth * shiftStep;
    return Array_elm_builtin(Elm$JsArray.length(builder.tail) + treeLen, (5 > $s6) ? 5 : $s6, tree, builder.tail);
  }
};
const initializeHelp = (fn, fromIndex, len$2, nodeList$1, tail) => {
  while (true) {
    if (fromIndex < 0) {
      return builderToArray(false, { nodeList: nodeList$1, nodeListSize: (len$2 / 32) | 0, tail: tail });
    } else {
      const leaf = Leaf(Elm$JsArray.initialize(32, fromIndex, fn));
      const $s7 = fn;
      const $s8 = fromIndex - 32;
      const $s9 = len$2;
      const $s10 = { hd: leaf, tl: nodeList$1 };
      const $s11 = tail;
      fn = $s7;
      fromIndex = $s8;
      len$2 = $s9;
      nodeList$1 = $s10;
      tail = $s11;
      continue;
    }
  }
};
const initialize = (len$3, fn$1) => {
  if (len$3 <= 0) {
    return empty;
  } else {
    const tailLen = Basics.remainderBy(32, len$3);
    const tail$1 = Elm$JsArray.initialize(tailLen, len$3 - tailLen, fn$1);
    const initialFromIndex = (len$3 - tailLen) - 32;
    return initializeHelp(fn$1, initialFromIndex, len$3, 0, tail$1);
  }
};
const repeat = (n, e) => initialize(n, $p0$2 => e);
const fromListHelp = (list, nodeList$2, nodeListSize$1) => {
  while (true) {
    const $s12 = Elm$JsArray.initializeFromList(32, list);
    const jsArray = $s12[0];
    const remainingItems = $s12[1];
    if (Elm$JsArray.length(jsArray) < 32) {
      return builderToArray(true, { nodeList: nodeList$2, nodeListSize: nodeListSize$1, tail: jsArray });
    } else {
      const $s13 = remainingItems;
      const $s14 = { hd: Leaf(jsArray), tl: nodeList$2 };
      const $s15 = nodeListSize$1 + 1;
      list = $s13;
      nodeList$2 = $s14;
      nodeListSize$1 = $s15;
      continue;
    }
  }
};
const fromList = list$1 => {
  if (list$1 === 0) {
    return empty;
  } else {
    return fromListHelp(list$1, 0, 0);
  }
};
const getHelp = (shift, index, tree$1) => {
  while (true) {
    const pos = Bitwise.and(bitMask, Bitwise.shiftRightZfBy(shift, index));
    const $s16 = Elm$JsArray.unsafeGet(pos, tree$1);
    switch ($s16.TAG) {
      case "SubTree":
        const subTree = $s16._0;
        const $s17 = shift - shiftStep;
        const $s18 = index;
        const $s19 = subTree;
        shift = $s17;
        index = $s18;
        tree$1 = $s19;
        continue;
      case "Leaf":
        const values = $s16._0;
        return Elm$JsArray.unsafeGet(Bitwise.and(bitMask, index), values);
    }
  }
};
const get = (index$1, $p1) => {
  const len$4 = $p1._0;
  const startShift = $p1._1;
  const tree$2 = $p1._2;
  const tail$2 = $p1._3;
  if ((index$1 < 0) || (index$1 >= len$4)) {
    return Maybe.Nothing;
  } else {
    if (index$1 >= Bitwise.shiftLeftBy(5, Bitwise.shiftRightZfBy(5, len$4))) {
      return Maybe.Just(Elm$JsArray.unsafeGet(Bitwise.and(bitMask, index$1), tail$2));
    } else {
      return Maybe.Just(getHelp(startShift, index$1, tree$2));
    }
  }
};
const setHelp = (shift$1, index$2, value, tree$3) => {
  const pos$1 = Bitwise.and(bitMask, Bitwise.shiftRightZfBy(shift$1, index$2));
  const $s20 = Elm$JsArray.unsafeGet(pos$1, tree$3);
  switch ($s20.TAG) {
    case "SubTree":
      const subTree$1 = $s20._0;
      const newSub = setHelp(shift$1 - shiftStep, index$2, value, subTree$1);
      return Elm$JsArray.unsafeSet(pos$1, SubTree(newSub), tree$3);
    case "Leaf":
      const values$1 = $s20._0;
      const newLeaf = Elm$JsArray.unsafeSet(Bitwise.and(bitMask, index$2), value, values$1);
      return Elm$JsArray.unsafeSet(pos$1, Leaf(newLeaf), tree$3);
  }
};
const set = (index$3, value$1, $p2) => {
  const array = $p2;
  const len$5 = $p2._0;
  const startShift$1 = $p2._1;
  const tree$4 = $p2._2;
  const tail$3 = $p2._3;
  if ((index$3 < 0) || (index$3 >= len$5)) {
    return array;
  } else {
    if (index$3 >= Bitwise.shiftLeftBy(5, Bitwise.shiftRightZfBy(5, len$5))) {
      return Array_elm_builtin(len$5, startShift$1, tree$4, Elm$JsArray.unsafeSet(Bitwise.and(bitMask, index$3), value$1, tail$3));
    } else {
      return Array_elm_builtin(len$5, startShift$1, setHelp(startShift$1, index$3, value$1, tree$4), tail$3);
    }
  }
};
const insertTailInTree = (shift$2, index$4, tail$4, tree$5) => {
  const pos$2 = Bitwise.and(bitMask, Bitwise.shiftRightZfBy(shift$2, index$4));
  if (pos$2 >= Elm$JsArray.length(tree$5)) {
    if (shift$2 === 5) {
      return Elm$JsArray.push(Leaf(tail$4), tree$5);
    } else {
      const newSub$3 = SubTree(insertTailInTree(shift$2 - shiftStep, index$4, tail$4, Elm$JsArray.empty));
      return Elm$JsArray.push(newSub$3, tree$5);
    }
  } else {
    const value$2 = Elm$JsArray.unsafeGet(pos$2, tree$5);
    switch (value$2.TAG) {
      case "SubTree":
        const subTree$2 = value$2._0;
        const newSub$1 = SubTree(insertTailInTree(shift$2 - shiftStep, index$4, tail$4, subTree$2));
        return Elm$JsArray.unsafeSet(pos$2, newSub$1, tree$5);
      case "Leaf":
        const newSub$2 = SubTree(insertTailInTree(shift$2 - shiftStep, index$4, tail$4, Elm$JsArray.singleton(value$2)));
        return Elm$JsArray.unsafeSet(pos$2, newSub$2, tree$5);
    }
  }
};
const unsafeReplaceTail = (newTail, $p1$1) => {
  const len$6 = $p1$1._0;
  const startShift$2 = $p1$1._1;
  const tree$6 = $p1$1._2;
  const tail$5 = $p1$1._3;
  const originalTailLen = Elm$JsArray.length(tail$5);
  const newTailLen = Elm$JsArray.length(newTail);
  const newArrayLen = len$6 + (newTailLen - originalTailLen);
  if (newTailLen === 32) {
    const overflow = Bitwise.shiftRightZfBy(shiftStep, newArrayLen) > Bitwise.shiftLeftBy(startShift$2, 1);
    if (overflow) {
      const newShift = startShift$2 + shiftStep;
      const newTree = insertTailInTree(newShift, len$6, newTail, Elm$JsArray.singleton(SubTree(tree$6)));
      return Array_elm_builtin(newArrayLen, newShift, newTree, Elm$JsArray.empty);
    } else {
      return Array_elm_builtin(newArrayLen, startShift$2, insertTailInTree(startShift$2, len$6, newTail, tree$6), Elm$JsArray.empty);
    }
  } else {
    return Array_elm_builtin(newArrayLen, startShift$2, tree$6, newTail);
  }
};
const push = (a, $p1$2) => {
  const array$1 = $p1$2;
  const tail$6 = $p1$2._3;
  return unsafeReplaceTail(Elm$JsArray.push(a, tail$6), array$1);
};
const foldr = (func, baseCase, $p2$1) => {
  const tree$7 = $p2$1._2;
  const tail$7 = $p2$1._3;
  const helper = (node$1, acc$1) => {
  switch (node$1.TAG) {
    case "SubTree":
      const subTree$3 = node$1._0;
      return Elm$JsArray.foldr(helper, acc$1, subTree$3);
    case "Leaf":
      const values$2 = node$1._0;
      return Elm$JsArray.foldr(func, acc$1, values$2);
  }
};
  return Elm$JsArray.foldr(helper, Elm$JsArray.foldr(func, baseCase, tail$7), tree$7);
};
const toList = array$2 => foldr(List.cons, 0, array$2);
const toIndexedList = $p0$3 => {
  const array$3 = $p0$3;
  const len$7 = $p0$3._0;
  const helper$1 = (entry, $p1$3) => {
  const index$5 = $p1$3[0];
  const list$2 = $p1$3[1];
  return [index$5 - 1, { hd: [index$5, entry], tl: list$2 }];
};
  return Tuple.second(foldr(helper$1, [len$7 - 1, 0], array$3));
};
const foldl = (func$1, baseCase$1, $p2$2) => {
  const tree$8 = $p2$2._2;
  const tail$8 = $p2$2._3;
  const helper$2 = (node$2, acc$2) => {
  switch (node$2.TAG) {
    case "SubTree":
      const subTree$4 = node$2._0;
      return Elm$JsArray.foldl(helper$2, acc$2, subTree$4);
    case "Leaf":
      const values$3 = node$2._0;
      return Elm$JsArray.foldl(func$1, acc$2, values$3);
  }
};
  return Elm$JsArray.foldl(func$1, Elm$JsArray.foldl(helper$2, baseCase$1, tree$8), tail$8);
};
const filter = (isGood, array$4) => fromList(foldr((x, xs) => {
  if (isGood(x)) {
    return { hd: x, tl: xs };
  } else {
    return xs;
  }
}, 0, array$4));
const map = (func$2, $p1$4) => {
  const len$8 = $p1$4._0;
  const startShift$3 = $p1$4._1;
  const tree$9 = $p1$4._2;
  const tail$9 = $p1$4._3;
  const helper$3 = node$3 => {
  switch (node$3.TAG) {
    case "SubTree":
      const subTree$5 = node$3._0;
      return SubTree(Elm$JsArray.map(helper$3, subTree$5));
    case "Leaf":
      const values$4 = node$3._0;
      return Leaf(Elm$JsArray.map(func$2, values$4));
  }
};
  return Array_elm_builtin(len$8, startShift$3, Elm$JsArray.map(helper$3, tree$9), Elm$JsArray.map(func$2, tail$9));
};
const indexedMap = (func$3, $p1$5) => {
  const len$9 = $p1$5._0;
  const tree$10 = $p1$5._2;
  const tail$10 = $p1$5._3;
  const helper$4 = (node$4, builder$1) => {
  switch (node$4.TAG) {
    case "SubTree":
      const subTree$6 = node$4._0;
      return Elm$JsArray.foldl(helper$4, builder$1, subTree$6);
    case "Leaf":
      const leaf$1 = node$4._0;
      const offset = builder$1.nodeListSize * 32;
      const mappedLeaf = Leaf(Elm$JsArray.indexedMap(func$3, offset, leaf$1));
      return { nodeList: { hd: mappedLeaf, tl: builder$1.nodeList }, nodeListSize: builder$1.nodeListSize + 1, tail: builder$1.tail };
  }
};
  const initialBuilder = { nodeList: 0, nodeListSize: 0, tail: Elm$JsArray.indexedMap(func$3, Bitwise.shiftLeftBy(5, Bitwise.shiftRightZfBy(5, len$9)), tail$10) };
  return builderToArray(true, Elm$JsArray.foldl(helper$4, initialBuilder, tree$10));
};
const appendHelpBuilder = (tail$11, builder$2) => {
  const appended = Elm$JsArray.appendN(32, builder$2.tail, tail$11);
  const tailLen$1 = Elm$JsArray.length(tail$11);
  const notAppended = (32 - Elm$JsArray.length(builder$2.tail)) - tailLen$1;
  if (notAppended < 0) {
    return { nodeList: { hd: Leaf(appended), tl: builder$2.nodeList }, nodeListSize: builder$2.nodeListSize + 1, tail: Elm$JsArray.slice(notAppended, tailLen$1, tail$11) };
  } else {
    if (notAppended === 0) {
      return { nodeList: { hd: Leaf(appended), tl: builder$2.nodeList }, nodeListSize: builder$2.nodeListSize + 1, tail: Elm$JsArray.empty };
    } else {
      return { nodeList: builder$2.nodeList, nodeListSize: builder$2.nodeListSize, tail: appended };
    }
  }
};
const appendHelpTree = (toAppend, $p1$6) => {
  const array$5 = $p1$6;
  const len$10 = $p1$6._0;
  const tree$11 = $p1$6._2;
  const tail$12 = $p1$6._3;
  const appended$1 = Elm$JsArray.appendN(32, tail$12, toAppend);
  const itemsToAppend = Elm$JsArray.length(toAppend);
  const notAppended$1 = (32 - Elm$JsArray.length(tail$12)) - itemsToAppend;
  const newArray = unsafeReplaceTail(appended$1, array$5);
  if (notAppended$1 < 0) {
    const nextTail = Elm$JsArray.slice(notAppended$1, itemsToAppend, toAppend);
    return unsafeReplaceTail(nextTail, newArray);
  } else {
    return newArray;
  }
};
const builderFromArray = $p0$4 => {
  const len$11 = $p0$4._0;
  const tree$12 = $p0$4._2;
  const tail$13 = $p0$4._3;
  const helper$5 = (node$5, acc$3) => {
  switch (node$5.TAG) {
    case "SubTree":
      const subTree$7 = node$5._0;
      return Elm$JsArray.foldl(helper$5, acc$3, subTree$7);
    case "Leaf":
      return { hd: node$5, tl: acc$3 };
  }
};
  return { nodeList: Elm$JsArray.foldl(helper$5, 0, tree$12), nodeListSize: (len$11 / 32) | 0, tail: tail$13 };
};
const append = ($p0$5, $p1$7) => {
  const a$1 = $p0$5;
  const aTail = $p0$5._3;
  const bLen = $p1$7._0;
  const bTree = $p1$7._2;
  const bTail = $p1$7._3;
  if (bLen <= 128) {
    const foldHelper$1 = (node$7, array$6) => {
  switch (node$7.TAG) {
    case "SubTree":
      const tree$14 = node$7._0;
      return Elm$JsArray.foldl(foldHelper$1, array$6, tree$14);
    case "Leaf":
      const leaf$3 = node$7._0;
      return appendHelpTree(leaf$3, array$6);
  }
};
    return appendHelpTree(bTail, Elm$JsArray.foldl(foldHelper$1, a$1, bTree));
  } else {
    const foldHelper = (node$6, builder$3) => {
  switch (node$6.TAG) {
    case "SubTree":
      const tree$13 = node$6._0;
      return Elm$JsArray.foldl(foldHelper, builder$3, tree$13);
    case "Leaf":
      const leaf$2 = node$6._0;
      return appendHelpBuilder(leaf$2, builder$3);
  }
};
    return builderToArray(true, appendHelpBuilder(bTail, Elm$JsArray.foldl(foldHelper, builderFromArray(a$1), bTree)));
  }
};
const sliceLeft = (from, $p1$8) => {
  const array$7 = $p1$8;
  const len$12 = $p1$8._0;
  const tree$15 = $p1$8._2;
  const tail$14 = $p1$8._3;
  if (from === 0) {
    return array$7;
  } else {
    if (from >= Bitwise.shiftLeftBy(5, Bitwise.shiftRightZfBy(5, len$12))) {
      return Array_elm_builtin(len$12 - from, shiftStep, Elm$JsArray.empty, Elm$JsArray.slice(from - Bitwise.shiftLeftBy(5, Bitwise.shiftRightZfBy(5, len$12)), Elm$JsArray.length(tail$14), tail$14));
    } else {
      const helper$6 = (node$8, acc$4) => {
  switch (node$8.TAG) {
    case "SubTree":
      const subTree$8 = node$8._0;
      return Elm$JsArray.foldr(helper$6, acc$4, subTree$8);
    case "Leaf":
      const leaf$4 = node$8._0;
      return { hd: leaf$4, tl: acc$4 };
  }
};
      const leafNodes = Elm$JsArray.foldr(helper$6, { hd: tail$14, tl: 0 }, tree$15);
      const skipNodes = (from / 32) | 0;
      const nodesToInsert = List.drop(skipNodes, leafNodes);
      if (nodesToInsert === 0) {
        return empty;
      } else {
        const head = nodesToInsert.hd;
        const rest = nodesToInsert.tl;
        const firstSlice = from - (skipNodes * 32);
        const initialBuilder$1 = { nodeList: 0, nodeListSize: 0, tail: Elm$JsArray.slice(firstSlice, Elm$JsArray.length(head), head) };
        return builderToArray(true, List.foldl(appendHelpBuilder, initialBuilder$1, rest));
      }
    }
  }
};
const fetchNewTail = (shift$3, end, treeEnd, tree$16) => {
  while (true) {
    const pos$3 = Bitwise.and(bitMask, Bitwise.shiftRightZfBy(shift$3, treeEnd));
    const $s21 = Elm$JsArray.unsafeGet(pos$3, tree$16);
    switch ($s21.TAG) {
      case "SubTree":
        const sub = $s21._0;
        const $s22 = shift$3 - shiftStep;
        const $s23 = end;
        const $s24 = treeEnd;
        const $s25 = sub;
        shift$3 = $s22;
        end = $s23;
        treeEnd = $s24;
        tree$16 = $s25;
        continue;
      case "Leaf":
        const values$5 = $s21._0;
        return Elm$JsArray.slice(0, Bitwise.and(bitMask, end), values$5);
    }
  }
};
const hoistTree = (oldShift, newShift$1, tree$17) => {
  while (true) {
    if ((oldShift <= newShift$1) || (Elm$JsArray.length(tree$17) === 0)) {
      return tree$17;
    } else {
      const $s26 = Elm$JsArray.unsafeGet(0, tree$17);
      switch ($s26.TAG) {
        case "SubTree":
          const sub$1 = $s26._0;
          const $s27 = oldShift - shiftStep;
          const $s28 = newShift$1;
          const $s29 = sub$1;
          oldShift = $s27;
          newShift$1 = $s28;
          tree$17 = $s29;
          continue;
        case "Leaf":
          return tree$17;
      }
    }
  }
};
const sliceTree = (shift$4, endIdx, tree$18) => {
  const lastPos = Bitwise.and(bitMask, Bitwise.shiftRightZfBy(shift$4, endIdx));
  const $s30 = Elm$JsArray.unsafeGet(lastPos, tree$18);
  switch ($s30.TAG) {
    case "SubTree":
      const sub$2 = $s30._0;
      const newSub$4 = sliceTree(shift$4 - shiftStep, endIdx, sub$2);
      if (Elm$JsArray.length(newSub$4) === 0) {
        return Elm$JsArray.slice(0, lastPos, tree$18);
      } else {
        return Elm$JsArray.unsafeSet(lastPos, SubTree(newSub$4), Elm$JsArray.slice(0, lastPos + 1, tree$18));
      }
    case "Leaf":
      return Elm$JsArray.slice(0, lastPos, tree$18);
  }
};
const sliceRight = (end$1, $p1$9) => {
  const array$8 = $p1$9;
  const len$13 = $p1$9._0;
  const startShift$4 = $p1$9._1;
  const tree$19 = $p1$9._2;
  const tail$15 = $p1$9._3;
  if (end$1 === len$13) {
    return array$8;
  } else {
    if (end$1 >= Bitwise.shiftLeftBy(5, Bitwise.shiftRightZfBy(5, len$13))) {
      return Array_elm_builtin(end$1, startShift$4, tree$19, Elm$JsArray.slice(0, Bitwise.and(bitMask, end$1), tail$15));
    } else {
      const endIdx$1 = Bitwise.shiftLeftBy(5, Bitwise.shiftRightZfBy(5, end$1));
      const $s31 = endIdx$1 - 1;
      const depth$1 = Basics.floor(Basics.logBase(Basics.toFloat(32), Basics.toFloat((1 > $s31) ? 1 : $s31)));
      const $s32 = depth$1 * shiftStep;
      const newShift$2 = (5 > $s32) ? 5 : $s32;
      return Array_elm_builtin(end$1, newShift$2, hoistTree(startShift$4, newShift$2, sliceTree(startShift$4, endIdx$1, tree$19)), fetchNewTail(startShift$4, end$1, endIdx$1, tree$19));
    }
  }
};
const translateIndex = (index$6, $p1$10) => {
  const len$14 = $p1$10._0;
  const posIndex = (index$6 < 0) ? len$14 + index$6 : index$6;
  if (posIndex < 0) {
    return 0;
  } else {
    if (posIndex > len$14) {
      return len$14;
    } else {
      return posIndex;
    }
  }
};
const slice = (from$1, to, array$9) => {
  const correctFrom = translateIndex(from$1, array$9);
  const correctTo = translateIndex(to, array$9);
  if (correctFrom > correctTo) {
    return empty;
  } else {
    return sliceLeft(correctFrom, sliceRight(correctTo, array$9));
  }
};
export { append, empty, filter, foldl, foldr, fromList, get, indexedMap, initialize, isEmpty, length, map, push, repeat, set, slice, toIndexedList, toList };
