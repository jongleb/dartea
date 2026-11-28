import * as Dartea_runtime from "./Dartea_runtime.mjs";
import * as Basics from "./Basics.mjs";
import * as WebGL$Internal from "./WebGL.Internal.mjs";
const Test = _0 => ({ _0: _0 });
const Operation = _0 => ({ _0: _0 });
const testSeparate = ($p0, options1, options2) => {
  const writeMask = $p0.writeMask;
  const mask = $p0.mask;
  const ref = $p0.ref;
  const expandTest = ($p0$1, fn) => {
  const expandedTest = $p0$1._0;
  return Dartea_runtime.$$apply1(fn, expandedTest);
};
  const expandOp = ($p0$2, fn$1) => {
  const op = $p0$2._0;
  return Dartea_runtime.$$apply1(fn$1, op);
};
  const expand = (options, eta1) => Basics.composeR($s1 => expandTest(options.test, $s1), $s6 => Basics.composeR($s2 => expandOp(options.fail, $s2), $s5 => Basics.composeR($s3 => expandOp(options.zfail, $s3), $s4 => expandOp(options.zpass, $s4), $s5), $s6), eta1);
  return expand(options2, expand(options1, ($s7, $s8, $s9, $s10, $s11, $s12, $s13, $s14) => WebGL$Internal.StencilTest(ref, mask, writeMask, $s7, $s8, $s9, $s10, $s11, $s12, $s13, $s14)));
};
const test = stencilTest => testSeparate({ mask: stencilTest.mask, ref: stencilTest.ref, writeMask: stencilTest.writeMask }, { fail: stencilTest.fail, test: stencilTest.test, zfail: stencilTest.zfail, zpass: stencilTest.zpass }, { fail: stencilTest.fail, test: stencilTest.test, zfail: stencilTest.zfail, zpass: stencilTest.zpass });
const always = Test(519);
const equal = Test(514);
const never = Test(512);
const less = Test(513);
const greater = Test(516);
const notEqual = Test(517);
const lessOrEqual = Test(515);
const greaterOrEqual = Test(518);
const replace = Operation(7681);
const keep = Operation(7680);
const zero = Operation(0);
const increment = Operation(7682);
const decrement = Operation(7683);
const invert = Operation(5386);
const incrementWrap = Operation(34055);
const decrementWrap = Operation(34056);
export { always, decrement, decrementWrap, equal, greater, greaterOrEqual, increment, incrementWrap, invert, keep, less, lessOrEqual, never, notEqual, replace, test, testSeparate, zero };
