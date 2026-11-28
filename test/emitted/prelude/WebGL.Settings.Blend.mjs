import * as WebGL$Internal from "./WebGL.Internal.mjs";
const Factor = _0 => ({ _0: _0 });
const Blender = (_0, _1, _2) => ({ _0: _0, _1: _1, _2: _2 });
const custom = $p0 => {
  const alpha = $p0.alpha;
  const color = $p0.color;
  const a = $p0.a;
  const b = $p0.b;
  const g = $p0.g;
  const r = $p0.r;
  const expand = ($p0$1, $p1) => {
  const eq1 = $p0$1._0;
  const f11 = $p0$1._1;
  const f12 = $p0$1._2;
  const eq2 = $p1._0;
  const f21 = $p1._1;
  const f22 = $p1._2;
  return WebGL$Internal.Blend(eq1, f11, f12, eq2, f21, f22, r, g, b, a);
};
  return expand(color, alpha);
};
const customAdd = ($p0$2, $p1$1) => {
  const factor1 = $p0$2._0;
  const factor2 = $p1$1._0;
  return Blender(32774, factor1, factor2);
};
const add = (factor1$1, factor2$1) => custom({ a: 0, alpha: customAdd(factor1$1, factor2$1), b: 0, color: customAdd(factor1$1, factor2$1), g: 0, r: 0 });
const customSubtract = ($p0$3, $p1$2) => {
  const factor1$2 = $p0$3._0;
  const factor2$2 = $p1$2._0;
  return Blender(32778, factor1$2, factor2$2);
};
const subtract = (factor1$3, factor2$3) => custom({ a: 0, alpha: customSubtract(factor1$3, factor2$3), b: 0, color: customSubtract(factor1$3, factor2$3), g: 0, r: 0 });
const customReverseSubtract = ($p0$4, $p1$3) => {
  const factor1$4 = $p0$4._0;
  const factor2$4 = $p1$3._0;
  return Blender(32779, factor1$4, factor2$4);
};
const reverseSubtract = (factor1$5, factor2$5) => custom({ a: 0, alpha: customReverseSubtract(factor1$5, factor2$5), b: 0, color: customReverseSubtract(factor1$5, factor2$5), g: 0, r: 0 });
const zero = Factor(0);
const one = Factor(1);
const srcColor = Factor(768);
const oneMinusSrcColor = Factor(769);
const dstColor = Factor(774);
const oneMinusDstColor = Factor(775);
const srcAlpha = Factor(770);
const oneMinusSrcAlpha = Factor(771);
const dstAlpha = Factor(772);
const oneMinusDstAlpha = Factor(773);
const srcAlphaSaturate = Factor(776);
const constantColor = Factor(32769);
const oneMinusConstantColor = Factor(32770);
const constantAlpha = Factor(32771);
const oneMinusConstantAlpha = Factor(32772);
export { add, constantAlpha, constantColor, custom, customAdd, customReverseSubtract, customSubtract, dstAlpha, dstColor, one, oneMinusConstantAlpha, oneMinusConstantColor, oneMinusDstAlpha, oneMinusDstColor, oneMinusSrcAlpha, oneMinusSrcColor, reverseSubtract, srcAlpha, srcAlphaSaturate, srcColor, subtract, zero };
