import * as WebGL$Internal from "./WebGL.Internal.mjs";
const less = $p0 => {
  const far = $p0.far;
  const near = $p0.near;
  const write = $p0.write;
  return WebGL$Internal.DepthTest(513, write, near, far);
};
const $$default = less({ far: 1, near: 0, write: true });
const never = $p0$1 => {
  const far$1 = $p0$1.far;
  const near$1 = $p0$1.near;
  const write$1 = $p0$1.write;
  return WebGL$Internal.DepthTest(512, write$1, near$1, far$1);
};
const always = $p0$2 => {
  const far$2 = $p0$2.far;
  const near$2 = $p0$2.near;
  const write$2 = $p0$2.write;
  return WebGL$Internal.DepthTest(519, write$2, near$2, far$2);
};
const equal = $p0$3 => {
  const far$3 = $p0$3.far;
  const near$3 = $p0$3.near;
  const write$3 = $p0$3.write;
  return WebGL$Internal.DepthTest(514, write$3, near$3, far$3);
};
const greater = $p0$4 => {
  const far$4 = $p0$4.far;
  const near$4 = $p0$4.near;
  const write$4 = $p0$4.write;
  return WebGL$Internal.DepthTest(516, write$4, near$4, far$4);
};
const notEqual = $p0$5 => {
  const far$5 = $p0$5.far;
  const near$5 = $p0$5.near;
  const write$5 = $p0$5.write;
  return WebGL$Internal.DepthTest(517, write$5, near$5, far$5);
};
const lessOrEqual = $p0$6 => {
  const far$6 = $p0$6.far;
  const near$6 = $p0$6.near;
  const write$6 = $p0$6.write;
  return WebGL$Internal.DepthTest(515, write$6, near$6, far$6);
};
const greaterOrEqual = $p0$7 => {
  const far$7 = $p0$7.far;
  const near$7 = $p0$7.near;
  const write$7 = $p0$7.write;
  return WebGL$Internal.DepthTest(518, write$7, near$7, far$7);
};
const Options = ($a0, $a1, $a2) => ({ far: $a2, near: $a1, write: $a0 });
export { Options, always, $$default, equal, greater, greaterOrEqual, less, lessOrEqual, never, notEqual };
