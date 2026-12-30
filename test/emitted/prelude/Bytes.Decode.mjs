import * as Dartea_runtime from "./Dartea_runtime.mjs";
import * as Dartea_bytes from "./Dartea_bytes.mjs";
import * as Bytes from "./Bytes.mjs";
const Loop = _0 => ({ TAG: "Loop", _0: _0 });
const Done = _0 => ({ TAG: "Done", _0: _0 });
const decode = ($p0, bs) => Dartea_bytes.$$Bytes$decode($p0, bs);
const signedInt8 = Dartea_bytes.$$Bytes$read_i8;
const signedInt16 = endianness => {
  const $s1 = endianness === Bytes.LE;
  return ($s2, $s3) => Dartea_bytes.$$Bytes$read_i16($s1, $s2, $s3);
};
const signedInt32 = endianness$1 => {
  const $s4 = endianness$1 === Bytes.LE;
  return ($s5, $s6) => Dartea_bytes.$$Bytes$read_i32($s4, $s5, $s6);
};
const unsignedInt8 = Dartea_bytes.$$Bytes$read_u8;
const unsignedInt16 = endianness$2 => {
  const $s7 = endianness$2 === Bytes.LE;
  return ($s8, $s9) => Dartea_bytes.$$Bytes$read_u16($s7, $s8, $s9);
};
const unsignedInt32 = endianness$3 => {
  const $s10 = endianness$3 === Bytes.LE;
  return ($s11, $s12) => Dartea_bytes.$$Bytes$read_u32($s10, $s11, $s12);
};
const float32 = endianness$4 => {
  const $s13 = endianness$4 === Bytes.LE;
  return ($s14, $s15) => Dartea_bytes.$$Bytes$read_f32($s13, $s14, $s15);
};
const float64 = endianness$5 => {
  const $s16 = endianness$5 === Bytes.LE;
  return ($s17, $s18) => Dartea_bytes.$$Bytes$read_f64($s16, $s17, $s18);
};
const bytes = n => ($s19, $s20) => Dartea_bytes.$$Bytes$read_bytes(n, $s19, $s20);
const string = n$1 => ($s21, $s22) => Dartea_bytes.$$Bytes$read_string(n$1, $s21, $s22);
const map = (func, $p1) => (bites, offset) => {
  const $s23 = $p1(bites, offset);
  const aOffset = $s23[0];
  const a = $s23[1];
  return [aOffset, Dartea_runtime.$$apply1(func, a)];
};
const map2 = (func$1, $p1$1, $p2) => (bites$1, offset$1) => {
  const $s24 = $p1$1(bites$1, offset$1);
  const aOffset$1 = $s24[0];
  const a$1 = $s24[1];
  const $s25 = $p2(bites$1, aOffset$1);
  const bOffset = $s25[0];
  const b = $s25[1];
  return [bOffset, Dartea_runtime.$$apply2(func$1, a$1, b)];
};
const map3 = (func$2, $p1$2, $p2$1, $p3) => (bites$2, offset$2) => {
  const $s26 = $p1$2(bites$2, offset$2);
  const aOffset$2 = $s26[0];
  const a$2 = $s26[1];
  const $s27 = $p2$1(bites$2, aOffset$2);
  const bOffset$1 = $s27[0];
  const b$1 = $s27[1];
  const $s28 = $p3(bites$2, bOffset$1);
  const cOffset = $s28[0];
  const c = $s28[1];
  return [cOffset, Dartea_runtime.$$apply3(func$2, a$2, b$1, c)];
};
const map4 = (func$3, $p1$3, $p2$2, $p3$1, $p4) => (bites$3, offset$3) => {
  const $s29 = $p1$3(bites$3, offset$3);
  const aOffset$3 = $s29[0];
  const a$3 = $s29[1];
  const $s30 = $p2$2(bites$3, aOffset$3);
  const bOffset$2 = $s30[0];
  const b$2 = $s30[1];
  const $s31 = $p3$1(bites$3, bOffset$2);
  const cOffset$1 = $s31[0];
  const c$1 = $s31[1];
  const $s32 = $p4(bites$3, cOffset$1);
  const dOffset = $s32[0];
  const d = $s32[1];
  return [dOffset, Dartea_runtime.$$apply4(func$3, a$3, b$2, c$1, d)];
};
const map5 = (func$4, $p1$4, $p2$3, $p3$2, $p4$1, $p5) => (bites$4, offset$4) => {
  const $s33 = $p1$4(bites$4, offset$4);
  const aOffset$4 = $s33[0];
  const a$4 = $s33[1];
  const $s34 = $p2$3(bites$4, aOffset$4);
  const bOffset$3 = $s34[0];
  const b$3 = $s34[1];
  const $s35 = $p3$2(bites$4, bOffset$3);
  const cOffset$2 = $s35[0];
  const c$2 = $s35[1];
  const $s36 = $p4$1(bites$4, cOffset$2);
  const dOffset$1 = $s36[0];
  const d$1 = $s36[1];
  const $s37 = $p5(bites$4, dOffset$1);
  const eOffset = $s37[0];
  const e = $s37[1];
  return [eOffset, Dartea_runtime.$$apply5(func$4, a$4, b$3, c$2, d$1, e)];
};
const andThen = (callback, $p1$5) => (bites$5, offset$5) => {
  const $s38 = $p1$5(bites$5, offset$5);
  const newOffset = $s38[0];
  const a$5 = $s38[1];
  const $s39 = callback(a$5);
  const decodeB = $s39;
  return decodeB(bites$5, newOffset);
};
const succeed = a$6 => ($p0$1, offset$6) => [offset$6, a$6];
const fail = Dartea_bytes.$$Bytes$decodeFailure;
const loopHelp = (state, callback$1, bites$6, offset$7) => {
  while (true) {
    const $s40 = callback$1(state);
    const decoder = $s40;
    const $s41 = decoder(bites$6, offset$7);
    const newOffset$1 = $s41[0];
    const step = $s41[1];
    switch (step.TAG) {
      case "Loop":
        const newState = step._0;
        const $s42 = newState;
        const $s43 = callback$1;
        const $s44 = bites$6;
        const $s45 = newOffset$1;
        state = $s42;
        callback$1 = $s43;
        bites$6 = $s44;
        offset$7 = $s45;
        continue;
      case "Done":
        const result = step._0;
        return [newOffset$1, result];
    }
  }
};
const loop = (state$1, callback$2) => ($s46, $s47) => loopHelp(state$1, callback$2, $s46, $s47);
export { Done, Loop, andThen, bytes, decode, fail, float32, float64, loop, map, map2, map3, map4, map5, signedInt16, signedInt32, signedInt8, string, succeed, unsignedInt16, unsignedInt32, unsignedInt8 };
