import * as Dartea_runtime from "./Dartea_runtime.mjs";
import * as Dartea_bytes from "./Dartea_bytes.mjs";
import * as Bytes from "./Bytes.mjs";
const Loop = _0 => ({ TAG: "Loop", _0: _0 });
const Done = _0 => ({ TAG: "Done", _0: _0 });
const Decoder = _0 => ({ _0: _0 });
const decode = ($p0, bs) => {
  const decoder = $p0._0;
  return Dartea_bytes.$$Bytes$decode(decoder, bs);
};
const signedInt8 = Decoder(Dartea_bytes.$$Bytes$read_i8);
const signedInt16 = endianness => Decoder(($s1, $s2) => Dartea_bytes.$$Bytes$read_i16(endianness === Bytes.LE, $s1, $s2));
const signedInt32 = endianness$1 => Decoder(($s3, $s4) => Dartea_bytes.$$Bytes$read_i32(endianness$1 === Bytes.LE, $s3, $s4));
const unsignedInt8 = Decoder(Dartea_bytes.$$Bytes$read_u8);
const unsignedInt16 = endianness$2 => Decoder(($s5, $s6) => Dartea_bytes.$$Bytes$read_u16(endianness$2 === Bytes.LE, $s5, $s6));
const unsignedInt32 = endianness$3 => Decoder(($s7, $s8) => Dartea_bytes.$$Bytes$read_u32(endianness$3 === Bytes.LE, $s7, $s8));
const float32 = endianness$4 => Decoder(($s9, $s10) => Dartea_bytes.$$Bytes$read_f32(endianness$4 === Bytes.LE, $s9, $s10));
const float64 = endianness$5 => Decoder(($s11, $s12) => Dartea_bytes.$$Bytes$read_f64(endianness$5 === Bytes.LE, $s11, $s12));
const bytes = n => Decoder(($s13, $s14) => Dartea_bytes.$$Bytes$read_bytes(n, $s13, $s14));
const string = n$1 => Decoder(($s15, $s16) => Dartea_bytes.$$Bytes$read_string(n$1, $s15, $s16));
const map = (func, $p1) => {
  const decodeA = $p1._0;
  return Decoder((bites, offset) => {
  const $s17 = decodeA(bites, offset);
  const aOffset = $s17[0];
  const a = $s17[1];
  return [aOffset, Dartea_runtime.$$apply1(func, a)];
});
};
const map2 = (func$1, $p1$1, $p2) => {
  const decodeA$1 = $p1$1._0;
  const decodeB = $p2._0;
  return Decoder((bites$1, offset$1) => {
  const $s18 = decodeA$1(bites$1, offset$1);
  const aOffset$1 = $s18[0];
  const a$1 = $s18[1];
  const $s19 = decodeB(bites$1, aOffset$1);
  const bOffset = $s19[0];
  const b = $s19[1];
  return [bOffset, Dartea_runtime.$$apply2(func$1, a$1, b)];
});
};
const map3 = (func$2, $p1$2, $p2$1, $p3) => {
  const decodeA$2 = $p1$2._0;
  const decodeB$1 = $p2$1._0;
  const decodeC = $p3._0;
  return Decoder((bites$2, offset$2) => {
  const $s20 = decodeA$2(bites$2, offset$2);
  const aOffset$2 = $s20[0];
  const a$2 = $s20[1];
  const $s21 = decodeB$1(bites$2, aOffset$2);
  const bOffset$1 = $s21[0];
  const b$1 = $s21[1];
  const $s22 = decodeC(bites$2, bOffset$1);
  const cOffset = $s22[0];
  const c = $s22[1];
  return [cOffset, Dartea_runtime.$$apply3(func$2, a$2, b$1, c)];
});
};
const map4 = (func$3, $p1$3, $p2$2, $p3$1, $p4) => {
  const decodeA$3 = $p1$3._0;
  const decodeB$2 = $p2$2._0;
  const decodeC$1 = $p3$1._0;
  const decodeD = $p4._0;
  return Decoder((bites$3, offset$3) => {
  const $s23 = decodeA$3(bites$3, offset$3);
  const aOffset$3 = $s23[0];
  const a$3 = $s23[1];
  const $s24 = decodeB$2(bites$3, aOffset$3);
  const bOffset$2 = $s24[0];
  const b$2 = $s24[1];
  const $s25 = decodeC$1(bites$3, bOffset$2);
  const cOffset$1 = $s25[0];
  const c$1 = $s25[1];
  const $s26 = decodeD(bites$3, cOffset$1);
  const dOffset = $s26[0];
  const d = $s26[1];
  return [dOffset, Dartea_runtime.$$apply4(func$3, a$3, b$2, c$1, d)];
});
};
const map5 = (func$4, $p1$4, $p2$3, $p3$2, $p4$1, $p5) => {
  const decodeA$4 = $p1$4._0;
  const decodeB$3 = $p2$3._0;
  const decodeC$2 = $p3$2._0;
  const decodeD$1 = $p4$1._0;
  const decodeE = $p5._0;
  return Decoder((bites$4, offset$4) => {
  const $s27 = decodeA$4(bites$4, offset$4);
  const aOffset$4 = $s27[0];
  const a$4 = $s27[1];
  const $s28 = decodeB$3(bites$4, aOffset$4);
  const bOffset$3 = $s28[0];
  const b$3 = $s28[1];
  const $s29 = decodeC$2(bites$4, bOffset$3);
  const cOffset$2 = $s29[0];
  const c$2 = $s29[1];
  const $s30 = decodeD$1(bites$4, cOffset$2);
  const dOffset$1 = $s30[0];
  const d$1 = $s30[1];
  const $s31 = decodeE(bites$4, dOffset$1);
  const eOffset = $s31[0];
  const e = $s31[1];
  return [eOffset, Dartea_runtime.$$apply5(func$4, a$4, b$3, c$2, d$1, e)];
});
};
const andThen = (callback, $p1$5) => {
  const decodeA$5 = $p1$5._0;
  return Decoder((bites$5, offset$5) => {
  const $s32 = decodeA$5(bites$5, offset$5);
  const newOffset = $s32[0];
  const a$5 = $s32[1];
  const $s33 = callback(a$5);
  const decodeB$4 = $s33._0;
  return decodeB$4(bites$5, newOffset);
});
};
const succeed = a$6 => Decoder(($p0$1, offset$6) => [offset$6, a$6]);
const fail = Decoder(Dartea_bytes.$$Bytes$decodeFailure);
const loopHelp = (state, callback$1, bites$6, offset$7) => {
  while (true) {
    const $s34 = callback$1(state);
    const decoder$1 = $s34._0;
    const $s35 = decoder$1(bites$6, offset$7);
    const newOffset$1 = $s35[0];
    const step = $s35[1];
    switch (step.TAG) {
      case "Loop":
        const newState = step._0;
        const $s36 = newState;
        const $s37 = callback$1;
        const $s38 = bites$6;
        const $s39 = newOffset$1;
        state = $s36;
        callback$1 = $s37;
        bites$6 = $s38;
        offset$7 = $s39;
        continue;
      case "Done":
        const result = step._0;
        return [newOffset$1, result];
    }
  }
};
const loop = (state$1, callback$2) => Decoder(($s40, $s41) => loopHelp(state$1, callback$2, $s40, $s41));
export { Done, Loop, andThen, bytes, decode, fail, float32, float64, loop, map, map2, map3, map4, map5, signedInt16, signedInt32, signedInt8, string, succeed, unsignedInt16, unsignedInt32, unsignedInt8 };
