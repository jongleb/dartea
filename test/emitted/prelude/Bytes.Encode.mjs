import * as Dartea_bytes from "./Dartea_bytes.mjs";
import * as Bytes$ from "./Bytes.mjs";
const I8 = _0 => ({ TAG: "I8", _0: _0 });
const I16 = (_0, _1) => ({ TAG: "I16", _0: _0, _1: _1 });
const I32 = (_0, _1) => ({ TAG: "I32", _0: _0, _1: _1 });
const U8 = _0 => ({ TAG: "U8", _0: _0 });
const U16 = (_0, _1) => ({ TAG: "U16", _0: _0, _1: _1 });
const U32 = (_0, _1) => ({ TAG: "U32", _0: _0, _1: _1 });
const F32 = (_0, _1) => ({ TAG: "F32", _0: _0, _1: _1 });
const F64 = (_0, _1) => ({ TAG: "F64", _0: _0, _1: _1 });
const Seq = (_0, _1) => ({ TAG: "Seq", _0: _0, _1: _1 });
const Utf8 = (_0, _1) => ({ TAG: "Utf8", _0: _0, _1: _1 });
const Bytes = _0 => ({ TAG: "Bytes", _0: _0 });
const getWidth = builder => {
  switch (builder.TAG) {
    case "I8":
      return 1;
    case "I16":
      return 2;
    case "I32":
      return 4;
    case "U8":
      return 1;
    case "U16":
      return 2;
    case "U32":
      return 4;
    case "F32":
      return 4;
    case "F64":
      return 8;
    case "Seq":
      const w = builder._0;
      return w;
    case "Utf8":
      const w$1 = builder._0;
      return w$1;
    case "Bytes":
      const bs = builder._0;
      return Dartea_bytes.$$Bytes$width(bs);
  }
};
const write = (builder$1, mb, offset) => {
  switch (builder$1.TAG) {
    case "I8":
      const n = builder$1._0;
      return Dartea_bytes.$$Bytes$write_i8(mb, offset, n);
    case "I16":
      const e = builder$1._0;
      const n$1 = builder$1._1;
      return Dartea_bytes.$$Bytes$write_i16(mb, offset, n$1, e === Bytes$.LE);
    case "I32":
      const e$1 = builder$1._0;
      const n$2 = builder$1._1;
      return Dartea_bytes.$$Bytes$write_i32(mb, offset, n$2, e$1 === Bytes$.LE);
    case "U8":
      const n$3 = builder$1._0;
      return Dartea_bytes.$$Bytes$write_u8(mb, offset, n$3);
    case "U16":
      const e$2 = builder$1._0;
      const n$4 = builder$1._1;
      return Dartea_bytes.$$Bytes$write_u16(mb, offset, n$4, e$2 === Bytes$.LE);
    case "U32":
      const e$3 = builder$1._0;
      const n$5 = builder$1._1;
      return Dartea_bytes.$$Bytes$write_u32(mb, offset, n$5, e$3 === Bytes$.LE);
    case "F32":
      const e$4 = builder$1._0;
      const n$6 = builder$1._1;
      return Dartea_bytes.$$Bytes$write_f32(mb, offset, n$6, e$4 === Bytes$.LE);
    case "F64":
      const e$5 = builder$1._0;
      const n$7 = builder$1._1;
      return Dartea_bytes.$$Bytes$write_f64(mb, offset, n$7, e$5 === Bytes$.LE);
    case "Seq":
      const bs$1 = builder$1._1;
      return writeSequence(bs$1, mb, offset);
    case "Utf8":
      const s = builder$1._1;
      return Dartea_bytes.$$Bytes$write_string(mb, offset, s);
    case "Bytes":
      const bs$2 = builder$1._0;
      return Dartea_bytes.$$Bytes$write_bytes(mb, offset, bs$2);
  }
};
const writeSequence = (builders, mb$1, offset$1) => {
  while (true) {
    if (builders === 0) {
      return offset$1;
    } else {
      const b = builders.hd;
      const bs$3 = builders.tl;
      const $s1 = bs$3;
      const $s2 = mb$1;
      const $s3 = write(b, mb$1, offset$1);
      builders = $s1;
      mb$1 = $s2;
      offset$1 = $s3;
      continue;
    }
  }
};
const encode = encoder => Dartea_bytes.$$Bytes$encode(getWidth(encoder), ($s4, $s5) => write(encoder, $s4, $s5));
const signedInt8 = eta1 => I8(eta1);
const signedInt16 = (eta1$1, eta2) => I16(eta1$1, eta2);
const signedInt32 = (eta1$2, eta2$1) => I32(eta1$2, eta2$1);
const unsignedInt8 = eta1$3 => U8(eta1$3);
const unsignedInt16 = (eta1$4, eta2$2) => U16(eta1$4, eta2$2);
const unsignedInt32 = (eta1$5, eta2$3) => U32(eta1$5, eta2$3);
const float32 = (eta1$6, eta2$4) => F32(eta1$6, eta2$4);
const float64 = (eta1$7, eta2$5) => F64(eta1$7, eta2$5);
const bytes = eta1$8 => Bytes(eta1$8);
const string = str => Utf8(Dartea_bytes.$$Bytes$getStringWidth(str), str);
const getStringWidth = Dartea_bytes.$$Bytes$getStringWidth;
const getWidths = (width, builders$1) => {
  while (true) {
    if (builders$1 === 0) {
      return width;
    } else {
      const b$1 = builders$1.hd;
      const bs$4 = builders$1.tl;
      const $s6 = width + getWidth(b$1);
      const $s7 = bs$4;
      width = $s6;
      builders$1 = $s7;
      continue;
    }
  }
};
const sequence = builders$2 => Seq(getWidths(0, builders$2), builders$2);
export { bytes, encode, float32, float64, getStringWidth, sequence, signedInt16, signedInt32, signedInt8, string, unsignedInt16, unsignedInt32, unsignedInt8 };
