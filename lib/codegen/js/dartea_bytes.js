const $$bytesCurry = (f, args) => {
  const n = f.length === 0 ? 1 : f.length;
  if (args.length === n) return f(...args);
  if (args.length < n) return (...more) => $$bytesCurry(f, [...args, ...more]);
  return $$bytesCurry(f(...args.slice(0, n)), args.slice(n));
};

const $$bytesApply2 = (f, x, y) => (f.length === 2 ? f(x, y) : $$bytesCurry(f, [x, y]));

const $$Bytes$width = (bytes) => bytes.byteLength;

const $$Bytes$getHostEndianness = (le, be) => async () =>
  new Uint8Array(new Uint32Array([1]).buffer)[0] === 1 ? le : be;

const $$Bytes$encode = (width, write) => {
  const bytes = new DataView(new ArrayBuffer(width));
  $$bytesApply2(write, bytes, 0);
  return bytes;
};

const $$Bytes$write_i8 = (bytes, offset, n) => (bytes.setInt8(offset, n), offset + 1);
const $$Bytes$write_i16 = (bytes, offset, n, le) => (bytes.setInt16(offset, n, le), offset + 2);
const $$Bytes$write_i32 = (bytes, offset, n, le) => (bytes.setInt32(offset, n, le), offset + 4);
const $$Bytes$write_u8 = (bytes, offset, n) => (bytes.setUint8(offset, n), offset + 1);
const $$Bytes$write_u16 = (bytes, offset, n, le) => (bytes.setUint16(offset, n, le), offset + 2);
const $$Bytes$write_u32 = (bytes, offset, n, le) => (bytes.setUint32(offset, n, le), offset + 4);
const $$Bytes$write_f32 = (bytes, offset, n, le) => (bytes.setFloat32(offset, n, le), offset + 4);
const $$Bytes$write_f64 = (bytes, offset, n, le) => (bytes.setFloat64(offset, n, le), offset + 8);

const $$Bytes$write_bytes = (bytes, offset, source) => {
  new Uint8Array(bytes.buffer, bytes.byteOffset + offset, source.byteLength).set(
    new Uint8Array(source.buffer, source.byteOffset, source.byteLength),
  );
  return offset + source.byteLength;
};

const $$Bytes$getStringWidth = (text) => {
  let width = 0;
  for (let index = 0; index < text.length; index++) {
    const code = text.charCodeAt(index);
    width += code < 0x80 ? 1 : code < 0x800 ? 2 : code < 0xd800 || 0xdbff < code ? 3 : (index++, 4);
  }
  return width;
};

const $$Bytes$write_string = (bytes, offset, text) => {
  for (let index = 0; index < text.length; index++) {
    let code = text.charCodeAt(index);
    if (code < 0x80) {
      bytes.setUint8(offset, code);
      offset += 1;
    } else if (code < 0x800) {
      bytes.setUint16(offset, 0xc080 | (((code >>> 6) & 0x1f) << 8) | (code & 0x3f));
      offset += 2;
    } else if (code < 0xd800 || 0xdbff < code) {
      bytes.setUint16(offset, 0xe080 | (((code >>> 12) & 0xf) << 8) | ((code >>> 6) & 0x3f));
      bytes.setUint8(offset + 2, 0x80 | (code & 0x3f));
      offset += 3;
    } else {
      code = (code - 0xd800) * 0x400 + text.charCodeAt(++index) - 0xdc00 + 0x10000;
      bytes.setUint32(
        offset,
        0xf0808080 |
          (((code >>> 18) & 0x7) << 24) |
          (((code >>> 12) & 0x3f) << 16) |
          (((code >>> 6) & 0x3f) << 8) |
          (code & 0x3f),
      );
      offset += 4;
    }
  }
  return offset;
};

const $$Bytes$decode = (decoder, bytes) => {
  try {
    return { _0: $$bytesApply2(decoder, bytes, 0)[1] };
  } catch {
    return "Nothing";
  }
};

const $$Bytes$read_i8 = (bytes, offset) => [offset + 1, bytes.getInt8(offset)];
const $$Bytes$read_i16 = (le, bytes, offset) => [offset + 2, bytes.getInt16(offset, le)];
const $$Bytes$read_i32 = (le, bytes, offset) => [offset + 4, bytes.getInt32(offset, le)];
const $$Bytes$read_u8 = (bytes, offset) => [offset + 1, bytes.getUint8(offset)];
const $$Bytes$read_u16 = (le, bytes, offset) => [offset + 2, bytes.getUint16(offset, le)];
const $$Bytes$read_u32 = (le, bytes, offset) => [offset + 4, bytes.getUint32(offset, le)];
const $$Bytes$read_f32 = (le, bytes, offset) => [offset + 4, bytes.getFloat32(offset, le)];
const $$Bytes$read_f64 = (le, bytes, offset) => [offset + 8, bytes.getFloat64(offset, le)];

const $$Bytes$read_bytes = (length, bytes, offset) => [
  offset + length,
  new DataView(bytes.buffer, bytes.byteOffset + offset, length),
];

const $$Bytes$read_string = (length, bytes, offset) => {
  let text = "";
  const end = offset + length;
  while (offset < end) {
    const byte = bytes.getUint8(offset++);
    if (byte < 128) text += String.fromCharCode(byte);
    else if ((byte & 0xe0) === 0xc0)
      text += String.fromCharCode(((byte & 0x1f) << 6) | (bytes.getUint8(offset++) & 0x3f));
    else if ((byte & 0xf0) === 0xe0)
      text += String.fromCharCode(
        ((byte & 0xf) << 12) | ((bytes.getUint8(offset++) & 0x3f) << 6) | (bytes.getUint8(offset++) & 0x3f),
      );
    else {
      const code =
        (((byte & 0x7) << 18) |
          ((bytes.getUint8(offset++) & 0x3f) << 12) |
          ((bytes.getUint8(offset++) & 0x3f) << 6) |
          (bytes.getUint8(offset++) & 0x3f)) -
        0x10000;
      text += String.fromCharCode(Math.floor(code / 0x400) + 0xd800, (code % 0x400) + 0xdc00);
    }
  }
  return [offset, text];
};

const $$Bytes$decodeFailure = (_bytes, _offset) => {
  throw 0;
};

export {
  $$Bytes$width,
  $$Bytes$getHostEndianness,
  $$Bytes$encode,
  $$Bytes$write_i8,
  $$Bytes$write_i16,
  $$Bytes$write_i32,
  $$Bytes$write_u8,
  $$Bytes$write_u16,
  $$Bytes$write_u32,
  $$Bytes$write_f32,
  $$Bytes$write_f64,
  $$Bytes$write_bytes,
  $$Bytes$getStringWidth,
  $$Bytes$write_string,
  $$Bytes$decode,
  $$Bytes$read_i8,
  $$Bytes$read_i16,
  $$Bytes$read_i32,
  $$Bytes$read_u8,
  $$Bytes$read_u16,
  $$Bytes$read_u32,
  $$Bytes$read_f32,
  $$Bytes$read_f64,
  $$Bytes$read_bytes,
  $$Bytes$read_string,
  $$Bytes$decodeFailure,
};
