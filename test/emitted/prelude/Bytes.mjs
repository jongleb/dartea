import * as Dartea_bytes from "./Dartea_bytes.mjs";
const LE = "LE";
const BE = "BE";
const width = Dartea_bytes.$$Bytes$width;
const getHostEndianness = Dartea_bytes.$$Bytes$getHostEndianness(LE, BE);
export { BE, LE, getHostEndianness, width };
