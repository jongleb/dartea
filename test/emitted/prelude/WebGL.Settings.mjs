import * as WebGL$Internal from "./WebGL.Internal.mjs";
const FaceMode = _0 => ({ _0: _0 });
const scissor = (eta1, eta2, eta3, eta4) => WebGL$Internal.Scissor(eta1, eta2, eta3, eta4);
const colorMask = (eta1$1, eta2$1, eta3$1, eta4$1) => WebGL$Internal.ColorMask(eta1$1, eta2$1, eta3$1, eta4$1);
const polygonOffset = (eta1$2, eta2$2) => WebGL$Internal.PolygonOffset(eta1$2, eta2$2);
const sampleAlphaToCoverage = WebGL$Internal.SampleAlphaToCoverage;
const sampleCoverage = (eta1$3, eta2$3) => WebGL$Internal.SampleCoverage(eta1$3, eta2$3);
const cullFace = $p0 => {
  const faceMode = $p0._0;
  return WebGL$Internal.CullFace(faceMode);
};
const front = FaceMode(1028);
const back = FaceMode(1029);
const frontAndBack = FaceMode(1032);
export { back, colorMask, cullFace, front, frontAndBack, polygonOffset, sampleAlphaToCoverage, sampleCoverage, scissor };
