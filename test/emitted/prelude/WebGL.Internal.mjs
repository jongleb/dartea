import * as Dartea_webgl from "./Dartea_webgl.mjs";
const Blend = (_0, _1, _2, _3, _4, _5, _6, _7, _8, _9) => ({ TAG: "Blend", _0: _0, _1: _1, _2: _2, _3: _3, _4: _4, _5: _5, _6: _6, _7: _7, _8: _8, _9: _9 });
const DepthTest = (_0, _1, _2, _3) => ({ TAG: "DepthTest", _0: _0, _1: _1, _2: _2, _3: _3 });
const StencilTest = (_0, _1, _2, _3, _4, _5, _6, _7, _8, _9, _10) => ({ TAG: "StencilTest", _0: _0, _1: _1, _2: _2, _3: _3, _4: _4, _5: _5, _6: _6, _7: _7, _8: _8, _9: _9, _10: _10 });
const Scissor = (_0, _1, _2, _3) => ({ TAG: "Scissor", _0: _0, _1: _1, _2: _2, _3: _3 });
const ColorMask = (_0, _1, _2, _3) => ({ TAG: "ColorMask", _0: _0, _1: _1, _2: _2, _3: _3 });
const CullFace = _0 => ({ TAG: "CullFace", _0: _0 });
const PolygonOffset = (_0, _1) => ({ TAG: "PolygonOffset", _0: _0, _1: _1 });
const SampleCoverage = (_0, _1) => ({ TAG: "SampleCoverage", _0: _0, _1: _1 });
const SampleAlphaToCoverage = "SampleAlphaToCoverage";
const Alpha = _0 => ({ TAG: "Alpha", _0: _0 });
const Depth = _0 => ({ TAG: "Depth", _0: _0 });
const Stencil = _0 => ({ TAG: "Stencil", _0: _0 });
const Antialias = "Antialias";
const ClearColor = (_0, _1, _2, _3) => ({ TAG: "ClearColor", _0: _0, _1: _1, _2: _2, _3: _3 });
const PreserveDrawingBuffer = "PreserveDrawingBuffer";
const enableOption = (ctx, option) => {
  if (option.TAG === "Alpha") {
    return Dartea_webgl.$$WebGL$enableAlpha(ctx, option);
  } else {
    if (option.TAG === "Depth") {
      return Dartea_webgl.$$WebGL$enableDepth(ctx, option);
    } else {
      if (option.TAG === "Stencil") {
        return Dartea_webgl.$$WebGL$enableStencil(ctx, option);
      } else {
        if (option === "Antialias") {
          return Dartea_webgl.$$WebGL$enableAntialias(ctx, option);
        } else {
          if (option.TAG === "ClearColor") {
            return Dartea_webgl.$$WebGL$enableClearColor(ctx, option);
          } else {
            return Dartea_webgl.$$WebGL$enablePreserveDrawingBuffer(ctx, option);
          }
        }
      }
    }
  }
};
const enableSetting = (cache, setting) => {
  if (setting.TAG === "Blend") {
    return Dartea_webgl.$$WebGL$enableBlend(cache, setting);
  } else {
    if (setting.TAG === "DepthTest") {
      return Dartea_webgl.$$WebGL$enableDepthTest(cache, setting);
    } else {
      if (setting.TAG === "StencilTest") {
        return Dartea_webgl.$$WebGL$enableStencilTest(cache, setting);
      } else {
        if (setting.TAG === "Scissor") {
          return Dartea_webgl.$$WebGL$enableScissor(cache, setting);
        } else {
          if (setting.TAG === "ColorMask") {
            return Dartea_webgl.$$WebGL$enableColorMask(cache, setting);
          } else {
            if (setting.TAG === "CullFace") {
              return Dartea_webgl.$$WebGL$enableCullFace(cache, setting);
            } else {
              if (setting.TAG === "PolygonOffset") {
                return Dartea_webgl.$$WebGL$enablePolygonOffset(cache, setting);
              } else {
                if (setting.TAG === "SampleCoverage") {
                  return Dartea_webgl.$$WebGL$enableSampleCoverage(cache, setting);
                } else {
                  return Dartea_webgl.$$WebGL$enableSampleAlphaToCoverage(cache);
                }
              }
            }
          }
        }
      }
    }
  }
};
export { Alpha, Antialias, Blend, ClearColor, ColorMask, CullFace, Depth, DepthTest, PolygonOffset, PreserveDrawingBuffer, SampleAlphaToCoverage, SampleCoverage, Scissor, Stencil, StencilTest, enableOption, enableSetting };
