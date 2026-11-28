const $$webglGuid = { next: 0 };

const $$webglApply2 = (f, x, y) => (f.length === 2 ? f(x, y) : f(x)(y));

const $$webglEach = (fn, list) => {
  for (let rest = list; rest !== 0; rest = rest.tl) fn(rest.hd);
};

const $$webglLength = (list) => {
  let length = 0;
  for (let rest = list; rest !== 0; rest = rest.tl) length++;
  return length;
};

const $$webglFrame =
  typeof requestAnimationFrame !== "undefined"
    ? requestAnimationFrame
    : (callback) => setTimeout(callback, 1000 / 60);

const $$WebGL$entity = (settings, vert, frag, mesh, uniforms) => ({
  settings,
  vert,
  frag,
  mesh,
  uniforms,
});

const $$WebGL$enableBlend = (cache, setting) => {
  const blend = cache.blend;
  blend.toggle = cache.toggle;
  if (!blend.enabled) {
    cache.gl.enable(cache.gl.BLEND);
    blend.enabled = true;
  }
  if (blend._0 !== setting._0 || blend._3 !== setting._3) {
    cache.gl.blendEquationSeparate(setting._0, setting._3);
    blend._0 = setting._0;
    blend._3 = setting._3;
  }
  if (
    blend._1 !== setting._1 ||
    blend._2 !== setting._2 ||
    blend._4 !== setting._4 ||
    blend._5 !== setting._5
  ) {
    cache.gl.blendFuncSeparate(setting._1, setting._2, setting._4, setting._5);
    blend._1 = setting._1;
    blend._2 = setting._2;
    blend._4 = setting._4;
    blend._5 = setting._5;
  }
  if (
    blend._6 !== setting._6 ||
    blend._7 !== setting._7 ||
    blend._8 !== setting._8 ||
    blend._9 !== setting._9
  ) {
    cache.gl.blendColor(setting._6, setting._7, setting._8, setting._9);
    blend._6 = setting._6;
    blend._7 = setting._7;
    blend._8 = setting._8;
    blend._9 = setting._9;
  }
};

const $$WebGL$enableDepthTest = (cache, setting) => {
  const depthTest = cache.depthTest;
  depthTest.toggle = cache.toggle;
  if (!depthTest.enabled) {
    cache.gl.enable(cache.gl.DEPTH_TEST);
    depthTest.enabled = true;
  }
  if (depthTest._0 !== setting._0) {
    cache.gl.depthFunc(setting._0);
    depthTest._0 = setting._0;
  }
  if (depthTest._1 !== setting._1) {
    cache.gl.depthMask(setting._1);
    depthTest._1 = setting._1;
  }
  if (depthTest._2 !== setting._2 || depthTest._3 !== setting._3) {
    cache.gl.depthRange(setting._2, setting._3);
    depthTest._2 = setting._2;
    depthTest._3 = setting._3;
  }
};

const $$WebGL$enableStencilTest = (cache, setting) => {
  const stencilTest = cache.stencilTest;
  stencilTest.toggle = cache.toggle;
  if (!stencilTest.enabled) {
    cache.gl.enable(cache.gl.STENCIL_TEST);
    stencilTest.enabled = true;
  }
  if (
    stencilTest._3 !== setting._3 ||
    stencilTest._0 !== setting._0 ||
    stencilTest._1 !== setting._1
  ) {
    cache.gl.stencilFuncSeparate(cache.gl.FRONT, setting._3, setting._0, setting._1);
    stencilTest._3 = setting._3;
  }
  if (
    stencilTest._4 !== setting._4 ||
    stencilTest._5 !== setting._5 ||
    stencilTest._6 !== setting._6
  ) {
    cache.gl.stencilOpSeparate(cache.gl.FRONT, setting._4, setting._5, setting._6);
    stencilTest._4 = setting._4;
    stencilTest._5 = setting._5;
    stencilTest._6 = setting._6;
  }
  if (stencilTest._2 !== setting._2) {
    cache.gl.stencilMask(setting._2);
    stencilTest._2 = setting._2;
  }
  if (
    stencilTest._7 !== setting._7 ||
    stencilTest._0 !== setting._0 ||
    stencilTest._1 !== setting._1
  ) {
    cache.gl.stencilFuncSeparate(cache.gl.BACK, setting._7, setting._0, setting._1);
    stencilTest._7 = setting._7;
    stencilTest._0 = setting._0;
    stencilTest._1 = setting._1;
  }
  if (
    stencilTest._8 !== setting._8 ||
    stencilTest._9 !== setting._9 ||
    stencilTest._10 !== setting._10
  ) {
    cache.gl.stencilOpSeparate(cache.gl.BACK, setting._8, setting._9, setting._10);
    stencilTest._8 = setting._8;
    stencilTest._9 = setting._9;
    stencilTest._10 = setting._10;
  }
};

const $$WebGL$enableScissor = (cache, setting) => {
  const scissor = cache.scissor;
  scissor.toggle = cache.toggle;
  if (!scissor.enabled) {
    cache.gl.enable(cache.gl.SCISSOR_TEST);
    scissor.enabled = true;
  }
  if (
    scissor._0 !== setting._0 ||
    scissor._1 !== setting._1 ||
    scissor._2 !== setting._2 ||
    scissor._3 !== setting._3
  ) {
    cache.gl.scissor(setting._0, setting._1, setting._2, setting._3);
    scissor._0 = setting._0;
    scissor._1 = setting._1;
    scissor._2 = setting._2;
    scissor._3 = setting._3;
  }
};

const $$WebGL$enableColorMask = (cache, setting) => {
  const colorMask = cache.colorMask;
  colorMask.toggle = cache.toggle;
  colorMask.enabled = true;
  if (
    colorMask._0 !== setting._0 ||
    colorMask._1 !== setting._1 ||
    colorMask._2 !== setting._2 ||
    colorMask._3 !== setting._3
  ) {
    cache.gl.colorMask(setting._0, setting._1, setting._2, setting._3);
    colorMask._0 = setting._0;
    colorMask._1 = setting._1;
    colorMask._2 = setting._2;
    colorMask._3 = setting._3;
  }
};

const $$WebGL$enableCullFace = (cache, setting) => {
  const cullFace = cache.cullFace;
  cullFace.toggle = cache.toggle;
  if (!cullFace.enabled) {
    cache.gl.enable(cache.gl.CULL_FACE);
    cullFace.enabled = true;
  }
  if (cullFace._0 !== setting._0) {
    cache.gl.cullFace(setting._0);
    cullFace._0 = setting._0;
  }
};

const $$WebGL$enablePolygonOffset = (cache, setting) => {
  const polygonOffset = cache.polygonOffset;
  polygonOffset.toggle = cache.toggle;
  if (!polygonOffset.enabled) {
    cache.gl.enable(cache.gl.POLYGON_OFFSET_FILL);
    polygonOffset.enabled = true;
  }
  if (polygonOffset._0 !== setting._0 || polygonOffset._1 !== setting._1) {
    cache.gl.polygonOffset(setting._0, setting._1);
    polygonOffset._0 = setting._0;
    polygonOffset._1 = setting._1;
  }
};

const $$WebGL$enableSampleCoverage = (cache, setting) => {
  const sampleCoverage = cache.sampleCoverage;
  sampleCoverage.toggle = cache.toggle;
  if (!sampleCoverage.enabled) {
    cache.gl.enable(cache.gl.SAMPLE_COVERAGE);
    sampleCoverage.enabled = true;
  }
  if (sampleCoverage._0 !== setting._0 || sampleCoverage._1 !== setting._1) {
    cache.gl.sampleCoverage(setting._0, setting._1);
    sampleCoverage._0 = setting._0;
    sampleCoverage._1 = setting._1;
  }
};

const $$WebGL$enableSampleAlphaToCoverage = (cache) => {
  const sampleAlphaToCoverage = cache.sampleAlphaToCoverage;
  sampleAlphaToCoverage.toggle = cache.toggle;
  if (!sampleAlphaToCoverage.enabled) {
    cache.gl.enable(cache.gl.SAMPLE_ALPHA_TO_COVERAGE);
    sampleAlphaToCoverage.enabled = true;
  }
};

const $$webglDisableBlend = (cache) => {
  if (cache.blend.enabled) {
    cache.gl.disable(cache.gl.BLEND);
    cache.blend.enabled = false;
  }
};

const $$webglDisableDepthTest = (cache) => {
  if (cache.depthTest.enabled) {
    cache.gl.disable(cache.gl.DEPTH_TEST);
    cache.depthTest.enabled = false;
  }
};

const $$webglDisableStencilTest = (cache) => {
  if (cache.stencilTest.enabled) {
    cache.gl.disable(cache.gl.STENCIL_TEST);
    cache.stencilTest.enabled = false;
  }
};

const $$webglDisableScissor = (cache) => {
  if (cache.scissor.enabled) {
    cache.gl.disable(cache.gl.SCISSOR_TEST);
    cache.scissor.enabled = false;
  }
};

const $$webglDisableColorMask = (cache) => {
  const colorMask = cache.colorMask;
  if (!colorMask._0 || !colorMask._1 || !colorMask._2 || !colorMask._3) {
    cache.gl.colorMask(true, true, true, true);
    colorMask._0 = true;
    colorMask._1 = true;
    colorMask._2 = true;
    colorMask._3 = true;
  }
};

const $$webglSettings = [
  "blend",
  "depthTest",
  "stencilTest",
  "scissor",
  "colorMask",
  "cullFace",
  "polygonOffset",
  "sampleCoverage",
  "sampleAlphaToCoverage",
];

const $$webglDisable = [
  $$webglDisableBlend,
  $$webglDisableDepthTest,
  $$webglDisableStencilTest,
  $$webglDisableScissor,
  $$webglDisableColorMask,
  (cache) => cache.gl.disable(cache.gl.CULL_FACE),
  (cache) => cache.gl.disable(cache.gl.POLYGON_OFFSET_FILL),
  (cache) => cache.gl.disable(cache.gl.SAMPLE_COVERAGE),
  (cache) => cache.gl.disable(cache.gl.SAMPLE_ALPHA_TO_COVERAGE),
];

const $$webglCompile = (gl, src, type) => {
  const shader = gl.createShader(type);
  gl.shaderSource(shader, "#extension GL_OES_standard_derivatives : enable\n" + src);
  gl.compileShader(shader);
  return shader;
};

const $$webglLink = (gl, vshader, fshader) => {
  const program = gl.createProgram();
  gl.attachShader(program, vshader);
  gl.attachShader(program, fshader);
  gl.linkProgram(program);
  if (!gl.getProgramParameter(program, gl.LINK_STATUS)) {
    throw (
      "Link failed: " +
      gl.getProgramInfoLog(program) +
      "\nvs info-log: " +
      gl.getShaderInfoLog(vshader) +
      "\nfs info-log: " +
      gl.getShaderInfoLog(fshader)
    );
  }
  return program;
};

const $$webglAttributeInfo = (gl, type) => {
  switch (type) {
    case gl.FLOAT:
      return { size: 1, arraySize: 1, type: Float32Array, baseType: gl.FLOAT };
    case gl.FLOAT_VEC2:
      return { size: 2, arraySize: 1, type: Float32Array, baseType: gl.FLOAT };
    case gl.FLOAT_VEC3:
      return { size: 3, arraySize: 1, type: Float32Array, baseType: gl.FLOAT };
    case gl.FLOAT_VEC4:
      return { size: 4, arraySize: 1, type: Float32Array, baseType: gl.FLOAT };
    case gl.FLOAT_MAT4:
      return { size: 4, arraySize: 4, type: Float32Array, baseType: gl.FLOAT };
    case gl.INT:
      return { size: 1, arraySize: 1, type: Int32Array, baseType: gl.INT };
  }
};

const $$webglBindAttribute = (gl, attribute, mesh, attributes) => {
  const elemSize = mesh._0.elemSize;
  const fill = (data, count, offset, elem, key) => {
    if (elemSize === 1) {
      for (let i = 0; i < count; i++) {
        data[offset++] = count === 1 ? elem[key] : elem[key][i];
      }
    } else {
      for (let corner = 0; corner < elemSize; corner++) {
        for (let i = 0; i < count; i++) {
          data[offset++] = count === 1 ? elem[corner][key] : elem[corner][key][i];
        }
      }
    }
  };
  const info = $$webglAttributeInfo(gl, attribute.type);
  if (info === undefined) {
    throw new Error("No info available for: " + attribute.type);
  }
  let index = 0;
  const stride = info.size * info.arraySize * elemSize;
  const array = new info.type($$webglLength(mesh._1) * stride);
  $$webglEach((elem) => {
    fill(array, info.size * info.arraySize, index, elem, attributes[attribute.name] || attribute.name);
    index += stride;
  }, mesh._1);
  const buffer = gl.createBuffer();
  gl.bindBuffer(gl.ARRAY_BUFFER, buffer);
  gl.bufferData(gl.ARRAY_BUFFER, array, gl.STATIC_DRAW);
  return buffer;
};

const $$webglIndices = (list, indexSize) => {
  const indices = new Uint32Array($$webglLength(list) * indexSize);
  let offset = 0;
  $$webglEach((elem) => {
    if (indexSize === 1) {
      indices[offset++] = elem;
    } else {
      for (let i = 0; i < indexSize; i++) indices[offset++] = elem[i];
    }
  }, list);
  return indices;
};

const $$webglBindSetup = (gl, mesh) => {
  if (mesh._0.indexSize > 0) {
    const indexBuffer = gl.createBuffer();
    const indices = $$webglIndices(mesh._2, mesh._0.indexSize);
    gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER, indexBuffer);
    gl.bufferData(gl.ELEMENT_ARRAY_BUFFER, indices, gl.STATIC_DRAW);
    return { numIndices: indices.length, indexBuffer, buffers: {} };
  }
  return {
    numIndices: mesh._0.elemSize * $$webglLength(mesh._1),
    indexBuffer: null,
    buffers: {},
  };
};

const $$webglUniformSetters = (gl, model, program, uniformsMap) => {
  const glProgram = program.glProgram;
  const currentUniforms = program.currentUniforms;
  let textureCounter = 0;
  const cache = model.cache;
  const setter = (uniform) => {
    const uniformName = uniform.name;
    const location = gl.getUniformLocation(glProgram, uniformName);
    const changed = (value, set) => {
      if (currentUniforms[uniformName] !== value) {
        set(value);
        currentUniforms[uniformName] = value;
      }
    };
    switch (uniform.type) {
      case gl.INT:
      case gl.BOOL:
        return (value) => changed(value, () => gl.uniform1i(location, value));
      case gl.FLOAT:
        return (value) => changed(value, () => gl.uniform1f(location, value));
      case gl.FLOAT_VEC2:
        return (value) => changed(value, () => gl.uniform2f(location, value[0], value[1]));
      case gl.FLOAT_VEC3:
        return (value) =>
          changed(value, () => gl.uniform3f(location, value[0], value[1], value[2]));
      case gl.FLOAT_VEC4:
        return (value) =>
          changed(value, () => gl.uniform4f(location, value[0], value[1], value[2], value[3]));
      case gl.FLOAT_MAT4:
        return (value) =>
          changed(value, () => gl.uniformMatrix4fv(location, false, new Float32Array(value)));
      case gl.SAMPLER_2D: {
        const unit = textureCounter++;
        return (texture) => {
          gl.activeTexture(gl.TEXTURE0 + unit);
          let made = cache.textures.get(texture);
          if (!made) {
            made = texture.createTexture(gl);
            cache.textures.set(texture, made);
          }
          gl.bindTexture(gl.TEXTURE_2D, made);
          changed(texture, () => gl.uniform1i(location, unit));
        };
      }
      default:
        return () => {};
    }
  };
  const setters = {};
  const count = gl.getProgramParameter(glProgram, gl.ACTIVE_UNIFORMS);
  for (let i = 0; i < count; i++) {
    const uniform = gl.getActiveUniform(glProgram, i);
    setters[uniformsMap[uniform.name] || uniform.name] = setter(uniform);
  }
  return setters;
};

const $$webglDraw = (model) => {
  const cache = model.cache;
  const gl = cache.gl;
  if (!gl) return;
  gl.viewport(0, 0, gl.drawingBufferWidth, gl.drawingBufferHeight);
  if (!cache.depthTest._1) {
    gl.depthMask(true);
    cache.depthTest._1 = true;
  }
  if (cache.stencilTest._2 !== cache.STENCIL_WRITEMASK) {
    gl.stencilMask(cache.STENCIL_WRITEMASK);
    cache.stencilTest._2 = cache.STENCIL_WRITEMASK;
  }
  $$webglDisableScissor(cache);
  $$webglDisableColorMask(cache);
  gl.clear(gl.COLOR_BUFFER_BIT | gl.DEPTH_BUFFER_BIT | gl.STENCIL_BUFFER_BIT);

  const drawEntity = (entity) => {
    if (entity.mesh._1 === 0) return;
    let progid;
    let program;
    if (entity.vert.id && entity.frag.id) {
      progid = entity.vert.id + "#" + entity.frag.id;
      program = cache.programs[progid];
    }
    if (!program) {
      let vshader;
      if (entity.vert.id) vshader = cache.shaders[entity.vert.id];
      else entity.vert.id = $$webglGuid.next++;
      if (!vshader) {
        vshader = $$webglCompile(gl, entity.vert.src, gl.VERTEX_SHADER);
        cache.shaders[entity.vert.id] = vshader;
      }
      let fshader;
      if (entity.frag.id) fshader = cache.shaders[entity.frag.id];
      else entity.frag.id = $$webglGuid.next++;
      if (!fshader) {
        fshader = $$webglCompile(gl, entity.frag.src, gl.FRAGMENT_SHADER);
        cache.shaders[entity.frag.id] = fshader;
      }
      const glProgram = $$webglLink(gl, vshader, fshader);
      program = {
        glProgram,
        attributes: Object.assign({}, entity.vert.attributes, entity.frag.attributes),
        currentUniforms: {},
        activeAttributes: [],
        activeAttributeLocations: [],
      };
      program.uniformSetters = $$webglUniformSetters(
        gl,
        model,
        program,
        Object.assign({}, entity.vert.uniforms, entity.frag.uniforms),
      );
      const active = gl.getProgramParameter(glProgram, gl.ACTIVE_ATTRIBUTES);
      for (let i = 0; i < active; i++) {
        const attribute = gl.getActiveAttrib(glProgram, i);
        program.activeAttributes.push(attribute);
        program.activeAttributeLocations.push(gl.getAttribLocation(glProgram, attribute.name));
      }
      progid = entity.vert.id + "#" + entity.frag.id;
      cache.programs[progid] = program;
    }
    if (cache.lastProgId !== progid) {
      gl.useProgram(program.glProgram);
      cache.lastProgId = progid;
    }
    for (const name of Object.keys(entity.uniforms)) {
      const set = program.uniformSetters[name];
      if (set) set(entity.uniforms[name]);
    }
    let buffer = cache.buffers.get(entity.mesh);
    if (!buffer) {
      buffer = $$webglBindSetup(gl, entity.mesh);
      cache.buffers.set(entity.mesh, buffer);
    }
    for (let i = 0; i < program.activeAttributes.length; i++) {
      const attribute = program.activeAttributes[i];
      const location = program.activeAttributeLocations[i];
      if (buffer.buffers[attribute.name] === undefined) {
        buffer.buffers[attribute.name] = $$webglBindAttribute(
          gl,
          attribute,
          entity.mesh,
          program.attributes,
        );
      }
      gl.bindBuffer(gl.ARRAY_BUFFER, buffer.buffers[attribute.name]);
      const info = $$webglAttributeInfo(gl, attribute.type);
      if (info.arraySize === 1) {
        gl.enableVertexAttribArray(location);
        gl.vertexAttribPointer(location, info.size, info.baseType, false, 0, 0);
      } else {
        const offset = info.size * 4;
        const stride = offset * info.arraySize;
        for (let m = 0; m < info.arraySize; m++) {
          gl.enableVertexAttribArray(location + m);
          gl.vertexAttribPointer(location + m, info.size, info.baseType, false, stride, offset * m);
        }
      }
    }
    cache.toggle = !cache.toggle;
    $$webglEach((setting) => $$webglApply2(model.enableSetting, cache, setting), entity.settings);
    for (let i = 0; i < $$webglSettings.length; i++) {
      const setting = cache[$$webglSettings[i]];
      if (setting.toggle !== cache.toggle && setting.enabled) {
        $$webglDisable[i](cache);
        setting.enabled = false;
        setting.toggle = cache.toggle;
      }
    }
    if (buffer.indexBuffer) {
      gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER, buffer.indexBuffer);
      gl.drawElements(entity.mesh._0.mode, buffer.numIndices, gl.UNSIGNED_INT, 0);
    } else {
      gl.drawArrays(entity.mesh._0.mode, 0, buffer.numIndices);
    }
  };

  $$webglEach(drawEntity, model.entities);
};

const $$WebGL$enableAlpha = (options, option) => {
  options.contextAttributes.alpha = true;
  options.contextAttributes.premultipliedAlpha = option._0;
};

const $$WebGL$enableDepth = (options, option) => {
  options.contextAttributes.depth = true;
  options.sceneSettings.push((gl) => gl.clearDepth(option._0));
};

const $$WebGL$enableStencil = (options, option) => {
  options.contextAttributes.stencil = true;
  options.sceneSettings.push((gl) => gl.clearStencil(option._0));
};

const $$WebGL$enableAntialias = (options, option) => {
  options.contextAttributes.antialias = true;
};

const $$WebGL$enableClearColor = (options, option) => {
  options.sceneSettings.push((gl) => gl.clearColor(option._0, option._1, option._2, option._3));
};

const $$WebGL$enablePreserveDrawingBuffer = (options, option) => {
  options.contextAttributes.preserveDrawingBuffer = true;
};

const $$webglRender = (model) => {
  const options = {
    contextAttributes: {
      alpha: false,
      depth: false,
      stencil: false,
      antialias: false,
      premultipliedAlpha: false,
      preserveDrawingBuffer: false,
    },
    sceneSettings: [],
  };
  $$webglEach((option) => $$webglApply2(model.enableOption, options, option), model.options);
  let canvas = document.createElement("canvas");
  const gl =
    canvas.getContext &&
    (canvas.getContext("webgl", options.contextAttributes) ||
      canvas.getContext("experimental-webgl", options.contextAttributes));
  if (gl && typeof WeakMap !== "undefined") {
    for (const sceneSetting of options.sceneSettings) sceneSetting(gl);
    gl.getExtension("OES_standard_derivatives");
    gl.getExtension("OES_element_index_uint");
    const cache = model.cache;
    cache.gl = gl;
    cache.toggle = false;
    for (const name of $$webglSettings) cache[name] = { enabled: false, toggle: false };
    cache.shaders = [];
    cache.programs = {};
    cache.lastProgId = null;
    cache.buffers = new WeakMap();
    cache.textures = new WeakMap();
    cache.STENCIL_WRITEMASK = gl.getParameter(gl.STENCIL_WRITEMASK);
    $$webglFrame(() => $$webglDraw(model));
  } else {
    canvas = document.createElement("div");
    canvas.innerHTML = '<a href="https://get.webgl.org/">Enable WebGL</a> to see this content!';
  }
  return canvas;
};

const $$webglDiff = (before, after) => {
  after.cache = before.cache;
  $$webglDraw(after);
};

const $$WebGL$toHtml = (enableOption, enableSetting, options, attributes, entities) => {
  const facts = [];
  for (let rest = attributes; rest !== 0; rest = rest.tl) facts.push(rest.hd);
  return {
    TAG: "custom",
    attributes: facts,
    model: { entities, cache: {}, options, enableOption, enableSetting },
    render: $$webglRender,
    diff: $$webglDiff,
  };
};

const $$Texture$load = (magnify, minify, horizontalWrap, verticalWrap, flipY, url) => async () =>
  new Promise((resolve, reject) => {
    const isMipmap = minify !== 9728 && minify !== 9729;
    const img = new Image();
    const createTexture = (gl) => {
      const texture = gl.createTexture();
      gl.bindTexture(gl.TEXTURE_2D, texture);
      gl.pixelStorei(gl.UNPACK_FLIP_Y_WEBGL, flipY);
      gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGBA, gl.RGBA, gl.UNSIGNED_BYTE, img);
      gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MAG_FILTER, magnify);
      gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MIN_FILTER, minify);
      gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_S, horizontalWrap);
      gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_T, verticalWrap);
      if (isMipmap) gl.generateMipmap(gl.TEXTURE_2D);
      gl.bindTexture(gl.TEXTURE_2D, null);
      return texture;
    };
    img.onload = () => {
      const width = img.width;
      const height = img.height;
      const widthPowerOfTwo = (width & (width - 1)) === 0;
      const heightPowerOfTwo = (height & (height - 1)) === 0;
      const isSizeValid =
        (widthPowerOfTwo && heightPowerOfTwo) ||
        (!isMipmap && horizontalWrap === 33071 && verticalWrap === 33071);
      if (isSizeValid) resolve({ createTexture, width, height });
      else reject({ _0: width, _1: height });
    };
    img.onerror = () => reject("LoadError");
    if (url.slice(0, 5) !== "data:") img.crossOrigin = "Anonymous";
    img.src = url;
  });

const $$Texture$size = (texture) => [texture.width, texture.height];

export {
  $$WebGL$entity,
  $$WebGL$enableBlend,
  $$WebGL$enableDepthTest,
  $$WebGL$enableStencilTest,
  $$WebGL$enableScissor,
  $$WebGL$enableColorMask,
  $$WebGL$enableCullFace,
  $$WebGL$enablePolygonOffset,
  $$WebGL$enableSampleCoverage,
  $$WebGL$enableSampleAlphaToCoverage,
  $$WebGL$enableAlpha,
  $$WebGL$enableDepth,
  $$WebGL$enableStencil,
  $$WebGL$enableAntialias,
  $$WebGL$enableClearColor,
  $$WebGL$enablePreserveDrawingBuffer,
  $$WebGL$toHtml,
  $$Texture$load,
  $$Texture$size,
};
