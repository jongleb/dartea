type home = Browser | Bytes | Json | Parser | Regex | JsArray | Linear | WebGL
[@@deriving enumerate]

module Kernel_module = struct
  type t =
    | Browser
    | Bytes
    | File
    | Http
    | JsArray
    | Json
    | MJS
    | Parser
    | Port
    | Random
    | Regex
    | Task
    | Texture
    | Time
    | Url
    | VirtualDom
    | WebGL
  [@@deriving to_string]
end

let table =
  [
    (Browser, Kernel_module.VirtualDom, "node", 3);
    (Browser, Kernel_module.VirtualDom, "keyedNode", 3);
    (Browser, Kernel_module.VirtualDom, "nodeNS", 4);
    (Browser, Kernel_module.VirtualDom, "keyedNodeNS", 4);
    (Browser, Kernel_module.VirtualDom, "attributeNS", 3);
    (Browser, Kernel_module.VirtualDom, "text", 1);
    (Browser, Kernel_module.VirtualDom, "attribute", 2);
    (Browser, Kernel_module.VirtualDom, "property", 2);
    (Browser, Kernel_module.VirtualDom, "style", 2);
    (Browser, Kernel_module.VirtualDom, "on", 2);
    (Browser, Kernel_module.VirtualDom, "lazy", 2);
    (Browser, Kernel_module.VirtualDom, "split", 3);
    (Browser, Kernel_module.VirtualDom, "lazy2", 3);
    (Browser, Kernel_module.VirtualDom, "lazy3", 4);
    (Browser, Kernel_module.VirtualDom, "lazy4", 5);
    (Browser, Kernel_module.VirtualDom, "lazy5", 6);
    (Browser, Kernel_module.VirtualDom, "lazy6", 7);
    (Browser, Kernel_module.VirtualDom, "lazy7", 8);
    (Browser, Kernel_module.VirtualDom, "lazy8", 9);
    (Browser, Kernel_module.VirtualDom, "map", 2);
    (Browser, Kernel_module.VirtualDom, "mapAttribute", 2);
    (Browser, Kernel_module.VirtualDom, "noJavaScriptUri", 1);
    (Browser, Kernel_module.Browser, "sandbox", 1);
    (Browser, Kernel_module.Browser, "document", 1);
    (Browser, Kernel_module.Browser, "element", 1);
    (Browser, Kernel_module.Browser, "application", 2);
    (Browser, Kernel_module.Browser, "pushUrl", 2);
    (Browser, Kernel_module.Browser, "replaceUrl", 2);
    (Browser, Kernel_module.Browser, "go", 2);
    (Browser, Kernel_module.Browser, "load", 1);
    (Browser, Kernel_module.Browser, "reload", 1);
    (Browser, Kernel_module.Browser, "on", 3);
    (Browser, Kernel_module.Browser, "onAnimationFrame", 1);
    (Browser, Kernel_module.Browser, "onAnimationFrameDelta", 1);
    (Browser, Kernel_module.File, "fromValue", 1);
    (Browser, Kernel_module.File, "name", 1);
    (Browser, Kernel_module.File, "mime", 1);
    (Browser, Kernel_module.File, "size", 1);
    (Browser, Kernel_module.File, "lastModified", 1);
    (Browser, Kernel_module.File, "download", 3);
    (Browser, Kernel_module.File, "downloadUrl", 1);
    (Browser, Kernel_module.File, "makeBytesSafeForInternetExplorer", 1);
    (Browser, Kernel_module.File, "uploadOne", 1);
    (Browser, Kernel_module.File, "uploadOneOrMore", 1);
    (Browser, Kernel_module.File, "toString", 1);
    (Browser, Kernel_module.File, "toBytes", 1);
    (Browser, Kernel_module.File, "toUrl", 1);
    (Browser, Kernel_module.Url, "percentEncode", 1);
    (Browser, Kernel_module.Url, "percentDecode", 1);
    (Browser, Kernel_module.Http, "emptyBody", 0);
    (Browser, Kernel_module.Http, "pair", 2);
    (Browser, Kernel_module.Http, "toFormData", 1);
    (Browser, Kernel_module.Http, "expect", 1);
    (Browser, Kernel_module.Http, "request", 1);
    (Browser, Kernel_module.Http, "cancel", 1);
    (Browser, Kernel_module.Http, "track", 2);
    (Browser, Kernel_module.Http, "toTask", 1);
    (Browser, Kernel_module.Random, "generate", 2);
    (Browser, Kernel_module.Task, "succeed", 1);
    (Browser, Kernel_module.Task, "fail", 1);
    (Browser, Kernel_module.Task, "andThen", 2);
    (Browser, Kernel_module.Task, "onError", 2);
    (Browser, Kernel_module.Task, "perform", 2);
    (Browser, Kernel_module.Task, "attempt", 2);
    (Browser, Kernel_module.Browser, "withWindow", 1);
    (Browser, Kernel_module.Browser, "call", 2);
    (Browser, Kernel_module.Browser, "getViewport", 0);
    (Browser, Kernel_module.Browser, "setViewport", 2);
    (Browser, Kernel_module.Browser, "getViewportOf", 1);
    (Browser, Kernel_module.Browser, "setViewportOf", 3);
    (Browser, Kernel_module.Browser, "getElement", 1);
    (Browser, Kernel_module.Time, "every", 2);
    (Browser, Kernel_module.Time, "now", 0);
    (Browser, Kernel_module.Time, "offset", 0);
    (Browser, Kernel_module.Time, "getZoneName", 2);
    (Browser, Kernel_module.Port, Data.Name.base (Data.Kernel.port_name Outgoing), 2);
    (Browser, Kernel_module.Port, Data.Name.base (Data.Kernel.port_name Incoming), 2);
    (Json, Kernel_module.Json, "isString", 1);
    (Json, Kernel_module.Json, "isBool", 1);
    (Json, Kernel_module.Json, "isNumber", 1);
    (Json, Kernel_module.Json, "isInt", 1);
    (Json, Kernel_module.Json, "isNull", 1);
    (Json, Kernel_module.Json, "isArray", 1);
    (Json, Kernel_module.Json, "isObject", 1);
    (Json, Kernel_module.Json, "hasField", 2);
    (Json, Kernel_module.Json, "unsafeField", 2);
    (Json, Kernel_module.Json, "length", 1);
    (Json, Kernel_module.Json, "unsafeIndex", 2);
    (Json, Kernel_module.Json, "keys", 1);
    (Json, Kernel_module.Json, "identity", 1);
    (Json, Kernel_module.Json, "stringify", 2);
    (Json, Kernel_module.Json, "isValid", 1);
    (Json, Kernel_module.Json, "unsafeParse", 1);
    (Json, Kernel_module.Json, "problem", 1);
    (Json, Kernel_module.Json, "array", 1);
    (Json, Kernel_module.Json, "record", 1);
    (Parser, Kernel_module.Parser, "isSubString", 5);
    (Parser, Kernel_module.Parser, "isSubChar", 3);
    (Parser, Kernel_module.Parser, "isAsciiCode", 3);
    (Parser, Kernel_module.Parser, "chompBase10", 2);
    (Parser, Kernel_module.Parser, "consumeBase", 3);
    (Parser, Kernel_module.Parser, "consumeBase16", 2);
    (Parser, Kernel_module.Parser, "findSubString", 5);
    (JsArray, Kernel_module.JsArray, "empty", 0);
    (JsArray, Kernel_module.JsArray, "singleton", 1);
    (JsArray, Kernel_module.JsArray, "length", 1);
    (JsArray, Kernel_module.JsArray, "initialize", 3);
    (JsArray, Kernel_module.JsArray, "initializeFromList", 2);
    (JsArray, Kernel_module.JsArray, "unsafeGet", 2);
    (JsArray, Kernel_module.JsArray, "unsafeSet", 3);
    (JsArray, Kernel_module.JsArray, "push", 2);
    (JsArray, Kernel_module.JsArray, "foldl", 3);
    (JsArray, Kernel_module.JsArray, "foldr", 3);
    (JsArray, Kernel_module.JsArray, "map", 2);
    (JsArray, Kernel_module.JsArray, "indexedMap", 3);
    (JsArray, Kernel_module.JsArray, "slice", 3);
    (JsArray, Kernel_module.JsArray, "appendN", 3);
    (Bytes, Kernel_module.Bytes, "width", 1);
    (Bytes, Kernel_module.Bytes, "getHostEndianness", 2);
    (Bytes, Kernel_module.Bytes, "encode", 2);
    (Bytes, Kernel_module.Bytes, "write_i8", 3);
    (Bytes, Kernel_module.Bytes, "write_i16", 4);
    (Bytes, Kernel_module.Bytes, "write_i32", 4);
    (Bytes, Kernel_module.Bytes, "write_u8", 3);
    (Bytes, Kernel_module.Bytes, "write_u16", 4);
    (Bytes, Kernel_module.Bytes, "write_u32", 4);
    (Bytes, Kernel_module.Bytes, "write_f32", 4);
    (Bytes, Kernel_module.Bytes, "write_f64", 4);
    (Bytes, Kernel_module.Bytes, "write_bytes", 3);
    (Bytes, Kernel_module.Bytes, "getStringWidth", 1);
    (Bytes, Kernel_module.Bytes, "write_string", 3);
    (Bytes, Kernel_module.Bytes, "decode", 2);
    (Bytes, Kernel_module.Bytes, "read_i8", 2);
    (Bytes, Kernel_module.Bytes, "read_i16", 3);
    (Bytes, Kernel_module.Bytes, "read_i32", 3);
    (Bytes, Kernel_module.Bytes, "read_u8", 2);
    (Bytes, Kernel_module.Bytes, "read_u16", 3);
    (Bytes, Kernel_module.Bytes, "read_u32", 3);
    (Bytes, Kernel_module.Bytes, "read_f32", 3);
    (Bytes, Kernel_module.Bytes, "read_f64", 3);
    (Bytes, Kernel_module.Bytes, "read_bytes", 3);
    (Bytes, Kernel_module.Bytes, "read_string", 3);
    (Bytes, Kernel_module.Bytes, "decodeFailure", 2);
    (Regex, Kernel_module.Regex, "never", 0);
    (Regex, Kernel_module.Regex, "infinity", 0);
    (Regex, Kernel_module.Regex, "fromStringWith", 2);
    (Regex, Kernel_module.Regex, "contains", 2);
    (Regex, Kernel_module.Regex, "findAtMost", 3);
    (Regex, Kernel_module.Regex, "replaceAtMost", 4);
    (Regex, Kernel_module.Regex, "splitAtMost", 3);
    (Linear, Kernel_module.MJS, "v2", 2);
    (Linear, Kernel_module.MJS, "v2getX", 1);
    (Linear, Kernel_module.MJS, "v2getY", 1);
    (Linear, Kernel_module.MJS, "v2setX", 2);
    (Linear, Kernel_module.MJS, "v2setY", 2);
    (Linear, Kernel_module.MJS, "v2toRecord", 1);
    (Linear, Kernel_module.MJS, "v2fromRecord", 1);
    (Linear, Kernel_module.MJS, "v2add", 2);
    (Linear, Kernel_module.MJS, "v2sub", 2);
    (Linear, Kernel_module.MJS, "v2negate", 1);
    (Linear, Kernel_module.MJS, "v2direction", 2);
    (Linear, Kernel_module.MJS, "v2length", 1);
    (Linear, Kernel_module.MJS, "v2lengthSquared", 1);
    (Linear, Kernel_module.MJS, "v2distance", 2);
    (Linear, Kernel_module.MJS, "v2distanceSquared", 2);
    (Linear, Kernel_module.MJS, "v2normalize", 1);
    (Linear, Kernel_module.MJS, "v2scale", 2);
    (Linear, Kernel_module.MJS, "v2dot", 2);
    (Linear, Kernel_module.MJS, "v3", 3);
    (Linear, Kernel_module.MJS, "v3getX", 1);
    (Linear, Kernel_module.MJS, "v3getY", 1);
    (Linear, Kernel_module.MJS, "v3getZ", 1);
    (Linear, Kernel_module.MJS, "v3setX", 2);
    (Linear, Kernel_module.MJS, "v3setY", 2);
    (Linear, Kernel_module.MJS, "v3setZ", 2);
    (Linear, Kernel_module.MJS, "v3toRecord", 1);
    (Linear, Kernel_module.MJS, "v3fromRecord", 1);
    (Linear, Kernel_module.MJS, "v3add", 2);
    (Linear, Kernel_module.MJS, "v3sub", 2);
    (Linear, Kernel_module.MJS, "v3negate", 1);
    (Linear, Kernel_module.MJS, "v3direction", 2);
    (Linear, Kernel_module.MJS, "v3length", 1);
    (Linear, Kernel_module.MJS, "v3lengthSquared", 1);
    (Linear, Kernel_module.MJS, "v3distance", 2);
    (Linear, Kernel_module.MJS, "v3distanceSquared", 2);
    (Linear, Kernel_module.MJS, "v3normalize", 1);
    (Linear, Kernel_module.MJS, "v3scale", 2);
    (Linear, Kernel_module.MJS, "v3dot", 2);
    (Linear, Kernel_module.MJS, "v3cross", 2);
    (Linear, Kernel_module.MJS, "v3mul4x4", 2);
    (Linear, Kernel_module.MJS, "v4", 4);
    (Linear, Kernel_module.MJS, "v4getX", 1);
    (Linear, Kernel_module.MJS, "v4getY", 1);
    (Linear, Kernel_module.MJS, "v4getZ", 1);
    (Linear, Kernel_module.MJS, "v4getW", 1);
    (Linear, Kernel_module.MJS, "v4setX", 2);
    (Linear, Kernel_module.MJS, "v4setY", 2);
    (Linear, Kernel_module.MJS, "v4setZ", 2);
    (Linear, Kernel_module.MJS, "v4setW", 2);
    (Linear, Kernel_module.MJS, "v4toRecord", 1);
    (Linear, Kernel_module.MJS, "v4fromRecord", 1);
    (Linear, Kernel_module.MJS, "v4add", 2);
    (Linear, Kernel_module.MJS, "v4sub", 2);
    (Linear, Kernel_module.MJS, "v4negate", 1);
    (Linear, Kernel_module.MJS, "v4direction", 2);
    (Linear, Kernel_module.MJS, "v4length", 1);
    (Linear, Kernel_module.MJS, "v4lengthSquared", 1);
    (Linear, Kernel_module.MJS, "v4distance", 2);
    (Linear, Kernel_module.MJS, "v4distanceSquared", 2);
    (Linear, Kernel_module.MJS, "v4normalize", 1);
    (Linear, Kernel_module.MJS, "v4scale", 2);
    (Linear, Kernel_module.MJS, "v4dot", 2);
    (Linear, Kernel_module.MJS, "m4x4identity", 0);
    (Linear, Kernel_module.MJS, "m4x4fromRecord", 1);
    (Linear, Kernel_module.MJS, "m4x4toRecord", 1);
    (Linear, Kernel_module.MJS, "m4x4inverse", 1);
    (Linear, Kernel_module.MJS, "m4x4inverseOrthonormal", 1);
    (Linear, Kernel_module.MJS, "m4x4makeFrustum", 6);
    (Linear, Kernel_module.MJS, "m4x4makePerspective", 4);
    (Linear, Kernel_module.MJS, "m4x4makeOrtho", 6);
    (Linear, Kernel_module.MJS, "m4x4makeOrtho2D", 4);
    (Linear, Kernel_module.MJS, "m4x4mul", 2);
    (Linear, Kernel_module.MJS, "m4x4mulAffine", 2);
    (Linear, Kernel_module.MJS, "m4x4makeRotate", 2);
    (Linear, Kernel_module.MJS, "m4x4rotate", 3);
    (Linear, Kernel_module.MJS, "m4x4makeScale3", 3);
    (Linear, Kernel_module.MJS, "m4x4makeScale", 1);
    (Linear, Kernel_module.MJS, "m4x4scale3", 4);
    (Linear, Kernel_module.MJS, "m4x4scale", 2);
    (Linear, Kernel_module.MJS, "m4x4makeTranslate3", 3);
    (Linear, Kernel_module.MJS, "m4x4makeTranslate", 1);
    (Linear, Kernel_module.MJS, "m4x4translate3", 4);
    (Linear, Kernel_module.MJS, "m4x4translate", 2);
    (Linear, Kernel_module.MJS, "m4x4makeLookAt", 3);
    (Linear, Kernel_module.MJS, "m4x4transpose", 1);
    (Linear, Kernel_module.MJS, "m4x4makeBasis", 3);
    (WebGL, Kernel_module.WebGL, "entity", 5);
    (WebGL, Kernel_module.WebGL, "enableBlend", 2);
    (WebGL, Kernel_module.WebGL, "enableDepthTest", 2);
    (WebGL, Kernel_module.WebGL, "enableStencilTest", 2);
    (WebGL, Kernel_module.WebGL, "enableScissor", 2);
    (WebGL, Kernel_module.WebGL, "enableColorMask", 2);
    (WebGL, Kernel_module.WebGL, "enableCullFace", 2);
    (WebGL, Kernel_module.WebGL, "enablePolygonOffset", 2);
    (WebGL, Kernel_module.WebGL, "enableSampleCoverage", 2);
    (WebGL, Kernel_module.WebGL, "enableSampleAlphaToCoverage", 1);
    (WebGL, Kernel_module.WebGL, "enableAlpha", 2);
    (WebGL, Kernel_module.WebGL, "enableDepth", 2);
    (WebGL, Kernel_module.WebGL, "enableStencil", 2);
    (WebGL, Kernel_module.WebGL, "enableAntialias", 2);
    (WebGL, Kernel_module.WebGL, "enableClearColor", 2);
    (WebGL, Kernel_module.WebGL, "enablePreserveDrawingBuffer", 2);
    (WebGL, Kernel_module.WebGL, "toHtml", 5);
    (WebGL, Kernel_module.Texture, "load", 6);
    (WebGL, Kernel_module.Texture, "size", 1);
  ]

let found (name : Data.Name.t) =
  match name with
  | Data.Name.Local _ -> None
  | Data.Name.Global { module_name; exported_name } ->
      List.find_opt
        (fun (_, module_, exported, _) ->
          String.equal (Kernel_module.to_string module_) module_name
          && String.equal exported exported_name)
        table

let arity name = Option.map (fun (_, _, _, arity) -> arity) (found name)

let module_of home =
  match home with
  | Browser -> (Runtime.browser_module_name, Runtime.browser_source)
  | Json -> (Runtime.json_module_name, Runtime.json_source)
  | Parser -> (Runtime.parser_module_name, Runtime.parser_source)
  | Regex -> (Runtime.regex_module_name, Runtime.regex_source)
  | JsArray -> (Runtime.array_module_name, Runtime.array_source)
  | Bytes -> (Runtime.bytes_module_name, Runtime.bytes_source)
  | Linear -> (Runtime.linear_module_name, Runtime.linear_source)
  | WebGL -> (Runtime.webgl_module_name, Runtime.webgl_source)

let homes used =
  List.filter
    (fun home ->
      List.exists
        (fun name ->
          match found name with
          | Some (living, _, _, _) -> living = home
          | None -> false)
        used)
    all_of_home

let runtimes used = List.map module_of (homes used)
let module_names = List.map (fun home -> fst (module_of home)) all_of_home

let runtime_name (name : Data.Name.t) =
  match name with
  | Data.Name.Local local -> "$$" ^ local
  | Data.Name.Global { module_name; exported_name } ->
      "$$" ^ module_name ^ "$" ^ exported_name

let reference name =
  let home =
    match found name with
    | Some (living, _, _, _) -> living
    | None -> Browser
  in
  Ast.Member
    {
      object_ = Ast.Identifier (fst (module_of home));
      property = Ast.Identifier (runtime_name name);
      computed = false;
    }
