module Kernel_module = struct
  module Written = struct
    type t =
      | Browser [@rename "Browser"]
      | Bytes [@rename "Bytes"]
      | File [@rename "File"]
      | Http [@rename "Http"]
      | JsArray [@rename "JsArray"]
      | Json [@rename "Json"]
      | MJS [@rename "MJS"]
      | Markdown [@rename "Markdown"]
      | Parser [@rename "Parser"]
      | Port [@rename "Port"]
      | Process [@rename "Process"]
      | Random [@rename "Random"]
      | Regex [@rename "Regex"]
      | Task [@rename "Task"]
      | Texture [@rename "Texture"]
      | Time [@rename "Time"]
      | Url [@rename "Url"]
      | VirtualDom [@rename "VirtualDom"]
      | WebGL [@rename "WebGL"]
    [@@deriving enumerate, equal, to_string]
  end

  include Written
  include Data.Spelling.Make (Written)

  let home : t -> Runtime.File.t = function
    | Browser | File | Http | Port | Process | Random | Task | Time | Url | VirtualDom -> Browser
    | Bytes -> Bytes
    | JsArray -> Array
    | Json -> Json
    | MJS -> Linear
    | Markdown -> Markdown
    | Parser -> Parser
    | Regex -> Regex
    | Texture | WebGL -> Webgl
end

type constant =
  | Http_empty_body [@rename "Http.emptyBody"]
  | Browser_get_viewport [@rename "Browser.getViewport"]
  | Time_now [@rename "Time.now"]
  | Time_offset [@rename "Time.offset"]
  | Array_empty [@rename "JsArray.empty"]
  | Regex_never [@rename "Regex.never"]
  | Regex_infinity [@rename "Regex.infinity"]
  | Linear_m4x4identity [@rename "MJS.m4x4identity"]
[@@deriving enumerate, to_string]

type unary =
  | Dom_text [@rename "VirtualDom.text"]
  | Dom_no_script [@rename "VirtualDom.noScript"]
  | Dom_no_on_or_form_action [@rename "VirtualDom.noOnOrFormAction"]
  | Dom_no_inner_html_or_form_action [@rename "VirtualDom.noInnerHtmlOrFormAction"]
  | Dom_no_java_script_uri [@rename "VirtualDom.noJavaScriptUri"]
  | Dom_no_java_script_or_html_uri [@rename "VirtualDom.noJavaScriptOrHtmlUri"]
  | Dom_no_java_script_or_html_json [@rename "VirtualDom.noJavaScriptOrHtmlJson"]
  | Browser_sandbox [@rename "Browser.sandbox"]
  | Browser_document [@rename "Browser.document"]
  | Browser_element [@rename "Browser.element"]
  | Browser_load [@rename "Browser.load"]
  | Browser_reload [@rename "Browser.reload"]
  | Browser_on_animation_frame [@rename "Browser.onAnimationFrame"]
  | Browser_on_animation_frame_delta [@rename "Browser.onAnimationFrameDelta"]
  | File_from_value [@rename "File.fromValue"]
  | File_name [@rename "File.name"]
  | File_mime [@rename "File.mime"]
  | File_size [@rename "File.size"]
  | File_last_modified [@rename "File.lastModified"]
  | File_download_url [@rename "File.downloadUrl"]
  | File_make_bytes_safe_for_internet_explorer [@rename "File.makeBytesSafeForInternetExplorer"]
  | File_upload_one [@rename "File.uploadOne"]
  | File_upload_one_or_more [@rename "File.uploadOneOrMore"]
  | File_to_string [@rename "File.toString"]
  | File_to_bytes [@rename "File.toBytes"]
  | File_to_url [@rename "File.toUrl"]
  | Url_percent_encode [@rename "Url.percentEncode"]
  | Url_percent_decode [@rename "Url.percentDecode"]
  | Http_to_form_data [@rename "Http.toFormData"]
  | Http_to_data_view [@rename "Http.toDataView"]
  | Http_request [@rename "Http.request"]
  | Http_cancel [@rename "Http.cancel"]
  | Http_to_task [@rename "Http.toTask"]
  | Process_spawn [@rename "Process.spawn"]
  | Process_sleep [@rename "Process.sleep"]
  | Process_kill [@rename "Process.kill"]
  | Task_succeed [@rename "Task.succeed"]
  | Task_fail [@rename "Task.fail"]
  | Browser_with_window [@rename "Browser.withWindow"]
  | Browser_get_viewport_of [@rename "Browser.getViewportOf"]
  | Browser_get_element [@rename "Browser.getElement"]
  | Json_is_string [@rename "Json.isString"]
  | Json_is_bool [@rename "Json.isBool"]
  | Json_is_number [@rename "Json.isNumber"]
  | Json_is_int [@rename "Json.isInt"]
  | Json_is_null [@rename "Json.isNull"]
  | Json_is_array [@rename "Json.isArray"]
  | Json_is_object [@rename "Json.isObject"]
  | Json_length [@rename "Json.length"]
  | Json_keys [@rename "Json.keys"]
  | Json_identity [@rename "Json.identity"]
  | Json_is_valid [@rename "Json.isValid"]
  | Json_unsafe_parse [@rename "Json.unsafeParse"]
  | Json_problem [@rename "Json.problem"]
  | Json_array [@rename "Json.array"]
  | Json_record [@rename "Json.record"]
  | Array_singleton [@rename "JsArray.singleton"]
  | Array_length [@rename "JsArray.length"]
  | Bytes_width [@rename "Bytes.width"]
  | Bytes_get_string_width [@rename "Bytes.getStringWidth"]
  | Linear_v2get_x [@rename "MJS.v2getX"]
  | Linear_v2get_y [@rename "MJS.v2getY"]
  | Linear_v2to_record [@rename "MJS.v2toRecord"]
  | Linear_v2from_record [@rename "MJS.v2fromRecord"]
  | Linear_v2negate [@rename "MJS.v2negate"]
  | Linear_v2length [@rename "MJS.v2length"]
  | Linear_v2length_squared [@rename "MJS.v2lengthSquared"]
  | Linear_v2normalize [@rename "MJS.v2normalize"]
  | Linear_v3get_x [@rename "MJS.v3getX"]
  | Linear_v3get_y [@rename "MJS.v3getY"]
  | Linear_v3get_z [@rename "MJS.v3getZ"]
  | Linear_v3to_record [@rename "MJS.v3toRecord"]
  | Linear_v3from_record [@rename "MJS.v3fromRecord"]
  | Linear_v3negate [@rename "MJS.v3negate"]
  | Linear_v3length [@rename "MJS.v3length"]
  | Linear_v3length_squared [@rename "MJS.v3lengthSquared"]
  | Linear_v3normalize [@rename "MJS.v3normalize"]
  | Linear_v4get_x [@rename "MJS.v4getX"]
  | Linear_v4get_y [@rename "MJS.v4getY"]
  | Linear_v4get_z [@rename "MJS.v4getZ"]
  | Linear_v4get_w [@rename "MJS.v4getW"]
  | Linear_v4to_record [@rename "MJS.v4toRecord"]
  | Linear_v4from_record [@rename "MJS.v4fromRecord"]
  | Linear_v4negate [@rename "MJS.v4negate"]
  | Linear_v4length [@rename "MJS.v4length"]
  | Linear_v4length_squared [@rename "MJS.v4lengthSquared"]
  | Linear_v4normalize [@rename "MJS.v4normalize"]
  | Linear_m4x4from_record [@rename "MJS.m4x4fromRecord"]
  | Linear_m4x4to_record [@rename "MJS.m4x4toRecord"]
  | Linear_m4x4inverse [@rename "MJS.m4x4inverse"]
  | Linear_m4x4inverse_orthonormal [@rename "MJS.m4x4inverseOrthonormal"]
  | Linear_m4x4make_scale [@rename "MJS.m4x4makeScale"]
  | Linear_m4x4make_translate [@rename "MJS.m4x4makeTranslate"]
  | Linear_m4x4transpose [@rename "MJS.m4x4transpose"]
  | WebGL_enable_sample_alpha_to_coverage [@rename "WebGL.enableSampleAlphaToCoverage"]
  | Texture_size [@rename "Texture.size"]
[@@deriving enumerate, to_string]

type binary =
  | Dom_attribute [@rename "VirtualDom.attribute"]
  | Dom_property [@rename "VirtualDom.property"]
  | Dom_style [@rename "VirtualDom.style"]
  | Dom_on [@rename "VirtualDom.on"]
  | Dom_lazy [@rename "VirtualDom.lazy"]
  | Dom_map [@rename "VirtualDom.map"]
  | Dom_map_attribute [@rename "VirtualDom.mapAttribute"]
  | Browser_application [@rename "Browser.application"]
  | Browser_push_url [@rename "Browser.pushUrl"]
  | Browser_replace_url [@rename "Browser.replaceUrl"]
  | Browser_go [@rename "Browser.go"]
  | Http_pair [@rename "Http.pair"]
  | Http_bytes_to_blob [@rename "Http.bytesToBlob"]
  | Http_track [@rename "Http.track"]
  | Task_and_then [@rename "Task.andThen"]
  | Task_on_error [@rename "Task.onError"]
  | Task_perform [@rename "Task.perform"]
  | Task_attempt [@rename "Task.attempt"]
  | Browser_call [@rename "Browser.call"]
  | Browser_set_viewport [@rename "Browser.setViewport"]
  | Time_every [@rename "Time.every"]
  | Time_get_zone_name [@rename "Time.getZoneName"]
  | Json_has_field [@rename "Json.hasField"]
  | Json_unsafe_field [@rename "Json.unsafeField"]
  | Json_unsafe_index [@rename "Json.unsafeIndex"]
  | Json_stringify [@rename "Json.stringify"]
  | Parser_chomp_base10 [@rename "Parser.chompBase10"]
  | Parser_consume_base16 [@rename "Parser.consumeBase16"]
  | Array_initialize_from_list [@rename "JsArray.initializeFromList"]
  | Array_unsafe_get [@rename "JsArray.unsafeGet"]
  | Array_push [@rename "JsArray.push"]
  | Array_map [@rename "JsArray.map"]
  | Bytes_get_host_endianness [@rename "Bytes.getHostEndianness"]
  | Bytes_encode [@rename "Bytes.encode"]
  | Bytes_decode [@rename "Bytes.decode"]
  | Bytes_read_i8 [@rename "Bytes.read_i8"]
  | Bytes_read_u8 [@rename "Bytes.read_u8"]
  | Bytes_decode_failure [@rename "Bytes.decodeFailure"]
  | Regex_from_string_with [@rename "Regex.fromStringWith"]
  | Regex_contains [@rename "Regex.contains"]
  | Linear_v2 [@rename "MJS.v2"]
  | Linear_v2set_x [@rename "MJS.v2setX"]
  | Linear_v2set_y [@rename "MJS.v2setY"]
  | Linear_v2add [@rename "MJS.v2add"]
  | Linear_v2sub [@rename "MJS.v2sub"]
  | Linear_v2direction [@rename "MJS.v2direction"]
  | Linear_v2distance [@rename "MJS.v2distance"]
  | Linear_v2distance_squared [@rename "MJS.v2distanceSquared"]
  | Linear_v2scale [@rename "MJS.v2scale"]
  | Linear_v2dot [@rename "MJS.v2dot"]
  | Linear_v3set_x [@rename "MJS.v3setX"]
  | Linear_v3set_y [@rename "MJS.v3setY"]
  | Linear_v3set_z [@rename "MJS.v3setZ"]
  | Linear_v3add [@rename "MJS.v3add"]
  | Linear_v3sub [@rename "MJS.v3sub"]
  | Linear_v3direction [@rename "MJS.v3direction"]
  | Linear_v3distance [@rename "MJS.v3distance"]
  | Linear_v3distance_squared [@rename "MJS.v3distanceSquared"]
  | Linear_v3scale [@rename "MJS.v3scale"]
  | Linear_v3dot [@rename "MJS.v3dot"]
  | Linear_v3cross [@rename "MJS.v3cross"]
  | Linear_v3mul4x4 [@rename "MJS.v3mul4x4"]
  | Linear_v4set_x [@rename "MJS.v4setX"]
  | Linear_v4set_y [@rename "MJS.v4setY"]
  | Linear_v4set_z [@rename "MJS.v4setZ"]
  | Linear_v4set_w [@rename "MJS.v4setW"]
  | Linear_v4add [@rename "MJS.v4add"]
  | Linear_v4sub [@rename "MJS.v4sub"]
  | Linear_v4direction [@rename "MJS.v4direction"]
  | Linear_v4distance [@rename "MJS.v4distance"]
  | Linear_v4distance_squared [@rename "MJS.v4distanceSquared"]
  | Linear_v4scale [@rename "MJS.v4scale"]
  | Linear_v4dot [@rename "MJS.v4dot"]
  | Linear_m4x4mul [@rename "MJS.m4x4mul"]
  | Linear_m4x4mul_affine [@rename "MJS.m4x4mulAffine"]
  | Linear_m4x4make_rotate [@rename "MJS.m4x4makeRotate"]
  | Linear_m4x4scale [@rename "MJS.m4x4scale"]
  | Linear_m4x4translate [@rename "MJS.m4x4translate"]
  | WebGL_enable_blend [@rename "WebGL.enableBlend"]
  | WebGL_enable_depth_test [@rename "WebGL.enableDepthTest"]
  | WebGL_enable_stencil_test [@rename "WebGL.enableStencilTest"]
  | WebGL_enable_scissor [@rename "WebGL.enableScissor"]
  | WebGL_enable_color_mask [@rename "WebGL.enableColorMask"]
  | WebGL_enable_cull_face [@rename "WebGL.enableCullFace"]
  | WebGL_enable_polygon_offset [@rename "WebGL.enablePolygonOffset"]
  | WebGL_enable_sample_coverage [@rename "WebGL.enableSampleCoverage"]
  | WebGL_enable_alpha [@rename "WebGL.enableAlpha"]
  | WebGL_enable_depth [@rename "WebGL.enableDepth"]
  | WebGL_enable_stencil [@rename "WebGL.enableStencil"]
  | WebGL_enable_antialias [@rename "WebGL.enableAntialias"]
  | WebGL_enable_clear_color [@rename "WebGL.enableClearColor"]
  | WebGL_enable_preserve_drawing_buffer [@rename "WebGL.enablePreserveDrawingBuffer"]
[@@deriving enumerate, to_string]

type ternary =
  | Markdown_to_html [@rename "Markdown.toHtml"]
  | Http_expect [@rename "Http.expect"]
  | Random_generate [@rename "Random.generate"]
  | Dom_node [@rename "VirtualDom.node"]
  | Dom_keyed_node [@rename "VirtualDom.keyedNode"]
  | Dom_attribute_ns [@rename "VirtualDom.attributeNS"]
  | Dom_split [@rename "VirtualDom.split"]
  | Dom_lazy2 [@rename "VirtualDom.lazy2"]
  | Browser_on [@rename "Browser.on"]
  | File_download [@rename "File.download"]
  | Browser_set_viewport_of [@rename "Browser.setViewportOf"]
  | Parser_is_sub_char [@rename "Parser.isSubChar"]
  | Parser_is_ascii_code [@rename "Parser.isAsciiCode"]
  | Parser_consume_base [@rename "Parser.consumeBase"]
  | Array_initialize [@rename "JsArray.initialize"]
  | Array_unsafe_set [@rename "JsArray.unsafeSet"]
  | Array_foldl [@rename "JsArray.foldl"]
  | Array_foldr [@rename "JsArray.foldr"]
  | Array_indexed_map [@rename "JsArray.indexedMap"]
  | Array_slice [@rename "JsArray.slice"]
  | Array_append_n [@rename "JsArray.appendN"]
  | Bytes_write_i8 [@rename "Bytes.write_i8"]
  | Bytes_write_u8 [@rename "Bytes.write_u8"]
  | Bytes_write_bytes [@rename "Bytes.write_bytes"]
  | Bytes_write_string [@rename "Bytes.write_string"]
  | Bytes_read_i16 [@rename "Bytes.read_i16"]
  | Bytes_read_i32 [@rename "Bytes.read_i32"]
  | Bytes_read_u16 [@rename "Bytes.read_u16"]
  | Bytes_read_u32 [@rename "Bytes.read_u32"]
  | Bytes_read_f32 [@rename "Bytes.read_f32"]
  | Bytes_read_f64 [@rename "Bytes.read_f64"]
  | Bytes_read_bytes [@rename "Bytes.read_bytes"]
  | Bytes_read_string [@rename "Bytes.read_string"]
  | Regex_find_at_most [@rename "Regex.findAtMost"]
  | Regex_split_at_most [@rename "Regex.splitAtMost"]
  | Linear_v3 [@rename "MJS.v3"]
  | Linear_m4x4rotate [@rename "MJS.m4x4rotate"]
  | Linear_m4x4make_scale3 [@rename "MJS.m4x4makeScale3"]
  | Linear_m4x4make_translate3 [@rename "MJS.m4x4makeTranslate3"]
  | Linear_m4x4make_look_at [@rename "MJS.m4x4makeLookAt"]
  | Linear_m4x4make_basis [@rename "MJS.m4x4makeBasis"]
[@@deriving enumerate, to_string]

type quaternary =
  | Dom_node_ns [@rename "VirtualDom.nodeNS"]
  | Dom_keyed_node_ns [@rename "VirtualDom.keyedNodeNS"]
  | Dom_lazy3 [@rename "VirtualDom.lazy3"]
  | Bytes_write_i16 [@rename "Bytes.write_i16"]
  | Bytes_write_i32 [@rename "Bytes.write_i32"]
  | Bytes_write_u16 [@rename "Bytes.write_u16"]
  | Bytes_write_u32 [@rename "Bytes.write_u32"]
  | Bytes_write_f32 [@rename "Bytes.write_f32"]
  | Bytes_write_f64 [@rename "Bytes.write_f64"]
  | Regex_replace_at_most [@rename "Regex.replaceAtMost"]
  | Linear_v4 [@rename "MJS.v4"]
  | Linear_m4x4make_perspective [@rename "MJS.m4x4makePerspective"]
  | Linear_m4x4make_ortho2_d [@rename "MJS.m4x4makeOrtho2D"]
  | Linear_m4x4scale3 [@rename "MJS.m4x4scale3"]
  | Linear_m4x4translate3 [@rename "MJS.m4x4translate3"]
[@@deriving enumerate, to_string]

type quinary =
  | Dom_lazy4 [@rename "VirtualDom.lazy4"]
  | Parser_is_sub_string [@rename "Parser.isSubString"]
  | Parser_find_sub_string [@rename "Parser.findSubString"]
  | WebGL_entity [@rename "WebGL.entity"]
  | WebGL_to_html [@rename "WebGL.toHtml"]
[@@deriving enumerate, to_string]

type senary =
  | Dom_lazy5 [@rename "VirtualDom.lazy5"]
  | Linear_m4x4make_frustum [@rename "MJS.m4x4makeFrustum"]
  | Linear_m4x4make_ortho [@rename "MJS.m4x4makeOrtho"]
  | Texture_load [@rename "Texture.load"]
[@@deriving enumerate, to_string]

type septenary =
  | Dom_lazy6 [@rename "VirtualDom.lazy6"]
[@@deriving enumerate, to_string]

type octonary =
  | Dom_lazy7 [@rename "VirtualDom.lazy7"]
[@@deriving enumerate, to_string]

type nonary =
  | Dom_lazy8 [@rename "VirtualDom.lazy8"]
[@@deriving enumerate, to_string]

(** A function of the runtime, under the number of its arguments. *)
type t =
  | Constant of constant
  | Unary of unary
  | Binary of binary
  | Ternary of ternary
  | Quaternary of quaternary
  | Quinary of quinary
  | Senary of senary
  | Septenary of septenary
  | Octonary of octonary
  | Nonary of nonary
[@@deriving enumerate]

let name kernel =
  Data.Name.of_lexeme
    begin
      match kernel with
      | Constant constant -> string_of_constant constant
      | Unary unary -> string_of_unary unary
      | Binary binary -> string_of_binary binary
      | Ternary ternary -> string_of_ternary ternary
      | Quaternary quaternary -> string_of_quaternary quaternary
      | Quinary quinary -> string_of_quinary quinary
      | Senary senary -> string_of_senary senary
      | Septenary septenary -> string_of_septenary septenary
      | Octonary octonary -> string_of_octonary octonary
      | Nonary nonary -> string_of_nonary nonary
    end

let arity =
  let arity_of = function
    | Constant _ -> 0
    | Unary _ -> 1
    | Binary _ -> 2
    | Ternary _ -> 3
    | Quaternary _ -> 4
    | Quinary _ -> 5
    | Senary _ -> 6
    | Septenary _ -> 7
    | Octonary _ -> 8
    | Nonary _ -> 9
  in
  let known = Data.Name.Map.of_list (List.map (fun kernel -> (name kernel, arity_of kernel)) all) in
  fun name -> Data.Name.Map.find_opt name known

let home (name : Data.Name.t) =
  match name with
  | Local _ -> None
  | Global { module_name; _ } -> Option.map Kernel_module.home (Kernel_module.of_string module_name)

let homes = List.filter (fun file -> not (Runtime.File.equal file Runtime)) Runtime.File.all

let runtimes used =
  let living = List.filter_map home used in
  List.filter (fun file -> List.exists (Runtime.File.equal file) living) homes
  |> List.map (fun file -> (Runtime.File.to_string file, Runtime.File.source file))

let module_names = List.map Runtime.File.to_string homes

let runtime_name (name : Data.Name.t) =
  match name with
  | Data.Name.Local local -> "$$" ^ local
  | Data.Name.Global { module_name; exported_name } ->
      "$$" ^ module_name ^ "$" ^ exported_name

let reference name =
  Ast.member
    (Ast.Identifier (Runtime.File.to_string (Option.value (home name) ~default:Runtime.File.Browser)))
    (runtime_name name)
