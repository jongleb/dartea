module Written = struct
  type t =
    | Basics [@rename "Basics"]
    | Browser [@rename "Browser"]
    | Browser_dom [@rename "Browser.Dom"]
    | Browser_events [@rename "Browser.Events"]
    | Browser_navigation [@rename "Browser.Navigation"]
    | Char [@rename "Char"]
    | Dict [@rename "Dict"]
    | Html [@rename "Html"]
    | Html_attributes [@rename "Html.Attributes"]
    | Html_events [@rename "Html.Events"]
    | Html_keyed [@rename "Html.Keyed"]
    | Html_lazy [@rename "Html.Lazy"]
    | Html_split [@rename "Html.Split"]
    | Http [@rename "Http"]
    | Json_decode [@rename "Json.Decode"]
    | Json_encode [@rename "Json.Encode"]
    | List [@rename "List"]
    | Maybe [@rename "Maybe"]
    | Platform [@rename "Platform"]
    | Platform_cmd [@rename "Platform.Cmd"]
    | Platform_sub [@rename "Platform.Sub"]
    | Process [@rename "Process"]
    | Result [@rename "Result"]
    | String [@rename "String"]
    | Bytes [@rename "Bytes"]
    | Bytes_encode [@rename "Bytes.Encode"]
    | Bytes_decode [@rename "Bytes.Decode"]
    | File [@rename "File"]
    | File_download [@rename "File.Download"]
    | File_select [@rename "File.Select"]
    | Debug [@rename "Debug"]
    | Array [@rename "Array"]
    | Elm_jsarray [@rename "Elm.JsArray"]
    | Regex [@rename "Regex"]
    | Random [@rename "Random"]
    | Parser [@rename "Parser"]
    | Parser_advanced [@rename "Parser.Advanced"]
    | Set [@rename "Set"]
    | Bitwise [@rename "Bitwise"]
    | Svg [@rename "Svg"]
    | Svg_attributes [@rename "Svg.Attributes"]
    | Svg_events [@rename "Svg.Events"]
    | Svg_keyed [@rename "Svg.Keyed"]
    | Svg_lazy [@rename "Svg.Lazy"]
    | Task [@rename "Task"]
    | Time [@rename "Time"]
    | Tuple [@rename "Tuple"]
    | Url [@rename "Url"]
    | Url_builder [@rename "Url.Builder"]
    | Url_parser [@rename "Url.Parser"]
    | Url_parser_internal [@rename "Url.Parser.Internal"]
    | Url_parser_query [@rename "Url.Parser.Query"]
    | VirtualDom [@rename "VirtualDom"]
    | Math_vector2 [@rename "Math.Vector2"]
    | Math_vector3 [@rename "Math.Vector3"]
    | Math_vector4 [@rename "Math.Vector4"]
    | Math_matrix4 [@rename "Math.Matrix4"]
    | Webgl [@rename "WebGL"]
    | Webgl_internal [@rename "WebGL.Internal"]
    | Webgl_settings [@rename "WebGL.Settings"]
    | Webgl_settings_blend [@rename "WebGL.Settings.Blend"]
    | Webgl_settings_depthtest [@rename "WebGL.Settings.DepthTest"]
    | Webgl_settings_stenciltest [@rename "WebGL.Settings.StencilTest"]
    | Webgl_texture [@rename "WebGL.Texture"]
    | Markdown [@rename "Markdown"]
  [@@deriving enumerate, to_string]
end

include Written
include Data.Spelling.Make (Written)

let name = to_string

module Package = struct
  type t =
    | Core [@rename "elm/core"]
    | Json [@rename "elm/json"]
    | Html [@rename "elm/html"]
    | Browser [@rename "elm/browser"]
    | Time [@rename "elm/time"]
    | Virtual_dom [@rename "elm/virtual-dom"]
    | Url [@rename "elm/url"]
    | Http [@rename "elm/http"]
    | Svg [@rename "elm/svg"]
    | Parser [@rename "elm/parser"]
    | Random [@rename "elm/random"]
    | Regex [@rename "elm/regex"]
    | Bytes [@rename "elm/bytes"]
    | File [@rename "elm/file"]
    | Linear_algebra [@rename "elm-explorations/linear-algebra"]
    | Webgl [@rename "elm-explorations/webgl"]
    | Markdown [@rename "elm-explorations/markdown"]
  [@@deriving enumerate, to_string]
end

let packages = List.map Package.to_string Package.all

let derived_from source copyright =
  [
    "Contains material derived from " ^ Package.to_string source ^ ",";
    copyright ^ ", under the BSD 3-Clause License.";
    "dartea's LICENSE carries the full text.";
  ]

let derived module_ =
  match module_ with
  | Html_attributes -> derived_from Package.Html "Copyright (c) 2014-present Evan Czaplicki"
  | Browser | Browser_dom | Browser_events | Browser_navigation ->
      derived_from Package.Browser "Copyright 2017-present Evan Czaplicki"
  | Url | Url_builder | Url_parser | Url_parser_internal | Url_parser_query ->
      derived_from Package.Url "Copyright 2017-present Evan Czaplicki"
  | Http -> derived_from Package.Http "Copyright 2014-present Evan Czaplicki"
  | Bytes | Bytes_encode | Bytes_decode ->
      derived_from Package.Bytes "Copyright (c) 2018-present, Evan Czaplicki"
  | File | File_download | File_select ->
      derived_from Package.File "Copyright (c) 2018-present, Evan Czaplicki"
  | Time -> derived_from Package.Time "Copyright (c) 2018-present, Evan Czaplicki"
  | Regex -> derived_from Package.Regex "Copyright (c) 2017-present, Evan Czaplicki"
  | Math_vector2 | Math_vector3 | Math_vector4 | Math_matrix4 ->
      derived_from Package.Linear_algebra "Copyright (c) 2014, John P Mayer, Jr"
  | Webgl | Webgl_internal | Webgl_settings | Webgl_settings_blend | Webgl_settings_depthtest | Webgl_settings_stenciltest | Webgl_texture ->
      derived_from Package.Webgl "Copyright (c) 2014, John P Mayer, Jr"
  | Markdown -> derived_from Package.Markdown "Copyright (c) 2014, Evan Czaplicki"
  | Random -> derived_from Package.Random "Copyright (c) 2018-present, Evan Czaplicki"
  | Parser | Parser_advanced ->
      derived_from Package.Parser "Copyright (c) 2017-present, Evan Czaplicki"
  | Svg | Svg_attributes | Svg_events | Svg_keyed | Svg_lazy ->
      derived_from Package.Svg "Copyright (c) 2014-present, Evan Czaplicki"
  | Array | Basics | Bitwise | Char | Debug | Dict | Elm_jsarray | List | Maybe
  | Process | Result | Set | Tuple ->
      derived_from Package.Core "Copyright 2014-present Evan Czaplicki"
  | VirtualDom | Html | Html_events | Html_keyed | Html_lazy | Html_split
  | Json_decode | Json_encode | Platform | Platform_cmd | Platform_sub
  | String | Task ->
      []

let is_derived module_ = not (List.is_empty (derived module_))

let source = function
  | Basics -> Prelude_source.basics
  | Browser -> Prelude_source.browser
  | Browser_dom -> Prelude_source.browser_dom
  | Browser_events -> Prelude_source.browser_events
  | Browser_navigation -> Prelude_source.browser_navigation
  | Char -> Prelude_source.char
  | Dict -> Prelude_source.dict
  | Html -> Prelude_source.html
  | Html_attributes -> Prelude_source.html_attributes
  | Html_events -> Prelude_source.html_events
  | Html_keyed -> Prelude_source.html_keyed
  | Html_lazy -> Prelude_source.html_lazy
  | Html_split -> Prelude_source.html_split
  | Http -> Prelude_source.http
  | Json_decode -> Prelude_source.json_decode
  | Json_encode -> Prelude_source.json_encode
  | List -> Prelude_source.list
  | Maybe -> Prelude_source.maybe
  | Platform -> Prelude_source.platform
  | Platform_cmd -> Prelude_source.platform_cmd
  | Platform_sub -> Prelude_source.platform_sub
  | Result -> Prelude_source.result
  | String -> Prelude_source.string
  | Random -> Prelude_source.random
  | Bytes -> Prelude_source.bytes
  | Bytes_encode -> Prelude_source.bytes_encode
  | Bytes_decode -> Prelude_source.bytes_decode
  | File -> Prelude_source.file
  | File_download -> Prelude_source.file_download
  | File_select -> Prelude_source.file_select
  | Debug -> Prelude_source.debug
  | Array -> Prelude_source.array
  | Elm_jsarray -> Prelude_source.elm_jsarray
  | Regex -> Prelude_source.regex
  | Parser -> Prelude_source.parser
  | Parser_advanced -> Prelude_source.parser_advanced
  | Set -> Prelude_source.set
  | Bitwise -> Prelude_source.bitwise
  | Svg -> Prelude_source.svg
  | Svg_attributes -> Prelude_source.svg_attributes
  | Svg_events -> Prelude_source.svg_events
  | Svg_keyed -> Prelude_source.svg_keyed
  | Svg_lazy -> Prelude_source.svg_lazy
  | Task -> Prelude_source.task
  | Process -> Prelude_source.process
  | Time -> Prelude_source.time
  | Tuple -> Prelude_source.tuple
  | Url -> Prelude_source.url
  | Url_builder -> Prelude_source.url_builder
  | Url_parser -> Prelude_source.url_parser
  | Url_parser_internal -> Prelude_source.url_parser_internal
  | Url_parser_query -> Prelude_source.url_parser_query
  | VirtualDom -> Prelude_source.virtual_dom
  | Math_vector2 -> Prelude_source.math_vector2
  | Math_vector3 -> Prelude_source.math_vector3
  | Math_vector4 -> Prelude_source.math_vector4
  | Math_matrix4 -> Prelude_source.math_matrix4
  | Webgl -> Prelude_source.webgl
  | Webgl_internal -> Prelude_source.webgl_internal
  | Webgl_settings -> Prelude_source.webgl_settings
  | Webgl_settings_blend -> Prelude_source.webgl_settings_blend
  | Webgl_settings_depthtest -> Prelude_source.webgl_settings_depthtest
  | Webgl_settings_stenciltest -> Prelude_source.webgl_settings_stenciltest
  | Webgl_texture -> Prelude_source.webgl_texture
  | Markdown -> Prelude_source.markdown

let imported_by_default = function
  | Basics | Char | Debug | List | Maybe | Platform | Platform_cmd | Platform_sub
  | Result | String | Tuple ->
      true
  | Browser | Browser_dom | Browser_events | Browser_navigation | Dict | Html
  | Html_attributes | Html_events | Html_keyed | Html_lazy | Html_split | Http | Json_decode
  | Json_encode | Process | Task | Time | Url | Url_builder | Url_parser
  | Url_parser_internal | Url_parser_query | VirtualDom | Set | Bitwise | Parser | Parser_advanced | Random | Regex | Array | Elm_jsarray | Bytes | Bytes_encode | Bytes_decode | File | File_download | File_select | Svg | Svg_attributes | Svg_events | Svg_keyed | Svg_lazy
  | Math_vector2 | Math_vector3 | Math_vector4 | Math_matrix4 | Webgl | Webgl_internal | Webgl_settings | Webgl_settings_blend | Webgl_settings_depthtest | Webgl_settings_stenciltest | Webgl_texture | Markdown ->
      false

let base known = Data.Name.base (Data.Library.Type.name known)

let exposed_by_default = function
  | Basics -> Canonical.Exposed.All
  | Maybe ->
      Canonical.Exposed.Only
        [ Data.Located.dummy (Canonical.Exposed.Type { name = name Maybe; ctors_exposed = true }) ]
  | Result ->
      Canonical.Exposed.Only
        [ Data.Located.dummy (Canonical.Exposed.Type { name = name Result; ctors_exposed = true }) ]
  | Platform ->
      Canonical.Exposed.Only
        [ Data.Located.dummy (Canonical.Exposed.Type { name = base Program; ctors_exposed = false }) ]
  | Platform_cmd ->
      Canonical.Exposed.Only
        [ Data.Located.dummy (Canonical.Exposed.Type { name = base Cmd; ctors_exposed = false }) ]
  | Platform_sub ->
      Canonical.Exposed.Only
        [ Data.Located.dummy (Canonical.Exposed.Type { name = base Sub; ctors_exposed = false }) ]
  | Browser | Browser_dom | Browser_events | Browser_navigation | Char | Debug
  | Dict | Html | Html_attributes | Html_events | Html_keyed | Html_lazy | Html_split | Http
  | Json_decode | Json_encode | List | Process | String | Task | Time | Tuple | Url
  | Url_builder | Url_parser | Url_parser_internal | Url_parser_query | VirtualDom
  | Set | Bitwise | Parser | Parser_advanced | Random | Regex | Array | Elm_jsarray | Bytes | Bytes_encode | Bytes_decode | File | File_download | File_select | Svg | Svg_attributes | Svg_events | Svg_keyed | Svg_lazy
  | Math_vector2 | Math_vector3 | Math_vector4 | Math_matrix4 | Webgl | Webgl_internal | Webgl_settings | Webgl_settings_blend | Webgl_settings_depthtest | Webgl_settings_stenciltest | Webgl_texture | Markdown ->
      Canonical.Exposed.Only []

let alias_by_default module_ =
  match module_ with
  | Platform_cmd -> Some (base Cmd)
  | Platform_sub -> Some (base Sub)
  | Basics | Browser | Browser_dom | Browser_events | Browser_navigation | Char
  | Debug | Dict | Html | Html_attributes | Html_events | Html_keyed | Html_lazy | Html_split | Http
  | Json_decode | Json_encode | List | Maybe | Platform | Process | Result | String | Task
  | Time | Tuple | Url | Url_builder | Url_parser | Url_parser_internal
  | Url_parser_query | VirtualDom | Set | Bitwise | Parser | Parser_advanced | Random | Regex | Array | Elm_jsarray | Bytes | Bytes_encode | Bytes_decode | File | File_download | File_select | Svg | Svg_attributes | Svg_events | Svg_keyed | Svg_lazy
  | Math_vector2 | Math_vector3 | Math_vector4 | Math_matrix4 | Webgl | Webgl_internal | Webgl_settings | Webgl_settings_blend | Webgl_settings_depthtest | Webgl_settings_stenciltest | Webgl_texture | Markdown ->
      None

let default_imports : Canonical.Import.t list =
  List.map
    (fun module_ : Canonical.Import.t ->
      {
        module_name = name module_;
        alias = alias_by_default module_;
        exposed = exposed_by_default module_;
        region = Data.Region.nowhere;
      })
    (List.filter imported_by_default all)

let implicit_imports module_ =
  match module_ with
  | Math_vector2 | Math_vector3 | Math_vector4 | Math_matrix4 | Webgl
  | Webgl_internal | Webgl_settings | Webgl_settings_blend
  | Webgl_settings_depthtest | Webgl_settings_stenciltest | Webgl_texture ->
      default_imports
  | Basics | Browser | Browser_dom | Browser_events | Browser_navigation | Char
  | Dict | Html | Html_attributes | Html_events | Html_keyed | Html_lazy | Html_split | Http
  | Json_decode | Json_encode | List | Maybe | Platform | Platform_cmd
  | Platform_sub | Process | Result | String | Bytes | Bytes_encode | Bytes_decode | File
  | File_download | File_select | Debug | Array | Elm_jsarray | Regex | Random
  | Parser | Parser_advanced | Set | Bitwise | Svg | Svg_attributes | Svg_events
  | Svg_keyed | Svg_lazy | Task | Time | Tuple | Url | Url_builder | Url_parser
  | Url_parser_internal | Url_parser_query | VirtualDom | Markdown ->
      []
