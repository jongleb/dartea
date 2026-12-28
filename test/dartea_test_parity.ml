open OUnit2

let upstream = "upstream"

let recorded module_name =
  let path = Filename.concat upstream (module_name ^ ".txt") in
  String.split_on_char '\n' (Sample.read path)
  |> List.filter (fun line -> not (String.equal (String.trim line) ""))
  |> List.sort_uniq String.compare

let shown module_ =
  let module_name = Prelude.name module_ in
  let theirs = recorded module_name in
  let ours = Parity.names (Prelude.source module_) in
  Printf.sprintf "%s %d/%d" module_name (List.length ours) (List.length theirs)

let expected =
  [
    "Array 19/19";
    "Basics 42/60";
    "Bitwise 7/7";
    "Browser 6/6";
    "Browser.Dom 10/10";
    "Browser.Events 12/12";
    "Browser.Navigation 8/8";
    "Bytes 4/4";
    "Bytes.Decode 22/22";
    "Bytes.Encode 14/14";
    "Char 13/14";
    "Debug 3/3";
    "Dict 23/23";
    "Elm.JsArray 15/15";
    "File 9/9";
    "File.Download 3/3";
    "File.Select 2/2";
    "Html 101/101";
    "Html.Attributes 86/86";
    "Html.Events 20/20";
    "Html.Keyed 3/3";
    "Html.Lazy 8/8";
    "Html.Split 1/1";
    "Http 37/37";
    "Json.Decode 35/35";
    "Json.Encode 12/12";
    "List 37/37";
    "Markdown 4/4";
    "Math.Matrix4 26/26";
    "Math.Vector2 19/19";
    "Math.Vector3 25/25";
    "Math.Vector4 23/23";
    "Maybe 8/8";
    "Parser 44/44";
    "Parser.Advanced 44/44";
    "Platform 4/7";
    "Platform.Cmd 4/4";
    "Platform.Sub 4/4";
    "Process 4/4";
    "Random 22/22";
    "Regex 13/13";
    "Result 11/11";
    "Set 18/18";
    "String 44/45";
    "Svg 76/76";
    "Svg.Attributes 253/253";
    "Svg.Events 9/9";
    "Svg.Keyed 1/1";
    "Svg.Lazy 8/8";
    "Task 14/14";
    "Time 21/21";
    "Tuple 6/6";
    "Url 6/6";
    "Url.Builder 9/9";
    "Url.Parser 13/13";
    "Url.Parser.Internal 1/1";
    "Url.Parser.Query 13/13";
    "VirtualDom 23/23";
    "WebGL 22/22";
    "WebGL.Internal 4/4";
    "WebGL.Settings 11/11";
    "WebGL.Settings.Blend 24/24";
    "WebGL.Settings.DepthTest 10/10";
    "WebGL.Settings.StencilTest 20/20";
    "WebGL.Texture 21/21";
  ]

let test_every_module_against_upstream _ =
  assert_equal ~printer:(String.concat "\n") expected
    (List.sort String.compare (List.map shown Prelude.all))

let suite = [ "every_module_against_upstream" >:: test_every_module_against_upstream ]
