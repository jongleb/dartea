(** What elm/virtual-dom does to a tag, a key or a value before it uses it. *)
module Written = struct
  type t =
    | No_script [@rename "VirtualDom.noScript"]
    | No_on_or_form_action [@rename "VirtualDom.noOnOrFormAction"]
    | No_inner_html_or_form_action [@rename "VirtualDom.noInnerHtmlOrFormAction"]
    | No_java_script_uri [@rename "VirtualDom.noJavaScriptUri"]
    | No_java_script_or_html_uri [@rename "VirtualDom.noJavaScriptOrHtmlUri"]
    | No_java_script_or_html_json [@rename "VirtualDom.noJavaScriptOrHtmlJson"]
  [@@deriving enumerate, to_string]
end

include Written
include Library.Catalogue (Written)

let applied check text =
  let squeezed () =
    let is_space = function
      | 0x20 | 0xA0 | 0x1680 | 0x2028 | 0x2029 | 0x202F | 0x205F | 0x3000 | 0xFEFF -> true
      | code -> (code >= 0x09 && code <= 0x0D) || (code >= 0x2000 && code <= 0x200A)
    in
    let kept = Buffer.create (String.length text) in
    let rec from at =
      if at < String.length text then begin
        let decoded = String.get_utf_8_uchar text at in
        let scalar = Uchar.utf_decode_uchar decoded in
        if not (is_space (Uchar.to_int scalar)) then Buffer.add_utf_8_uchar kept scalar;
        from (at + Uchar.utf_decode_length decoded)
      end
    in
    from 0;
    String.lowercase_ascii (Buffer.contents kept)
  in
  let without prefixes =
    let squeezed = squeezed () in
    if List.exists (fun prefix -> String.starts_with ~prefix squeezed) prefixes then "" else text
  in
  let harmless = "data-" ^ text in
  let lower = String.lowercase_ascii text in
  match check with
  | No_script -> if String.equal lower "script" then "p" else text
  | No_on_or_form_action ->
      if String.starts_with ~prefix:"on" lower || String.equal lower "formaction" then harmless else text
  | No_inner_html_or_form_action -> if List.mem text [ "innerHTML"; "formAction" ] then harmless else text
  | No_java_script_uri -> without [ "javascript:" ]
  | No_java_script_or_html_uri | No_java_script_or_html_json ->
      without [ "javascript:"; "data:text/html,"; "data:text/html;" ]
