type module_ = { name : string; source : string }

let entry_file = "main.js"
let page_file = "index.html"

let wrap { name; source } =
  let lines = String.split_on_char '\n' source in
  let renamed =
    List.filter_map
      (fun line ->
        match String.split_on_char ' ' line with
        | [ "import"; "*"; "as"; local; "from"; quoted ] ->
            let file = String.sub quoted 3 (String.length quoted - 5) in
            let ident = Of_optimized.module_ident (Filename.remove_extension file) in
            if String.equal local ident then None else Some (local, ident)
        | _ -> None)
      lines
  in
  let body =
    List.filter_map
      (fun line ->
        let keyword = "export" in
        if String.starts_with ~prefix:"import " line then None
        else if String.starts_with ~prefix:keyword line then
          Some
            ("return"
            ^ String.sub line (String.length keyword)
                (String.length line - String.length keyword))
        else Some line)
      lines
    |> String.concat "\n" |> String.trim
  in
  Printf.sprintf "const %s = ((%s) => {\n%s\n})(%s);"
    (Of_optimized.module_ident name)
    (String.concat ", " (List.map fst renamed))
    body
    (String.concat ", " (List.map snd renamed))

let global_name = "Dartea"

type start = Program of { flags : Ast.expr } | Still

let of_modules ~entry_module ~declaration ~start modules =
  let main = Of_optimized.module_ident entry_module ^ "." ^ declaration in
  let mounted =
    match start with
    | Program { flags } ->
        Printf.sprintf "%s, config.node, (%s)(config.flags, \"flags\")" main
          (To_string.expr_to_string flags)
    | Still -> Printf.sprintf "%s(%s), config.node, undefined" Runtime.still main
  in
  Printf.sprintf
    "%s\n\n%s\nglobalThis.%s = {\n  %s: {\n    init: (config) =>\n      %s(%s),\n  },\n};\n"
    (String.concat "\n\n" (List.map wrap modules))
    Runtime.engine_source global_name
    (Of_optimized.module_ident entry_module)
    Runtime.mount mounted

let sandwich ~title ~entry_module ~notice script =
  let heading = Option.fold ~none:"" ~some:(fun text -> "<!--\n" ^ text ^ "-->\n") notice in
  Printf.sprintf
    {|<!DOCTYPE html>
%s<html lang="en">
  <head>
    <meta charset="utf-8" />
    <title>%s</title>
    <style>body { padding: 0; margin: 0; }</style>
  </head>
  <body>
    <div id="main"></div>
    <script>
try {
%s
  %s.%s.init({ node: document.getElementById("main") });
} catch (thrown) {
  const header = document.createElement("h1");
  header.style.fontFamily = "monospace";
  header.innerText = "Initialization Error";
  const holder = document.getElementById("main");
  document.body.insertBefore(header, holder);
  holder.innerText = thrown;
  throw thrown;
}
    </script>
  </body>
</html>
|}
    heading title script global_name (Of_optimized.module_ident entry_module)
