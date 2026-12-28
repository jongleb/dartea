type module_ = { name : string; source : string }

let entry_file = "main.js"
let page_file = "index.html"

let iife { name = _; source } =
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
        let keyword = Vocabulary.Keyword.to_string Export in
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
  Printf.sprintf "((%s) => {\n%s\n})(%s)"
    (String.concat ", " (List.map fst renamed))
    body
    (String.concat ", " (List.map snd renamed))

let global_name = "Dartea"

type start = Program of { flags : Ast.expr } | Still

type chunk = { name : string; file : string; parts : module_ list }

let wrap (module_ : module_) = Printf.sprintf "const %s = %s;" (Of_optimized.module_ident module_.name) (iife module_)

let shells ~chunks modules =
  List.concat_map (fun (chunk : chunk) -> List.map (fun (part : module_) -> part.name) chunk.parts) chunks
  |> List.sort_uniq String.compare
  |> List.filter (fun name -> not (List.exists (fun (module_ : module_) -> String.equal module_.name name) modules))

let known ~chunks modules =
  List.map (fun (module_ : module_) -> Of_optimized.module_ident module_.name) modules
  @ List.map Of_optimized.module_ident (shells ~chunks modules)

let chunk_source ~chunks ~modules chunk =
  Printf.sprintf "export default ({ %s }) => {\n%s\n};\n"
    (String.concat ", " (known ~chunks modules))
    (String.concat "\n\n"
       (List.map
          (fun (part : module_) -> Printf.sprintf "Object.assign(%s, %s);" (Of_optimized.module_ident part.name) (iife part))
          chunk.parts))

let of_modules ~entry_module ~declaration ~start ~chunks modules =
  let main = Of_optimized.module_ident entry_module ^ "." ^ declaration in
  let mounted =
    match start with
    | Program { flags } ->
        Printf.sprintf "%s, config.node, (%s)(config.flags, \"flags\")" main
          (To_string.expr_to_string flags)
    | Still -> Printf.sprintf "%s(%s), config.node, undefined" (Runtime.Engine.to_string Still) main
  in
  let loader =
    match chunks with
    | [] -> ""
    | _ :: _ ->
        Printf.sprintf
          "const $$chunkFiles = { %s };\n\
           const $$chunkBase = globalThis.document?.currentScript?.src || globalThis.document?.baseURI;\n\
           const $$fetchChunk = (name) =>\n\
          \  import(new URL($$chunkFiles[name], $$chunkBase)).then((loaded) => loaded.default({ %s }));\n"
          (String.concat ", "
             (List.map (fun chunk -> Printf.sprintf "\"%s\": \"%s\"" chunk.name chunk.file) chunks))
          (String.concat ", " (known ~chunks modules))
  in
  Printf.sprintf
    "%s%s\n\n%s\n%sglobalThis.%s = {\n  %s: {\n    init: (config) =>\n      %s(%s),\n  },\n};\n"
    (String.concat "" (List.map (fun name -> Printf.sprintf "const %s = {};\n" (Of_optimized.module_ident name)) (shells ~chunks modules)))
    (String.concat "\n\n" (List.map wrap modules))
    Runtime_source.dartea_engine loader global_name
    (Of_optimized.module_ident entry_module)
    (Runtime.Engine.to_string Mount) mounted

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
