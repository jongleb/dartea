type file = { path : string; content : string }

let licence_file = "dartea.LICENSE.txt"
let licence path = { path; content = Licence_text.notice }

let carries_derived (modules : Compiler.artifact list) =
  List.exists
    (fun (module_ : Compiler.artifact) ->
      Option.fold ~none:false ~some:Prelude.is_derived (Prelude.of_name module_.module_name))
    modules

let licence_files ~at modules = if carries_derived modules then [ licence at ] else []

type size = Readable | Minified

let sized ~size kind script =
  match size with Readable -> script | Minified -> Codegen_js.Minify.minified kind script

module type S = sig
  val name : string
  val roots : Compiler.outcome -> Data.Name.t list

  val link :
    roots:Data.Name.t list -> Compiler.outcome -> Compiler.artifact list * Compiler.chunk list

  val files :
    entry:Entry.t option ->
    output:string ->
    size:size ->
    chunks:Compiler.chunk list ->
    Compiler.artifact list ->
    file list
end

let beside output = Filename.concat (Filename.dirname output) licence_file

module Esm_folder : S = struct
  let name = "esm_folder"

  let roots (outcome : Compiler.outcome) =
    List.concat_map
      (fun (module_ : Compiler.linkable) ->
        if List.mem module_.module_name outcome.written then
          List.map
            (fun exported ->
              Data.Name.global ~module_name:module_.module_name
                ~exported_name:(Data.Name.base exported))
            module_.exports
        else [])
      outcome.modules

  let link ~roots outcome = (Compiler.link ~roots outcome, [])

  let files ~entry:_ ~output ~size:_ ~chunks:_ modules =
    let inside path = Filename.concat output path in
    licence_files ~at:(inside licence_file) modules
    @ List.map
         (fun (module_ : Compiler.artifact) ->
           {
             path =
               inside
                 (Codegen_js.Of_optimized.module_file module_.module_name);
             content = module_.source;
           })
         modules
end

module Browser_program = struct
  let program =
    Data.Name.global ~module_name:"Platform" ~exported_name:"Program"

  let node = Data.Name.global ~module_name:"VirtualDom" ~exported_name:"Node"

  let require_entry ~name = function
    | None ->
        Diagnostic.Failure.raise_project (Delivery_needs_entry { delivery = name })
    | Some (entry : Entry.t) -> entry

  let roots ~name (outcome : Compiler.outcome) =
    [ Compiler.entry_root (require_entry ~name outcome.entry) ]

  let exposes (entry : Entry.t) (module_ : Compiler.artifact) =
    String.equal module_.module_name entry.module_name
    && List.mem entry.declaration module_.exports

  let check_exposure ~name (entry : Entry.t) modules =
    if not (List.exists (exposes entry) modules) then
      Diagnostic.Failure.raise_project_at ~region:entry.region
        (Entry_not_exposed
           {
             delivery = name;
             module_name = entry.module_name;
             declaration = entry.declaration;
           })

  let bundle modules =
    List.map
      (fun (module_ : Compiler.artifact) ->
        {
          Codegen_js.Bundle.name = module_.module_name;
          source = module_.source;
        })
      modules

  let start ~name (entry : Entry.t) =
    match Typed.Type.head entry.typ with
    | Typed.Type.TCustom (found, arguments) when Data.Name.equal found program ->
        let taken =
          Option.value ~default:Typed.Type.TUnit (List.nth_opt arguments 0)
        in
        let described (refusal : Primitives.Carried.refusal) =
          match refusal with
          | Unspecified -> "a type variable"
          | Extended_record -> "a record"
          | Unknown_value (TFun _) -> "a function"
          | Unknown_value typ -> Reporting.Message.of_type typ
        in
        Result.fold
          ~ok:(fun carried -> Codegen_js.Bundle.Program { flags = Codegen_js.Flags.decoder carried })
          ~error:(fun refusal ->
            Diagnostic.Failure.raise_project_at ~region:entry.region
              (Bad_flags
                 {
                   delivery = name;
                   module_name = entry.module_name;
                   declaration = entry.declaration;
                   found = described refusal;
                 }))
          (Primitives.Carried.of_type taken)
    | Typed.Type.TCustom (found, _) when Data.Name.equal found node ->
        Codegen_js.Bundle.Still
    | found ->
        Diagnostic.Failure.raise_project_at ~region:entry.region
          (Bad_entry
             {
               delivery = name;
               module_name = entry.module_name;
               declaration = entry.declaration;
               expected = "Html, Svg, and Programs";
               found = Reporting.Message.of_type found;
             })

  let chunk_file ~output (chunk : Compiler.chunk) =
    let safe =
      String.map
        (fun letter ->
          match letter with
          | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '.' | '_' | '-' -> letter
          | _ -> '_')
        chunk.name
    in
    Filename.remove_extension (Filename.basename output) ^ "." ^ safe ^ ".js"

  let chunked ~output chunks =
    List.map
      (fun (chunk : Compiler.chunk) ->
        { Codegen_js.Bundle.name = chunk.name; file = chunk_file ~output chunk; parts = bundle chunk.parts })
      chunks

  let script ~name ~output ~chunks entry modules =
    check_exposure ~name entry modules;
    Codegen_js.Bundle.of_modules ~entry_module:entry.module_name
      ~declaration:entry.declaration ~start:(start ~name entry)
      ~chunks:(chunked ~output chunks) (bundle modules)

  let chunk_files ~output ~size ~heading ~chunks modules =
    let bundled = chunked ~output chunks in
    List.map
      (fun (chunk : Codegen_js.Bundle.chunk) ->
        {
          path = Filename.concat (Filename.dirname output) chunk.file;
          content =
            heading
            ^ sized ~size Module (Codegen_js.Bundle.chunk_source ~chunks:bundled ~modules:(bundle modules) chunk);
        })
      bundled
end

module Script : S = struct
  let name = "script"
  let roots outcome = Browser_program.roots ~name outcome
  let link ~roots outcome = Compiler.link_split ~roots outcome

  let banner =
    "/*! Licences of the runtime and standard library compiled in: see "
    ^ licence_file ^ " */\n"

  let files ~entry ~output ~size ~chunks modules =
    let entry = Browser_program.require_entry ~name entry in
    let carried = modules @ List.concat_map (fun (chunk : Compiler.chunk) -> chunk.parts) chunks in
    let heading = if carries_derived carried then banner else "" in
    licence_files ~at:(beside output) carried
    @ [
        {
          path = output;
          content = heading ^ sized ~size Script (Browser_program.script ~name ~output ~chunks entry modules);
        };
      ]
    @ Browser_program.chunk_files ~output ~size ~heading ~chunks modules
end

module Sandwich : S = struct
  let name = "page"
  let roots outcome = Browser_program.roots ~name outcome

  let link ~roots outcome = Compiler.link_split ~roots outcome

  let files ~entry ~output ~size ~chunks modules =
    let entry = Browser_program.require_entry ~name entry in
    let carried = modules @ List.concat_map (fun (chunk : Compiler.chunk) -> chunk.parts) chunks in
    [
      {
        path = output;
        content =
          Codegen_js.Bundle.sandwich ~title:entry.module_name
            ~entry_module:entry.module_name
            ~notice:(if carries_derived carried then Some Licence_text.notice else None)
            (sized ~size Script (Browser_program.script ~name ~output ~chunks entry modules));
      };
    ]
    @ Browser_program.chunk_files ~output ~size
        ~heading:(if carries_derived carried then "/*!\n" ^ Licence_text.notice ^ "*/\n" else "")
        ~chunks modules
end

let default : (module S) = (module Esm_folder)

let for_output output =
  if Filename.check_suffix output ".js" then (module Script : S)
  else if Filename.check_suffix output ".html" then (module Sandwich : S)
  else default

let produce ~delivery ~output ~size (outcome : Compiler.outcome) =
  let module Delivery = (val delivery : S) in
  let modules, chunks = Delivery.link ~roots:(Delivery.roots outcome) outcome in
  Delivery.files ~entry:outcome.entry ~output ~size ~chunks modules
