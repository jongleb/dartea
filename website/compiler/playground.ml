open Js_of_ocaml

type verdict =
  | Built of {
      program : Dartea.Delivery.file list;
      modules : Dartea.Delivery.file list;
      warnings : Reporting.Report.t list;
    }
  | Refused of Reporting.Report.t list
  | Exhausted

let () =
  let judge source =
    let entry_module = "Main" in
    let outcome =
      Dartea.Compiler.compile_modules ~entry:(Some entry_module)
        (Project.Sources.of_list
           [
             Project.Elm_file.of_path
               ~path:(entry_module ^ Project.Elm_file.extension)
               source;
           ])
    in
    let seen = Reporting.Sources.of_list outcome.sources in
    let refuse errors =
      Refused (List.map (Reporting.Sources.report seen) errors)
    in
    let files output =
      Dartea.Delivery.produce
        ~delivery:(Dartea.Delivery.for_output output)
        ~output ~size:Readable outcome
    in
    if List.is_empty outcome.errors then
      match
        Built
          {
            program = files "app.js";
            modules = files Filename.current_dir_name;
            warnings =
              List.concat_map
                (fun (module_ : Dartea.Compiler.linkable) ->
                  List.map (Reporting.Sources.warning seen) module_.warnings)
                outcome.modules;
          }
      with
      | built -> built
      | exception Reporting.Error.Found error -> refuse [ error ]
      | exception Diagnostic.Failure.Found failure ->
          refuse [ Reporting.Error.of_failure failure ]
    else refuse outcome.errors
  in
  let text value = Js.Unsafe.inject (Js.string value) in
  let array_of show items =
    Js.Unsafe.inject (Js.array (Array.of_list (List.map show items)))
  in
  let file ({ path; content } : Dartea.Delivery.file) =
    Js.Unsafe.obj
      [| ("name", text (Filename.basename path)); ("content", text content) |]
  in
  let report (found : Reporting.Report.t) =
    let place (position : Data.Region.position) =
      Js.Unsafe.inject
        (Js.Unsafe.obj
           [|
             ("line", Js.Unsafe.inject position.line);
             ("column", Js.Unsafe.inject position.column);
           |])
    in
    Js.Unsafe.obj
      [|
        ("title", text found.title);
        ("text", text (Reporting.Report.to_string ~colours:true found));
        ("start", place found.region.start);
        ("stop", place found.region.stop);
      |]
  in
  let answer = function
    | Built { program; modules; warnings } ->
        Js.Unsafe.obj
          [|
            ("kind", text "built");
            ("program", array_of file program);
            ("modules", array_of file modules);
            ("warnings", array_of report warnings);
          |]
    | Refused reports ->
        Js.Unsafe.obj
          [| ("kind", text "refused"); ("reports", array_of report reports) |]
    | Exhausted -> Js.Unsafe.obj [| ("kind", text "exhausted") |]
  in
  Js.export "dartea"
    (Js.Unsafe.obj
       [|
         ( "compile",
           Js.Unsafe.inject
             (Js.wrap_callback (fun source ->
                  match judge (Js.to_string source) with
                  | verdict -> answer verdict
                  | exception Stack_overflow -> answer Exhausted))
         );
       |])
