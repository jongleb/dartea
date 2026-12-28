let with_ports_where_declared parsed =
  let ports =
    List.filter_map
      (function
        | Frontend.Impl.Port port -> Some port.name
        | Import _ | Type_alias _ | Type_dec _ | Top_declaration _ | ModuleName _ | Export _ -> None)
      parsed
  in
  let header =
    List.find_map
      (function
        | Frontend.Impl.ModuleName { name; kind } -> Some (name.region, kind)
        | Import _ | Type_alias _ | Type_dec _ | Top_declaration _ | Port _ | Export _ -> None)
      parsed
  in
  match (header, ports) with
  | Some (region, With_ports), [] -> Error (Reporting.Error.name ~region Reporting.Name_error.Missing_ports)
  | Some (_, Normal), port :: _ ->
      Error
        (Reporting.Error.name ~region:port.region
           (Reporting.Name_error.Unexpected_port { name = port.thing }))
  | Some (_, With_ports), _ :: _ | Some (_, Normal), [] | None, _ -> Ok parsed

let parse ~file content =
  let lexbuf = Lexing.from_string content in
  Lexing.set_filename lexbuf file;
  let state = ref Indenter.initial in
  let next_token lexbuf =
    let token, updated = Indenter.next_token !state lexbuf in
    state := updated;
    token
  in
  let region () =
    Data.Region.of_lexing (lexbuf.Lexing.lex_start_p, lexbuf.Lexing.lex_curr_p)
  in
  match Parser.prog next_token lexbuf with
  | parsed -> with_ports_where_declared parsed
  | exception Parser.Error ->
      Error
        (Reporting.Error.syntax ~region:(region ())
           (Reporting.Syntax_error.Unexpected_input
              { found = Lexing.lexeme lexbuf }))
  | exception Reporting.Error.Found error -> Error error
