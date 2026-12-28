type t = Application [@rename "application"] | Package [@rename "package"]
[@@deriving enumerate, to_string]

let of_yojson = function
  | `String written ->
      List.find_opt (fun kind -> String.equal (to_string kind) written) all
      |> Option.to_result ~none:{|"application" or "package" as the type|}
  | _ -> Error "type"
