type t = Compare | Minimum | Maximum

let referred_to_by name =
  match Library.Function.of_name name with
  | Some Compare -> Some Compare
  | Some Minimum -> Some Minimum
  | Some Maximum -> Some Maximum
  | Some (Apply_right | Apply_left | Compose_right | Compose_left | Identity | Cons | Negate | To_string | Log | Split | View) | None -> None
