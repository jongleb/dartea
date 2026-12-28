type t =
  | Add [@rename "+"]
  | Subtract [@rename "-"]
  | Multiply [@rename "*"]
  | Divide [@rename "/"]
  | Integer_divide [@rename "//"]
  | Power [@rename "^"]
  | Append [@rename "++"]
  | Equal [@rename "=="]
  | Not_equal [@rename "/="]
  | Less [@rename "<"]
  | Less_or_equal [@rename "<="]
  | Greater [@rename ">"]
  | Greater_or_equal [@rename ">="]
  | Conjunction [@rename "&&"]
  | Disjunction [@rename "||"]
[@@deriving show, enumerate, to_string]

let lexeme = to_string

module Package = struct
  type t =
    | Slash [@rename "</>"]
    | Query [@rename "<?>"]
    | Keep [@rename "|="]
    | Ignore [@rename "|."]
  [@@deriving show, enumerate, to_string]

  let of_lexeme written =
    List.find_opt (fun operator -> String.equal (to_string operator) written) all
end

(** An operator that a function of the library means. *)
module Arranged = struct
  type t =
    | Apply_right [@rename "|>"]
    | Apply_left [@rename "<|"]
    | Compose_right [@rename ">>"]
    | Compose_left [@rename "<<"]
    | Cons [@rename "::"]
  [@@deriving show, enumerate, to_string]

  let meaning operator =
    Library.Function.name
      begin
        match operator with
        | Apply_right -> Apply_right
        | Apply_left -> Apply_left
        | Compose_right -> Compose_right
        | Compose_left -> Compose_left
        | Cons -> Cons
      end
end

let of_lexeme written =
  List.find_opt (fun operator -> String.equal (lexeme operator) written) all

let referred_to_by (name : Name.t) =
  match name with
  | Name.Local written -> of_lexeme written
  | Name.Global _ -> None
