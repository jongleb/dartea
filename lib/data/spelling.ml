module type WRITTEN = sig
  type t

  val all : t list
  val to_string : t -> string
end

(** Reads back the spellings that a variant derives. *)
module Make (Written : WRITTEN) = struct
  module By_text = Map.Make (String)

  let by_text = By_text.of_list (List.map (fun known -> (Written.to_string known, known)) Written.all)
  let of_string text = By_text.find_opt text by_text
end
