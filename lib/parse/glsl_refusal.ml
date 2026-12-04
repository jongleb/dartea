(** A statement Parsec would read as an expression and then refuse at this point. *)
exception At of Lexing.position
