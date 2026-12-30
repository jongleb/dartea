(** What a function of two arguments does once it has the ones it is written with. *)
type body = Rest | Work | Hand_to_next

type written = { params : int; body : body }

type cost = Works | Ready of int

let cost written ~next =
  match written.body with
  | Rest -> Ready (2 - written.params)
  | Work -> Works
  | Hand_to_next -> if written.params < next then Ready (next - written.params) else Works

let arity written ~next =
  match cost written ~next with Works -> written.params | Ready more -> written.params + more

(** How many arguments must be there before the work is done; more means it is done again more often. *)
type stage = Never | After of int

let stage written ~arity ~next =
  match (written.body, next) with
  | Rest, _ | Hand_to_next, Never -> Never
  | Work, _ -> After arity
  | Hand_to_next, After later -> After (if later > arity then later else arity)
