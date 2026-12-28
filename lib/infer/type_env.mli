type t

val build : imports:Interface.t list -> Canonical.Module.t -> t

val read_annotation :
  region:Data.Region.t -> t -> Canonical.Typedef.Impl.t -> t * Typed.Type.t

val constructor_of :
  Data.Name.t ->
  t ->
  (Canonical.Typedecl.t * Canonical.Typedecl.type_ctor) option

val constructor_scheme :
  t -> Canonical.Typedecl.t -> Canonical.Typedecl.type_ctor -> Typed.Type.scheme

val constructor_values : t -> Value_env.t
(** A type written in a module, its payloads free of aliases. *)
type declared = {
  name : Data.Name.t;
  params : Typed.Type.t Typed.Variable.t list;
  ctors : (Data.Name.t * Typed.Type.t list) list;
}

val declared_types : t -> Canonical.Module.t -> declared list
val typedecls : t -> Canonical.Typedecl.t list

val typedecl_payloads :
  Canonical.Typedecl.t ->
  Typed.Type.t Typed.Variable.t list
  * (Data.Name.t * Typed.Type.t list) list
