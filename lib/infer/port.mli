val check : name:string -> Typed.Type.t -> (Data.Kernel.port, Reporting.Type_error.t) result
val wire : Data.Kernel.port -> Canonical.Declaration.t -> Canonical.Declaration.t
