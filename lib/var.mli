type t

val make : VarId.t -> t
val id : t -> VarId.t
val activity : t -> float
val set_activity : float -> t -> unit
val phase : t -> bool
val set_phase : bool -> t -> unit
val show : t -> string
