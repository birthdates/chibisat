type t = {
  id               : VarId.t;
  mutable activity : float;
  mutable phase    : bool;
}

let make id =
  { id       = id;
    activity = 0.0;
    phase    = true }

let id var = var.id
let activity var = var.activity
let set_activity v var = var.activity <- v
let phase var = var.phase
let set_phase p var = var.phase <- p
let show var = string_of_int var.id
