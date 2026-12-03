(* Library UI *)

type state = State.t

(* Runner *)

val run : State.t -> unit
val adjust : State.t -> unit

val error_flash : State.t -> unit
