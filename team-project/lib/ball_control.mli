(** Player information required for ball interactions. *)
type player = {
  x : float;
  y : float;
  previous_x : float;
  shot_power : float option;
}

(** Advances a shot charge by one gameplay update. Releasing returns
    the shot power once and clears the charge. *)
val update_charge : held:bool -> int -> int * float option

(** Returns the fraction of full shot power for a charge counter. *)
val charge_fraction : int -> float

(** Updates ball physics, active kicking, and passive
    player-ball collisions. Returns the updated ball. *)
val update :
  p1:player ->
  p2:player ->
  Ball.t ->
  Ball.t
