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
    player-ball collisions. Returns the updated ball.
    [on_kick] is called once when either player successfully kicks the ball,
    and is not called for missed kicks or passive collisions.
    [on_collision] is called once when passive player contact changes the
    ball's velocity. Resting contact and position correction stay silent. *)
val update :
  ?on_kick:(unit -> unit) ->
  ?on_collision:(unit -> unit) ->
  p1:player ->
  p2:player ->
  Ball.t ->
  Ball.t
