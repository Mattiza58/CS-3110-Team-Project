
(** Basic ball state. *)
type t = {
  x : float;
  y : float;
  vx : float;
  vy : float;
}

val radius : float

(** Initial ball position. *)
val initial : t

(** Update ball movement*)
val step : t -> t

(** Apply simple push when ball is touched by a player. *)
val kick :
  player_x:float ->
  player_vx:float -> t -> t

(** Applies an active kick away from the player. [power] ranges from zero
    (tap shot) to one (full speed, the default). *)
val shoot :
  ?power:float -> player_x:float -> default_right:bool -> t -> t

(** Produces a damped rebound after passive player contact. *)
val rebound :
  player_x:float ->
  player_y:float ->
  player_vx:float ->
  t -> t

