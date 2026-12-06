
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

(** Applies an active kick away from the player. *)
val shoot :
  player_x:float -> default_right:bool -> t -> t

(** Produces a damped rebound after passive player contact. *)
val rebound :
  player_x:float ->
  player_y:float ->
  player_vx:float ->
  t -> t

(** Reduces the ball's horizontal and vertical velocities. *)
val dampen : t -> t

(** Attaches the ball to the specified side of a player. *)
val attach :
  player_x:float ->
  player_y:float ->
  side:float ->
  t -> t
