(** Player information required for ball interactions. *)
type player = {
  x : float;
  y : float;
  previous_x : float;
  kick : bool;
}

(** Updates ball physics, active kicking, and passive
    player-ball collisions. Returns the updated ball. *)
val update :
  p1:player ->
  p2:player ->
  Ball.t ->
  Ball.t