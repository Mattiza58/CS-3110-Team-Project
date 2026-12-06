type owner =
  | Player1
  | Player2

(** Player information required for ball interactions. *)
type player = {
  x : float;
  y : float;
  previous_x : float;
  kick : bool;
  hold : bool;
}

(** Represents the current ball possession state. *)
type t

(** Initial state with no ball possession. *)
val initial : t

(** Returns the current owner of the ball, if any. *)
val owner : t -> owner option

(** Updates ball physics and player-ball interactions.
    Returns the updated ball and possession state. *)
val update :
  p1:player ->
  p2:player ->
  t ->
  Ball.t ->
  Ball.t * t