(** Check whether the ball hits any player. *)
val touches_player :
  ball:Ball.t ->
  player_x:float ->
  player_y:float ->bool

(** Checks whether the ball is within active kicking range. *)
val can_kick :
  ball:Ball.t -> player_x:float -> player_y:float -> bool

(** Checks whether two player bounding boxes overlap. *)
val players_overlap :
  p1_x:float ->
  p1_y:float ->
  p2_x:float ->
  p2_y:float ->
  bool

(** Resolves player overlap and returns the corrected
    horizontal positions of both players. *)
val resolve_players :
  p1_x:float ->
  p1_y:float ->
  p2_x:float ->
  p2_y:float ->
  float * float