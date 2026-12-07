type owner =
  | Player1
  | Player2

type possession =
  | Free
  | Held of owner * int * float

type player = {
  x : float;
  y : float;
  previous_x : float;
  kick : bool;}

type t = {
  possession : possession;
  p1_used : bool;
  p2_used : bool;}

(* Approximately one second of active gameplay. *)
let hold_duration = 60
let initial = {
  possession = Free;
  p1_used = false;
  p2_used = false;}

(** Returns the current owner of the ball, if any. *)
let owner state =
  match state.possession with
  | Free -> None
  | Held (owner, _, _) -> Some owner

(** Determines which side of a player the ball is on. *)
let side_of (ball : Ball.t) player default_right =
  if ball.x > player.x then 1.
  else if ball.x < player.x then -1.
  else if default_right then 1.
  else -1.

(** Checks whether a player physically touches the ball. *)
let touching ball player =
  Collision.touches_player
    ~ball
    ~player_x:player.x
    ~player_y:player.y

(** Moves the ball outside both players' hitboxes. *)
let separate_ball ~before ~p1 ~p2 (ball : Ball.t) =
  let clear candidate =
    not (touching candidate p1)
    && not (touching candidate p2)
  in

  if clear ball then ball

  (* Prefer the previous position if it is still safe. *)
  else if clear before then
    { ball with x = before.x; y = before.y }

  else
    (* If trapped between both players, find the nearest
       unobstructed position above the ball. *)
    let ceiling =
      max p1.y p2.y +. 44. +. 18.
      +. Ball.radius +. 1.
    in

    let rec find_clear (candidate : Ball.t) =
      if clear candidate then candidate
      else if candidate.y >= ceiling then candidate
      else
        find_clear
          { candidate with y = candidate.y +. 1. }
    in
    find_clear ball

(** Resolves a ball trapped between two players. *)
let resolve_shared_contact
    ~before ~p1 ~p2 (ball : Ball.t) =

  let ball = separate_ball ~before ~p1 ~p2 ball in
  let direction =
      if abs_float ball.vx > 0.2 then
        if ball.vx > 0. then 1. else -1.
      else if ball.x >= (p1.x +. p2.x) /. 2. then 1. else -1.
  in
    {ball with
      vx = direction *. min 4. (max 0.8 (abs_float ball.vx *. 0.5));
      vy = min 5.
          (max 1.5
             (abs_float ball.vy *. 0.55 +. abs_float ball.vx *. 0.2));
    }

(** Checks whether a player is within kicking range. *)
let can_shoot ball player = player.kick && Collision.can_kick
       ~ball
       ~player_x:player.x
       ~player_y:player.y

(** Updates ball movement, kicking, passive collisions,
    and temporary possession. *)
(** Updates ball physics, active kicking, and passive collisions. *)
let update ~p1 ~p2 ball =
  let before = ball in
  let ball = Ball.step ball in

  let p1_touch = touching ball p1 in
  let p2_touch = touching ball p2 in

  if can_shoot ball p1 then
    Ball.shoot
      ~player_x:p1.x ~default_right:true ball

  else if can_shoot ball p2 then
    Ball.shoot
      ~player_x:p2.x ~default_right:false ball

  else if p1_touch && p2_touch then
    resolve_shared_contact ~before ~p1 ~p2 ball

  else if p1_touch then
    let bounced =
      Ball.rebound
        ~player_x:p1.x
        ~player_y:p1.y
        ~player_vx:(p1.x -. p1.previous_x)
        ball
    in
    if touching bounced p2 then
      resolve_shared_contact ~before ~p1 ~p2 bounced
    else bounced

  else if p2_touch then
    let bounced =
      Ball.rebound
        ~player_x:p2.x
        ~player_y:p2.y
        ~player_vx:(p2.x -. p2.previous_x)
        ball
    in
    if touching bounced p1 then
      resolve_shared_contact ~before ~p1 ~p2 bounced
    else bounced

  else
    ball