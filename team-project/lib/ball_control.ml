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
  kick : bool;
  hold : bool;}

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

(** Checks whether a player is within kicking range. *)
let can_shoot ball player = player.kick && Collision.can_kick
       ~ball
       ~player_x:player.x
       ~player_y:player.y

(** Updates ball movement, kicking, passive collisions,
    and temporary possession. *)
let update ~p1 ~p2 state ball =
  (* Releasing the hold button enables another capture. *)
  let state =
    { state with
      p1_used = state.p1_used && p1.hold;
      p2_used = state.p2_used && p2.hold;}
  in

  (* Mark the player's capture ability as used. *)
  let spend owner =
    match owner with
    | Player1 -> { state with p1_used = true }
    | Player2 -> { state with p2_used = true }
  in

  (* Capture and attach the ball. *)
  let capture owner player default_right ball =
    let side = side_of ball player default_right in
    let ball =
      Ball.attach
        ~player_x:player.x
        ~player_y:player.y
        ~side ball
    in
    let side = side_of ball player default_right in
    let state = spend owner in
    (ball,
     { state with possession = Held (owner, hold_duration, side) })
  in

  match state.possession with

  (* Case 1: A player already possesses the ball. *)
  | Held (owner, remaining, side) ->
      let player, default_right =
        match owner with
        | Player1 -> (p1, true)
        | Player2 -> (p2, false)
      in
      let ball =
        Ball.attach
          ~player_x:player.x
          ~player_y:player.y
          ~side ball
      in
      let state = spend owner in
      if player.kick then
        (* Kick immediately releases possession. *)
        let ball =
          Ball.shoot
            ~player_x:player.x
            ~default_right ball
        in (ball, { state with possession = Free })

      else if remaining <= 1 then
        (* Possession expires after one second. *)
        (ball, { state with possession = Free })

      else
        (* Continue carrying the ball. *)
        let side = side_of ball player default_right in
        (ball,
         { state with possession = Held (owner, remaining - 1, side) })

  (* Case 2: Neither player possesses the ball. *)
  | Free ->
      let ball = Ball.step ball in
      let p1_touch = touching ball p1 in
      let p2_touch = touching ball p2 in
      let p1_capture = p1_touch && p1.hold && not state.p1_used
      in
      let p2_capture = p2_touch && p2.hold && not state.p2_used
      in
      if p1_touch && p2_touch && p1.hold && p2.hold then
        (Ball.dampen ball, state)
      else if can_shoot ball p1 then
        (Ball.shoot
           ~player_x:p1.x ~default_right:true ball, state)
      else if can_shoot ball p2 then
        (Ball.shoot
           ~player_x:p2.x ~default_right:false ball, state)
      else if p1_capture then capture Player1 p1 true ball
      else if p2_capture then capture Player2 p2 false ball
      (* Avoid applying two conflicting rebounds. *)
      else if p1_touch && p2_touch then (Ball.dampen ball, state) 
      else if p1_touch then
        (Ball.rebound
           ~player_x:p1.x
           ~player_y:p1.y
           ~player_vx:(p1.x -. p1.previous_x)
           ball, state)
      else if p2_touch then
        (Ball.rebound
           ~player_x:p2.x
           ~player_y:p2.y
           ~player_vx:(p2.x -. p2.previous_x)
           ball, state)

      else (ball, state)