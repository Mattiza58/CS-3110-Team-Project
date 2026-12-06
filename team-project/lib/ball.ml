
(** Basic ball state and movement. *)
type t = {
  x : float;
  y : float;
  vx : float;
  vy : float;
}

(*Ball size, fell free to change*)
let radius = 20.

(* THESE ARE ONLY TEMPORARY BALL PHYSICS FOR DRAFT, THE MOVEMENT IS WERID
AND I DONT't KNOW IF WE NEED OTHER CONSTANTS TO MAKE THE BALL MOVE LIKE A REAL ONE*)
let gravity = -0.35
let restitution = 0.45
let friction = 0.98
let air_resistance = 0.998

let min_speed = 0.05
let min_bounce_speed = 0.65

(* Field boundaries *)
let min_x = -480.
let max_x = 480.
let ground_y = -180.

(*Initial position and it starts with a intial speed too*)
let initial = { x = 0.; y = -80.;vx = 2.5; vy = 0.;}

(** [step ball] calculates the ball's next position and velocity
    using basic physics and boundary collision handling.

    Gravity affects vertical velocity, while friction gradually
    reduces horizontal velocity. When the ball reaches a wall
    or the ground, its position is constrained to the boundary
    and its velocity is reversed and reduced using restitution.
    Small ground bounces are stopped to prevent continuous
    bouncing.

    @param ball The current ball state.
    @return The updated ball state after one game update. *)
(** Updates the ball's position and velocity under gravity,
    air resistance, ground friction, and boundary collisions. *)
let step (ball : t) =
  let on_ground =
    ball.y <= ground_y && ball.vy <= 0.
  in
  (* Ground friction is stronger than air resistance. *)
  let vx =
    if on_ground then ball.vx *. friction
    else ball.vx *. air_resistance
  in
  (* Stop very slow rolling completely. *)
  let vx =
    if on_ground && abs_float vx < min_speed then 0.
    else vx
  in
  (* Do not repeatedly apply gravity to a resting ball. *)
  let vy =
    if on_ground then 0.
    else ball.vy +. gravity
  in
  let x = ball.x +. vx in
  let y = ball.y +. vy in
  (* Horizontal boundary collisions. *)
  let x, vx =
    if x < min_x then
      (min_x, abs_float vx *. restitution)
    else if x > max_x then
      (max_x, -.abs_float vx *. restitution)
    else (x, vx)
  in
  (* Ground collision. *)
  let y, vy =
    if y < ground_y then
      let bounce = abs_float vy *. restitution in
      if bounce < min_bounce_speed then (ground_y, 0.)
      else (ground_y, bounce)
    else (y, vy)
  in

  { x; y; vx; vy }

(** [kick ~player_x ~player_vx ball] applies a simplified
    collision response when a player touches the ball.

    The ball is repositioned horizontally outside the player's
    body to prevent overlap. Its horizontal velocity is directed
    away from the player, with speed influenced by the player's
    movement and the ball's existing velocity. A small upward
    velocity is also applied.

    @param player_x The player's current horizontal position.
    @param player_vx The player's horizontal movement velocity.
    @param ball The ball state before the collision response.
    @return The ball state after applying the collision response. *)
let kick ~player_x ~player_vx ball =
  let direction =
    if ball.x < player_x then -1. else 1.
  in
  let speed =
  min 12. (max 5. (abs_float ball.vx +. abs_float player_vx +. 1.)) in
  { ball with
    x = player_x +. direction *. 38.1; 
    (*do not change this 38.1, it is calculated from player half-width, 
    ball radius plus a tinygap*)
    vx = direction *. speed; vy = max ball.vy 3.;}
  
(* Active kicking parameters. *)
let kick_speed = 18.
let kick_lift = 7.

(** [shoot ~player_x ~default_right ball] applies an active
    kick, sending the ball away from the player. *)
let shoot ~player_x ~default_right ball =
  let direction =
    if ball.x > player_x then 1.
    else if ball.x < player_x then -1.
    else if default_right then 1.
    else -1.
  in
  let distance =
    max 38.1 (abs_float (ball.x -. player_x)) in
  let x = player_x +. direction *. distance in
  { ball with
    x = max min_x (min max_x x);
    vx = direction *. kick_speed;
    vy = kick_lift;}

(** [rebound ~player_x ~player_y ~player_vx ball]
    produces a damped rebound after passive player contact. *)
(** Produces a damped rebound after passive player contact.
    Grounded balls roll, while airborne balls bounce. *)
let rebound ~player_x ~player_y ~player_vx (ball : t) =
  let direction =
    if ball.x > player_x then 1.
    else if ball.x < player_x then -1.
    else if ball.vx > 0. then -1.
    else if ball.vx < 0. then 1.
    else if player_vx < 0. then -1.
    else 1.
  in

  let incoming_speed =
    Float.sqrt
      (ball.vx *. ball.vx +. ball.vy *. ball.vy)
  in

  (* Separate the ball from the player's body. *)
  let x =
    max min_x
      (min max_x
         (player_x +. direction *. 38.1))
  in

  (* Determine whether the ball is on the ground. *)
  let on_ground =
    ball.y <= ground_y +. 0.5
    && abs_float ball.vy <= 0.65
  in

  (* Relative horizontal approach speed. *)
  let closing_speed =
    direction *. (player_vx -. ball.vx)
  in

  if on_ground then
    (* Ground collision: transfer horizontal momentum
       without launching the ball into the air. *)
    if closing_speed > 0.01 then
      let rolling_speed =
        min 7.
          (max 0.
             (direction *. player_vx
              +. closing_speed *. 0.35))
      in
      { x;
        y = ground_y;
        vx = direction *. rolling_speed;
        vy = 0.;}
    else
      { ball with x }

  else if ball.y > player_y +. 44.
        && (ball.x -. player_x) ** 2.
           +. (ball.y -. (player_y +. 44.)) ** 2.
           <= 38.1 ** 2.
  then
    (* Circular head collision. *)
    let head_y = player_y +. 44. in
    let dx = ball.x -. player_x in
    let dy = ball.y -. head_y in
    let distance = Float.sqrt (dx *. dx +. dy *. dy) in

    (* Calculate the outward collision normal. *)
    let nx = dx /. max 0.001 distance in
    let ny = dy /. max 0.001 distance in

  (* Check whether the ball is approaching the head. *)
    let normal_speed = (ball.vx -. player_vx) *. nx +. ball.vy *. ny in

  (* Redirect nearly vertical impacts slightly sideways
     to prevent the ball from balancing on the head. *)
    let nx, ny = if abs_float nx < 0.35 then let nx = direction *. 0.35 in
      (nx, Float.sqrt (1. -. nx *. nx))
    else (nx, ny) in
  (* Separate the ball from the head's collision surface. *)
    let x = max min_x (min max_x (player_x +. nx *. 38.2)) in
    let y = head_y +. ny *. 38.2 in

    if normal_speed <= 0.05 then
      (* Damped outward rebound. *)
      let speed = min 7. (max 1.5 (incoming_speed *. 0.45)) in
    {x;
      y;
      vx = nx *. speed;
      vy = ny *. speed;}
  else
    (* Already moving away: do not bounce again. *)
    { ball with x; y }

  else if closing_speed > 0.01 || ball.vy < -0.2 then
    (* Airborne body collision: damped parabolic rebound. *)
    let rebound_speed =
      min 7.
        (incoming_speed *. 0.45
         +. abs_float player_vx *. 0.25)
    in
    {
      ball with
      x;
      vx = direction *. rebound_speed *. 0.8;
      vy = rebound_speed *. 0.6;
    }

  else
    { ball with x }

(** Reduces the ball's velocity without assigning possession. *)
let dampen (ball : t) =
  {
    ball with
    vx = ball.vx *. 0.3;
    vy = ball.vy *. 0.3;
  }

(** Attaches the ball to one side of a player and
    removes its independent velocity. *)
let attach ~player_x ~player_y ~side (ball : t) =
  let offset = 42. in
  let target_x = player_x +. side *. offset in
  (* Move the ball to the opposite side if it would
     otherwise be outside the field. *)
  let x =
    if target_x < min_x || target_x > max_x then
      player_x -. side *. offset
    else target_x
  in
  {
    x = max min_x (min max_x x);
    y = max ground_y (player_y -. 8.);
    vx = 0.;
    vy = 0.;
  }