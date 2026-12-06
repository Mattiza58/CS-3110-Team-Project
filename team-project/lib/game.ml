(* Skeleton for now *)

(* Variant type representing goal location *)
type goal = Left_goal | Right_goal 

(* Takes type Ball.t from Ball module and uses position field to determine whether
ball has fully crossed goal line and is within vertical bounds of the goal; returns 
side of goal if goal has occurred or None otherwise *)
let detect_goal (ball : Ball.t) : goal option =
  let radius = Ball.radius in (* accesses constant ball radius from Ball module *)

  (* Checks top/bottom edges of ball are between crossbar + ground respectively *)
  let within_goal_height =
    ball.y -. radius >= -200.
    && ball.y +. radius <= -47.5
  in

  if not within_goal_height then None

  (* Checks if rightmost edge reaches/passed left goal line. Returns left goal if so. *)
  else if ball.x +. radius <= -450. then
    Some Left_goal

  (* Checks if rightmost edge reaches/passed left goal line. Returns right goal if so. *)
  else if ball.x -. radius >= 450. then
    Some Right_goal

  (* The ball has not entered either goal *)
  else
    None