open OUnit2
open Team_project

let assert_float label expected actual =
  assert_equal ~msg:label ~cmp:(fun a b -> abs_float (a -. b) < 1e-9)
    ~printer:(Printf.sprintf "%.12g") expected actual

(* to run test suite, run "dune runtest" from team-project directory *)

module Ball = Team_project.Ball
module Collision = Team_project.Collision


let assert_vertical ~y ~vy ~jump_status (state : Player.vertical) =
  assert_float "player y" y state.y;
  assert_float "player vy" vy state.vy;
  assert_equal ~msg:"jump status" ~printer:string_of_bool jump_status
    state.jump_status

let horizontal_test (name, x, direction, expected) =
  name >:: fun _ -> assert_float "player x" expected (Player.move_x x direction)
  
(* Player Movement Tests *)

let player_tests =
  "Player movement" >::: [
    "horizontal" >::: List.map horizontal_test Player.[
      ("move left", 15.5, Left, 11.5);
      ("move right", -15.5, Right, -11.5);
      ("stand still", 23.5, Stand, 23.5);
      ("reach left boundary exactly", -478., Left, -482.);
      ("reach right boundary exactly", 478., Right, 482.);
      ("clamp left overshoot", -481., Left, -482.);
      ("clamp right overshoot", 481., Right, 482.);
      ("move inward from left boundary", -482., Right, -478.);
      ("move inward from right boundary", 482., Left, 478.);
    ];
    "hold outward at both boundaries" >:: (fun _ ->
      assert_float "left boundary" (-482.) (Player.move_x (-482.) Player.Left);
      assert_float "right boundary" 482. (Player.move_x 482. Player.Right));
    "standing clamps positions outside the field" >:: (fun _ ->
      assert_float "left overshoot" (-482.) (Player.move_x (-500.) Player.Stand);
      assert_float "right overshoot" 482. (Player.move_x 500. Player.Stand));
    "initial vertical state" >:: (fun _ ->
      assert_vertical ~y:(-175.) ~vy:0. ~jump_status:false Player.initial_y);
    "idle on ground" >:: (fun _ ->
      Player.update_vertical ~jump_pressed:false Player.initial_y
      |> assert_vertical ~y:(-175.) ~vy:0. ~jump_status:false);
    "jump applies gravity immediately" >:: (fun _ ->
      Player.update_vertical ~jump_pressed:true Player.initial_y
      |> assert_vertical ~y:(-166.45) ~vy:8.55 ~jump_status:true);
    "held jump keeps slowing ascent" >:: (fun _ ->
      let airborne = Player.update_vertical ~jump_pressed:true Player.initial_y in
      Player.update_vertical ~jump_pressed:true airborne
      |> assert_vertical ~y:(-158.35) ~vy:8.1 ~jump_status:true);
    "new press in midair does not jump" >:: (fun _ ->
      let airborne : Player.vertical = { y = -150.; vy = -2.; jump_status = false } in
      Player.update_vertical ~jump_pressed:true airborne
      |> assert_vertical ~y:(-152.45) ~vy:(-2.45) ~jump_status:true);
    "release during descent clears jump status" >:: (fun _ ->
      let airborne : Player.vertical = { y = -150.; vy = -2.; jump_status = true } in
      Player.update_vertical ~jump_pressed:false airborne
      |> assert_vertical ~y:(-152.45) ~vy:(-2.45) ~jump_status:false);
    "landing clamps position and resets velocity" >:: (fun _ ->
      let airborne : Player.vertical = { y = -174.; vy = -3.; jump_status = false } in
      Player.update_vertical ~jump_pressed:false airborne
      |> assert_vertical ~y:(-175.) ~vy:0. ~jump_status:false);
    "exact ground contact resets downward velocity" >:: (fun _ ->
      let airborne : Player.vertical = { y = -174.; vy = -0.55; jump_status = false } in
      Player.update_vertical ~jump_pressed:false airborne
      |> assert_vertical ~y:(-175.) ~vy:0. ~jump_status:false);
    "jump apex transitions into descent" >:: (fun _ ->
      let rising : Player.vertical = { y = -120.; vy = 0.45; jump_status = false } in
      let apex = Player.update_vertical ~jump_pressed:false rising in
      assert_vertical ~y:(-120.) ~vy:0. ~jump_status:false apex;
      Player.update_vertical ~jump_pressed:false apex
      |> assert_vertical ~y:(-120.45) ~vy:(-0.45) ~jump_status:false);
    "held key through landing requires release before another jump" >:: (fun _ ->
      let update = Player.update_vertical ~jump_pressed:true in
      let airborne = update Player.initial_y in
      let rec advance frames state =
        if frames = 0 then state else advance (frames - 1) (update state)
      in
      let landed = advance 60 airborne in
      assert_vertical ~y:(-175.) ~vy:0. ~jump_status:true landed;
      let released = Player.update_vertical ~jump_pressed:false landed in
      assert_vertical ~y:(-175.) ~vy:0. ~jump_status:false released;
      update released
      |> assert_vertical ~y:(-166.45) ~vy:8.55 ~jump_status:true);
  ]

let assert_ball ~x ~y ~vx ~vy (ball : Ball.t) =
  assert_float "ball x" x ball.x;
  assert_float "ball y" y ball.y;
  assert_float "ball vx" vx ball.vx;
  assert_float "ball vy" vy ball.vy

let ball_tests =
  "Ball physics" >::: [
    "initial state" >:: (fun _ ->
      assert_ball ~x:0. ~y:(-80.) ~vx:2.5 ~vy:0. Ball.initial);
    "ball radius" >:: (fun _ -> assert_float "radius" 20. Ball.radius);
    "first two steps accumulate gravity" >:: (fun _ ->
      let first = Ball.step Ball.initial in
      assert_ball ~x:2.5 ~y:(-80.35) ~vx:2.5 ~vy:(-0.35) first;
      Ball.step first
      |> assert_ball ~x:5. ~y:(-81.05) ~vx:2.5 ~vy:(-0.7));
    "leftward and upward movement" >:: (fun _ ->
      Ball.step { x = 10.; y = 20.; vx = -4.; vy = 3. }
      |> assert_ball ~x:6. ~y:22.65 ~vx:(-4.) ~vy:2.65);
    "right wall clamps and reverses horizontal velocity" >:: (fun _ ->
      let bounced = Ball.step { x = 478.; y = 20.; vx = 4.; vy = 1. } in
      assert_ball ~x:480. ~y:20.65 ~vx:(-3.) ~vy:0.65 bounced;
      Ball.step bounced |> assert_ball ~x:477. ~y:20.95 ~vx:(-3.) ~vy:0.3);
    "left wall clamps and reverses horizontal velocity" >:: (fun _ ->
      Ball.step { x = -478.; y = 20.; vx = -4.; vy = 1. }
      |> assert_ball ~x:(-480.) ~y:20.65 ~vx:3. ~vy:0.65);
    "exact wall contact keeps velocity until the next step" >:: (fun _ ->
      let contact = Ball.step { x = 476.; y = 20.; vx = 4.; vy = 0. } in
      assert_ball ~x:480. ~y:19.65 ~vx:4. ~vy:(-0.35) contact;
      Ball.step contact |> assert_ball ~x:480. ~y:18.95 ~vx:(-3.) ~vy:(-0.7));
    "ground bounce retains 75 percent of impact speed" >:: (fun _ ->
      let bounced = Ball.step { x = 10.; y = -178.; vx = 2.; vy = -7.65 } in
      assert_ball ~x:12. ~y:(-180.) ~vx:2. ~vy:6. bounced;
      Ball.step bounced |> assert_ball ~x:14. ~y:(-174.35) ~vx:2. ~vy:5.65);
    "exact ground contact keeps downward velocity until the next step" >:: (fun _ ->
      let contact = Ball.step { x = 0.; y = -176.; vx = 0.; vy = -3.65 } in
      assert_ball ~x:0. ~y:(-180.) ~vx:0. ~vy:(-4.) contact;
      Ball.step contact |> assert_ball ~x:0. ~y:(-180.) ~vx:0. ~vy:3.2625);
    "small bounce stops while horizontal motion continues" >:: (fun _ ->
      let settled = Ball.step { x = 10.; y = -179.5; vx = -2.; vy = -0.5 } in
      assert_ball ~x:8. ~y:(-180.) ~vx:(-2.) ~vy:0. settled;
      Ball.step settled |> assert_ball ~x:6. ~y:(-180.) ~vx:(-2.) ~vy:0.);
    "bounce cutoff stops only speeds strictly below one" >:: (fun _ ->
      let impact vy = Ball.step { x = 0.; y = -180.; vx = 0.; vy } in
      let cutoff_impact_velocity = 0.35 -. (1. /. 0.75) in
      impact (cutoff_impact_velocity +. 0.001)
      |> assert_ball ~x:0. ~y:(-180.) ~vx:0. ~vy:0.;
      impact cutoff_impact_velocity
      |> assert_ball ~x:0. ~y:(-180.) ~vx:0. ~vy:1.;
      impact (cutoff_impact_velocity -. 0.001)
      |> assert_ball ~x:0. ~y:(-180.) ~vx:0. ~vy:1.00075);
    "successive ground bounces lose height and settle" >:: (fun _ ->
      let rec advance frames (ball : Ball.t) peaks =
        if frames = 0 then ball, List.rev peaks
        else
          let next = Ball.step ball in
          let peaks = if ball.vy > 0. && next.vy <= 0. then ball.y :: peaks else peaks in
          advance (frames - 1) next peaks
      in
      let bounced = Ball.step { x = 0.; y = -179.; vx = 0.; vy = -7.65 } in
      let settled, peaks = advance 180 bounced [] in
      (match peaks with
      | first :: second :: rest ->
          let rec descending previous = function
            | [] -> ()
            | peak :: remaining ->
                assert_bool "each bounce peaks lower" (peak < previous);
                descending peak remaining
          in
          descending first (second :: rest)
      | _ -> assert_failure "expected at least two bounce peaks");
      assert_ball ~x:0. ~y:(-180.) ~vx:0. ~vy:0. settled);
    "wall and ground bounce on the same step" >:: (fun _ ->
      Ball.step { x = 479.; y = -179.; vx = 8.; vy = -7.65 }
      |> assert_ball ~x:480. ~y:(-180.) ~vx:(-6.) ~vy:6.);
    "kick right uses minimum speed and lift" >:: (fun _ ->
      Ball.kick ~player_x:10. ~player_vx:0. { x = 11.; y = 25.; vx = 0.; vy = -2. }
      |> assert_ball ~x:48.1 ~y:25. ~vx:5. ~vy:3.);
    "kick left combines speed magnitudes and preserves higher upward velocity" >:: (fun _ ->
      Ball.kick ~player_x:10. ~player_vx:(-4.) { x = 9.; y = 25.; vx = 6.; vy = 7. }
      |> assert_ball ~x:(-28.1) ~y:25. ~vx:(-11.) ~vy:7.);
    "kick at equal x goes right and reverses an incoming ball" >:: (fun _ ->
      Ball.kick ~player_x:(-10.) ~player_vx:2. { x = -10.; y = 25.; vx = -5.; vy = 3. }
      |> assert_ball ~x:28.1 ~y:25. ~vx:8. ~vy:3.);
  ]

(* Collision Tests*)

let test_overlap _ =
(* choose ball + player positions; ball is at x = 30 with default radius 20
    meaning its left edge is at x = 10; this should overlap with player, who
    is centered at x = 0, with a hitbox spanning from x = -18 to x = 18. *)
  let ball : Ball.t =
    { x = 30.; y = 0.; vx = 0.; vy = 0. }
  in

(* call function being tested; pass ball and player positions into touches_player *)
  let actual =
    Collision.touches_player
      ~ball
      ~player_x:0.
      ~player_y:0.
  in

(* compare the result with desired result (true) *)
  assert_equal
    ~printer:string_of_bool
    true
    actual


let collision_tests =
  "Collision detection" >::: [

    "body_overlap" >:: (fun _ ->
        (* choose ball + player positions; ball is at x = 30 with default radius 20
        meaning its left edge is at x = 10; this should overlap with player, who
        is centered at x = 0, with a hitbox spanning from x = -18 to x = 18. *)
        let ball : Ball.t =
          { x = 30.; y = 0.; vx = 0.; vy = 0. }
        in
        (* call function being tested; pass ball and player positions into touches_player *)
        let actual =
          Collision.touches_player
          ~ball
          ~player_x:0.
          ~player_y:0.
        in

        (* compare the result with desired result (true) *)
        assert_equal
          ~printer:string_of_bool
          true
          actual 
      
      );

      
    "head_collision" >:: (fun _ ->
      (* this test follows the same format as body_overlap, with the only
      difference being ball coordinates to test if head collisions register *)
        let ball : Ball.t = 
          { x = 0.; y = 75.; vx = 0.; vy = 0. }
        in

        let actual = 
          Collision.touches_player
          ~ball
          ~player_x:0.
          ~player_y:0.
        in

        assert_equal
          ~printer:string_of_bool
          true
          actual

    );

    "boundary touching" >:: (fun _ ->
      (* this test follows the same format as body_overlap and head_collision,
       with the only difference being ball coordinates to test collision
       registers when ball is tangent to player hitbox *)
        let ball : Ball.t = 
          { x = 38.; y = 0.; vx = 0.; vy = 0. }
        in

        let actual = 
          Collision.touches_player
          ~ball
          ~player_x:0.
          ~player_y:0.
        in

        assert_equal
          ~printer:string_of_bool
          true
          actual

    );


    "collision response" >:: (fun _ ->
      (* simple test to make sure ball is moving from kick function when
      collision occurs *)
      let ball : Ball.t =
        { x = 30.; y = 0.; vx = 0.; vy = 0. }
      in
      
      let actual = Ball.kick ~player_x:0. ~player_vx:0. ball in

      assert_bool "ball position shifts right" (actual.x > ball.x);
      assert_bool "ball velocity is to the right" (actual.vx > 0.)
    );
  ]


let charged_shot_tests =
  let module Control = Team_project.Ball_control in
  let rec hold ticks charge =
    if ticks = 0 then charge
    else
      let next, shot = Control.update_charge ~held:true charge in
      assert_equal None shot;
      hold (ticks - 1) next
  in
  let player x shot_power : Control.player =
    { x; y = -175.; previous_x = x; shot_power }
  in
  let ball_at x : Ball.t = { x; y = -180.; vx = 0.; vy = 0. } in
  let shoot_right ticks =
    let _, power = Control.update_charge ~held:false (hold ticks 0) in
    Control.update ~p1:(player 0. power) ~p2:(player 250. None) (ball_at 45.)
  in
  "Charged shots" >::: [
    "tap shoots at minimum speed and releases only once" >:: (fun _ ->
      let released = Control.update_charge ~held:false (hold 1 0) in
      assert_equal (0, Some 0.) released;
      assert_equal (0, None) (Control.update_charge ~held:false (fst released));
      shoot_right 1 |> assert_ball ~x:45. ~y:(-180.) ~vx:8. ~vy:10.);
    "partial charge scales horizontal speed while preserving lift" >:: (fun _ ->
      shoot_right 15
      |> assert_ball ~x:45. ~y:(-180.) ~vx:(8. +. 8. *. 14. /. 29.) ~vy:10.);
    "full and overlong charges shoot at the same maximum speed" >:: (fun _ ->
      shoot_right 30 |> assert_ball ~x:45. ~y:(-180.) ~vx:16. ~vy:10.;
      assert_equal (shoot_right 30) (shoot_right 90));
    "player two can release a charged shot to the left" >:: (fun _ ->
      let _, power = Control.update_charge ~held:false (hold 30 0) in
      Control.update ~p1:(player 250. None) ~p2:(player 0. power) (ball_at (-45.))
      |> assert_ball ~x:(-45.) ~y:(-180.) ~vx:(-16.) ~vy:10.);
    "releasing out of range does not shoot or carry over the charge" >:: (fun _ ->
      let charge, power = Control.update_charge ~held:false (hold 30 0) in
      let far_ball = ball_at 51. in
      let p2 = player 250. None in
      assert_equal (Ball.step far_ball) (Control.update ~p1:(player 0. power) ~p2 far_ball);
      let _, next_power = Control.update_charge ~held:false charge in
      let near_ball = ball_at 45. in
      assert_equal (Ball.step near_ball) (Control.update ~p1:(player 0. next_power) ~p2 near_ball));
  ]

let suite =
  "Caml League Tests" >::: [
    player_tests;
    ball_tests;
    collision_tests;
    charged_shot_tests;
  ]

let () = run_test_tt_main suite
