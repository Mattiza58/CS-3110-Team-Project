open Playground


module Player = Team_project.Player
module Ball = Team_project.Ball
module Collision = Team_project.Collision
module Game = Team_project.Game
module Ball_control = Team_project.Ball_control

let () = Random.self_init ()


type side = P1 | P2


type phase = Main | Playing | End


type outcome = Red | Blue | Draw

type model = {
  p1_x : float;
  p2_x : float;
  p1_y : Player.vertical;
  p2_y : Player.vertical;
  p1_score : int;
  p2_score : int;
  ball : Ball.t;
  is_rotating : bool;
  ball_v : float;
  time_remaining : float;
  audio_muted: bool;
  game_phase : phase;
  paused : bool;
  space_down : bool;
  p1_charge : int;
  p2_charge : int;
}

let initial_state = {
 p1_x = -250.;
 p2_x = 250.;
 p1_y = Player.initial_y;
 p2_y = Player.initial_y;
 p1_score = 0;
 p2_score = 0;
 ball = Ball.initial;
 is_rotating = false;
 ball_v = 0.;
 time_remaining = 60.;
 audio_muted = false;
 game_phase = Main;
 paused = false;
 space_down = false;
  p1_charge = 0;
  p2_charge = 0;
}

(**[reset_game phase state] resets the game with phase as the new state*)
let reset_game phase state = {
 initial_state with game_phase = phase; audio_muted = state.audio_muted
}

(**[sector color radius degree] draws in a sector of a circle with the corresponding radius, color, radius*)
let sector color radius degree = (
let arc =
  List.init (int_of_float degree + 1) (fun i ->
    let theta = (float_of_int i *. 1.) *. Float.pi /. 180. in
    (radius *. Float.cos theta, radius *. Float.sin theta))
in
polygon color ((0., 0.) :: arc)
)

let sky_color = rgb 2 142 201
let field_color = rgb 63 155 11

let ball_shape = (group [
  circle white 20.;


  sector black 20. 30. |> rotate 75.;
  sector black 20. 30. |> rotate 135.;
  sector black 20. 30. |> rotate 219.;
  sector black 20. 30. |> rotate 15.;
  sector black 20. 30. |> rotate (-69.);
  circle white 15.;


  polygon black [
    (0., 9.);
    (8.5, 2.8);
    (5.3, -7.3);
    (-5.3, -7.3);
    (-8.5, 2.8)
  ];


  rectangle black 2. 14. |> move_up 13.;
  rectangle black 2. 13. |> move (-12.) 6. |> rotate 54.;
  rectangle black 2. 13. |> move (12.) 6. |> rotate (-54.);
  rectangle black 2. 13. |> move (-9.) (-11.) |> rotate 144.;
  rectangle black 2. 13. |> move (9.) (-11.) |> rotate (-144.);
]
)

(**[lights dx dy] draws a light sprite and moves horizontally by dx and vertically by dy*)
let lights dx dy= ( group [
rectangle (rgb 45 45 45) 145. 65.;
group (
  List.init 4 (fun row ->
    group (
      List.init 8 (fun col ->
      circle (rgb 20 20 20) 4.
      |> move (float col *. 18. -. 63.) (float row *. 14. -. 21.)
      )
    )
  )
);
] |> move dx dy
)

(**[scoreboard p1_score p2_score] draws a scoreboard sprites with corresponding scores for player 1 and 2*)
let scoreboard p1_score p2_score = ( group [
 rectangle (rgb 45 45 45 ) 325. 180.;
 rectangle (rgb 20 20 20) 60. 100. |> move_left 75.;
 rectangle (rgb 20 20 20) 60. 100. |> move_right 75.;
 words red "RED" |> move (75.) 70. |> scale 2.;
 words blue "BLUE" |> move (-75.) 70. |> scale 2.;
 (* Convert the integer scores into text for rendering. *)
 words white (string_of_int p1_score)
 |> scale 3.
 |> move_left 75.;


 words white (string_of_int p2_score)
 |> scale 3.
 |> move_right 75.;
 ] |> move_up 150.
)

(**[verti_net dx dy height width color] draws a vertical lines and moves horizontally by dx and vertically by dy*)
let verti_net dx dy height width color = (
 group (
 List.init 5 (fun i ->
   group [
   rectangle color width height
   |> move (dx +. float_of_int i *. 15.) dy;
   ]
 )
 );
)

(**[hori_net dx dy height width color] draws a horizontal lines and moves horizontally by dx and vertically by dy*)
let hori_net dx dy height width color = (
 group (
 List.init 7 (fun i ->
   group [
   rectangle color width height
   |> move dx (dy +. float_of_int i *. 25.);
   ]
 )
 );
)

let back_post = ( group [
 hori_net (-470.) (-185.) (2.) (100.) (rgb 230 245 230);
 rectangle (rgb 125 145 125) 20. 175. |> move (-425.) (-115.);


 hori_net (470.) (-185.) (2.) (100.) (rgb 230 245 230);
 rectangle (rgb 125 145 125) 20. 175. |> move (425.) (-115.);
 ]
)

let front_post = (group [
 verti_net (-510.) (-115.) (165.) (2.) white;
 hori_net (-490.) (-185.) (2.) (70.) white;
 rectangle (rgb 165 180 165) 20. 175. |> move (-450.) (-115.);
 rectangle (rgb 165 180 165) 85. 20. |> move (-457.5) (-37.5);


 verti_net (440.) (-115.) (165.) (2.) white;
 hori_net (490.) (-185.) (2.) (70.) white;
 rectangle (rgb 165 180 165) 20. 175. |> move (450.) (-115.);
 rectangle (rgb 165 180 165) 85. 20. |> move (457.5) (-37.5);
 ]
)

(**[cloud dx dy] draws a cloud sprite and moves horizontally by dx and vertically by dy*)
let cloud dx dy = (group [
 circle white 50.;
 circle white 30. |> move_left 40.;
 circle white 20. |> move_right 50.;
 rectangle sky_color 140. 100. |> move_down 50.;
] |> move dx dy
)

(**[choose_color ()] chooses a random color 10% of the time, red and blue 45% of the time*)
let choose_color () = (
let n = Random.int 100 in
if n < 45 then red
else if n < 90 then blue
else (
  let r, g, b= Random.int 256, Random.int 256, Random.int 256 in
  rgb r g b
)
)


(**[npc color dx dy cycle time] draws an npc sprite with the corresponding coordinates, color, and movement cycle*)
let npc color dx dy cycle time = (
group [
  circle (rgb 35 35 35) 10. |> move_down 10.;
  circle (rgb 245 228 154) 7. |> move_up 17.;
  rectangle color 13. 17.
]
|> move dx (dy +. (wave 0. 6. cycle time))
)

let crowd_colors = (
Array.init 100 (fun i ->
  choose_color ()
)
)

(**[make_crowd height] provides crowd information with a corresponding height, with 70% of row filled on average*)
let make_crowd height = (
 Array.init 35 (fun i ->
  let x = -480. +. float_of_int i *. 28. in
  let visible = Random.int 10 < 7 in
  let color = crowd_colors.(i) in
  let cycle = 1. +. Random.float 25. in
  (x, height, visible, color, cycle)
)
)

let back_crowd = make_crowd 15.
let front_crowd = make_crowd (-25.)

(**[crowd_row crowd time] draws a crowd based on the crowd information*)
let crowd_row crowd time = (
Array.to_list (Array.map (fun (x, y, visible, color, cycle) ->
  if visible then
    npc color x y cycle time
  else
    group []
) crowd)
)

(**[crowd_row height time] draws a crowd standing*)
let crowd_stand height time = (
group [
  rectangle (rgb 0 0 0) 1000. 95.;
  rectangle (rgb 105 105 105) 1000. 95. |> fade 0.4;
  group (crowd_row back_crowd time) |> fade 0.5;
  group (crowd_row front_crowd time) |> fade 0.5;
]
|> move 0. height
)

(**[player color side] draws a player sprite based on color and side*)
let player color side =
 group [
   rectangle color 36. 52.;
   circle (rgb 245 228 154) 18. |> move_up 44.;
   (circle black 3. |> if side = P1 then move 5. 46. else move (-5.) 46.);
 ]


(* Determine x-axis direction from keyboard input. *)
let direction left right =
 if left = right then Player.Stand
 else if left then Player.Left
 else Player.Right

 (**[shot_charge_bar color x charge] draws the shot charge bar sprite based on the charge and color*)
let shot_charge_bar color x charge =
  if charge = 0 then []
  else
    let width = 32. in
    let y = -219. in
    let fill = width *. Ball_control.charge_fraction charge in
    [ rectangle black (width +. 4.) 8. |> move x y;
      rectangle color fill 4. |> move (x -. (width -. fill) /. 2.) y ]

(**[format_time remaining] formats the time string*)
let format_time remaining =
 let total_seconds = int_of_float (ceil remaining) in
 let minutes = total_seconds / 60 in
 let seconds = total_seconds mod 60 in
 Printf.sprintf "%d:%02d" minutes seconds

(**[main_menu computer state] draws the main menu*)
let main_menu computer state = (
 [rectangle sky_color 1000. 600.;
 cloud (-400.) 180. |> scale 1.3;
  cloud (200.) 220.;
  rectangle (rgb 100 100 100) 1000. 300.
  |> move_down 50.;
  crowd_stand 0. computer.time;
  crowd_stand (-100.) computer.time;
  rectangle (rgb 200 200 200) 1000. 100.
  |> move_down 178.;
  lights (-350.) 120.;
  lights (350.) 120.;
  scoreboard 0 0;
  words white (format_time state.time_remaining)
  |> scale 2.
  |> move 0. 100.;
  back_post;
  rectangle field_color 1000. 100.
  |> move_down 250.;
  front_post;
  rectangle black 1000. 600.
  |> fade 0.8;
  rectangle (rgb 105 105 105) 500. 100.
  |> fade 0.5
  |> move_up 180.;
  words white "Caml League 🐫 ⚽️"
  |> scale 5.
  |> move_up 180.;
  rectangle (rgb 105 105 105) 500. 360.
  |> fade 0.5
  |> move_down 70.;
  group
   [words green "Controls: ";
   words white "Movement: WAD | Right/Left/Up Arrow Keys"
   |> move_down 22.;
   words white "Kick: S | Down Arrow"
   |> move_down 44.;
   words white "Reset Ball: Hold R + E"
   |> move_down 66.;
   words white "Mute: M"
   |> move_down 88.;
   ]
   |> scale 2.
   |> move_up 85.;
   words red "PRESS SPACE TO PLAY"
   |> scale 3.
   |> move_down 220.;
   player red P2
   |> scale 3.
   |> move (350.) (-50.);
   player blue P1
   |> scale 3.
   |> move (-350.) (-50.);
]
)

(**[trophy dx dy] draws a trophy sprite and moves horizontally by dx and vertically by dy*)
let trophy dx dy= (
 group
 [
 sector yellow 20. 180.
 |> move_up 5.
 |> rotate 90.;
 sector yellow 20. 180.
 |> move_up 5.
 |> rotate (-90.);
 rectangle yellow 25. 75.;
 circle yellow 25.
 |> move_up (20.);
 sector yellow 15. 180.
 |> move_down (40.);
 rectangle yellow 30. 15.
 |> move_down (45.)
 ]
)

(**[end_menu computer state] draws the end menu*)
let end_menu computer state = (
 let p1_score = state.p1_score in
 let p2_score = state.p2_score in
 let winner_pos = (0., -45.) in
 let loser_pos_1 = (-200., -110.) in
 let loser_pos_2 = (200., -110.) in
 let outcome = (
   if p1_score > p2_score then Blue
   else if p1_score < p2_score then Red
   else Draw
 ) in
[
  rectangle sky_color 1000. 600.;
   cloud (-400.) 180. |> scale 1.3;
  cloud (200.) 220.;
  rectangle (rgb 100 100 100) 1000. 300.
  |> move_down 50.;
  crowd_stand 0. computer.time;
  crowd_stand (-100.) computer.time;
  rectangle (rgb 200 200 200) 1000. 100.
  |> move_down 178.;
  lights (-350.) 120.;
  lights (350.) 120.;
  scoreboard p1_score p2_score;
  rectangle white 1000. 600.
  |> fade 0.3;
  back_post;
  rectangle field_color 1000. 100.
  |> move_down 250.;
  rectangle (rgb 155 175 175) 175. 150.
   |> move_down 160.;
   rectangle (rgb 155 175 175) 600. 100.
   |> move_down 195.;
  player red P2
  |> (if outcome = Red then move (fst winner_pos) (snd winner_pos)
 else move (fst loser_pos_2) (snd loser_pos_2))
 |> scale 2.;
  player blue P1
  |> (if outcome = Blue then move (fst winner_pos) (snd winner_pos)
 else move (fst loser_pos_1) (snd loser_pos_1))
 |> scale 2.;
  front_post;
  words white "Caml League 🐫 ⚽️"
  |> scale 3.
  |> move_up 270.;
  (if outcome = Red then words red "RED VICTORY!"
 else if outcome = Blue then words blue "BLUE VICTORY!"
 else words white "DRAW")
 |> scale 4.5
 |> move 0. (-195. +. (wave 0. 5. 2.0 computer.time));
 trophy 0. 0.
 |> (if outcome = Blue then move 45. ((snd winner_pos) +. 20. +. (wave 0. 10. 2.0 computer.time))
   else if outcome = Red then move (-45.) ((snd winner_pos) +. 20. +. (wave 0. 10. 2.0 computer.time))
   else move 0. (-35. +. (wave 0. 10. 2.0 computer.time))
   );
 words white "PRESS SPACE TO RESTART, ENTER FOR MAIN MENU"
 |> scale 2.5
 |> move_down (275.)
  ]
)


(**[game_scene computer state] draws the main playing scene*)
let game_scene computer state = (
 let p1_score = state.p1_score in
 let p2_score = state.p2_score in
[
  rectangle sky_color 1000. 600.;
   cloud (-400.) 180. |> scale 1.3;
  cloud (200.) 220.;
  rectangle (rgb 100 100 100) 1000. 300.
  |> move_down 50.;
  crowd_stand 0. computer.time;
  crowd_stand (-100.) computer.time;
  rectangle (rgb 200 200 200) 1000. 100.
  |> move_down 178.;
  lights (-350.) 120.;
  lights (350.) 120.;
  scoreboard p1_score p2_score;
  words white (format_time state.time_remaining)
  |> scale 2.
  |> move 0. 100.;
  back_post;
  rectangle field_color 1000. 100.
  |> move_down 250.;
  player red P2
  |> move state.p2_x state.p2_y.y;
  player blue P1
  |> move state.p1_x state.p1_y.y;
  ball_shape
  |> move state.ball.x state.ball.y
  |> rotate (if state.is_rotating then spin (Float.min 2. (32. /. state.ball_v)) computer.time else 0.);
  front_post;
  words white "Caml League 🐫 ⚽️"
  |> scale 3.
  |> move_up 270.;
  if state.paused then (
   group [rectangle black 1000. 600.
  |> fade 0.8;
  rectangle (rgb 105 105 105) 500. 100.
  |> fade 0.5
  |> move_up 180.;
  words white "PAUSED"
  |> scale 5.
  |> move_up 180.;
  rectangle (rgb 105 105 105) 500. 360.
  |> fade 0.5
  |> move_down 70.;
  group
   [words green "Controls: ";
   words white "Movement: WAD | Right/Left/Up Arrow Keys"
   |> move_down 22.;
   words white "Kick: S | Down Arrow"
   |> move_down 44.;
   words white "Reset Ball: Hold R + E"
   |> move_down 66.;
   words white "Mute: M"
   |> move_down 88.;
   ]
   |> scale 2.
   |> move_up 85.;
   words red "PRESS SPACE TO UNPAUSE"
   |> scale 3.
   |> move_down 220.;]
  )
 else (
  words white "PRESS SPACE TO PAUSE, BACKSPACE TO QUIT"
  |> scale 2.
  |> move (250.) (-250.);
 )
] @ shot_charge_bar blue state.p1_x state.p1_charge
 @ shot_charge_bar red state.p2_x state.p2_charge
)

(**[scene computer state] draws the correct scene depending on the game phase*)
let scene computer state = (
 match state.game_phase with
 | Main -> main_menu computer state
 | Playing -> game_scene computer state
 | End -> end_menu computer state
)


(* Check whether player touches the ball. *)

let do_collision ball player_x old_x player_y state =
  let touching = Collision.touches_player ~ball ~player_x  ~player_y
  in if touching then (if not (state.audio_muted) then Audio.play (Audio.blip); Ball.kick ~player_x ~player_vx:(player_x -. old_x) ball)
  else ball

(* A ref for if the "m" key was pressed - ethical programming :) *)
let m_was_down = ref false

(* Functionality for loading the background music once to prevent redownloading the song
each time a user unmutes the game*)
let background_music : Audio.sound option ref = ref None
let music_loading_started = ref false

let load_music_once () =
  if not !music_loading_started then (
    music_loading_started := true;

    Audio.fetch "/music.wav" (function
      | Some bytes ->
          background_music := Some (Audio.wav bytes)
      | None ->
          prerr_endline "Could not load background music")
  )


(**[update_helper computer state] updates the state specifically in the [Playing] phase*)
let update_helper computer state = (
(* Timer *)
let updated_time = state.time_remaining -. 1. /. 60. in
let time_remaining =
 if updated_time < 0. then
   0.
 else
   updated_time
in
 if time_remaining <= 0. then
   (* Preserve final scores + positions and stop ball rotation animation when match ends *)
   { state with time_remaining = 0.; is_rotating = false }
 else
  let keyboard = computer.keyboard in
  (* Accept uppercase letters when Shift is pressed. *)
  let letter_pressed key =
    Set_.mem key keyboard.keys
    || Set_.mem (String.uppercase_ascii key) keyboard.keys
  in
  let reset_pressed =
    letter_pressed "r" && letter_pressed "e"
  in
  (* Horizontal movement. *)
  let p1_direction =
    direction (letter_pressed "a") (letter_pressed "d")
  in
  let p2_direction =
    direction keyboard.kleft keyboard.kright
  in
  let p1_x = Player.move_x state.p1_x p1_direction in
  let p2_x = Player.move_x state.p2_x p2_direction in

  (* Jumping. *)
  let p1_y =
    Player.update_vertical
      ~jump_pressed:(letter_pressed "w") state.p1_y
  in
  let p2_y =
    Player.update_vertical
      ~jump_pressed:keyboard.kup state.p2_y
  in
  (* Player-player collisions. *)
  let p1_x, p2_x =
    Collision.resolve_players
      ~p1_x ~p1_y:p1_y.y
      ~p2_x ~p2_y:p2_y.y
  in
  let p1_charge, p1_shot =
    Ball_control.update_charge ~held:(letter_pressed "s") state.p1_charge
  in
  let p2_charge, p2_shot =
    Ball_control.update_charge ~held:keyboard.kdown state.p2_charge
  in


  (* Player information for the ball control module. *)
  let p1 : Ball_control.player =
    {
      x = p1_x;
      y = p1_y.y;
      previous_x = state.p1_x;
      shot_power = p1_shot;
    }
  in

  let p2 : Ball_control.player =
    {
      x = p2_x;
      y = p2_y.y;
      previous_x = state.p2_x;
      shot_power = p2_shot;
    }
  in
  

  (* Ball physics, collisions, kicking and possession. *)
  let play_blip () =
    if not state.audio_muted then Audio.play Audio.blip
  in
  let ball =
    if reset_pressed then
      { initial_state.ball with vx = 0.; vy = 0. }
    else
      Ball_control.update
        ~on_kick:play_blip
        ~on_collision:play_blip
        ~p1 ~p2 state.ball
  in

 (* Score *)
 let p1_score = state.p1_score in
 let p2_score = state.p2_score in


 let p1_score, p2_score, ball =
 match Game.detect_goal ball with
  | Some Game.Left_goal -> (if not (state.audio_muted) then Audio.play (Audio.powerup));
      (p1_score, p2_score + 1, Ball.initial)
  | Some Game.Right_goal -> (if not (state.audio_muted) then Audio.play (Audio.powerup));
      (p1_score + 1, p2_score, Ball.initial)
 | None ->
     (p1_score, p2_score, ball)
 in
 let is_rotating = abs_float ball.vy > 0. || abs_float ball.vx > 0.
 in
  let ball_v = Float.sqrt (ball.vx *. ball.vx +. ball.vy *. ball.vy) in
 {state with p1_x; p2_x; p1_y; p2_y; p1_score; p2_score; ball; is_rotating; ball_v; time_remaining; game_phase = Playing; paused = state.paused; space_down = keyboard.kspace;
    p1_charge;
    p2_charge;}
)

(**[update computer state] updates the state based on the corresponding game phase*)
let update computer state= (
 (* Process audio before phase handling so mute also works in menus and while paused.
    Music credits: 8BitUzz, https://www.youtube.com/watch?v=DiyirqRmeCY *)
 load_music_once ();
 let m_down = Set_.mem "m" computer.keyboard.keys in
 let m_pressed = m_down && not !m_was_down in
 m_was_down := m_down;
 let state = {
   state with
   audio_muted =
     if m_pressed then not state.audio_muted
     else state.audio_muted;
 } in
 (if state.audio_muted then
    Audio.stop "background"
  else
    match !background_music with
    | Some music -> Audio.loop "background" music
    | None -> ());
 let space_pressed =
   computer.keyboard.kspace && not state.space_down
 in
 match state.game_phase with
 | Main -> (
     if space_pressed then
       {(reset_game Playing state) with space_down = true}
     else
       { state with space_down = computer.keyboard.kspace }
 )
 | Playing -> (
     if state.paused then (
       if space_pressed then
         {
           state with
           paused = false;
           space_down = true;
         }
       else
         { state with space_down = computer.keyboard.kspace }
     )
     else if space_pressed then
       {
         state with
         paused = true;
         is_rotating = false;
         space_down = true;
       }
     else (
       let updated_state = update_helper computer state in
       if updated_state.time_remaining <= 0. || computer.keyboard.kbackspace then
         {
           updated_state with
           game_phase = End;
           is_rotating = false;
           paused = false;
         }
       else
         updated_state
     )
 )
 | End -> (
   if space_pressed then
     {(reset_game Playing state) with space_down = true}
   else if computer.keyboard.kenter then
     reset_game Main state
   else
     { state with space_down = computer.keyboard.kspace }
 )
)


(*is is a 1000 x 1000 canvas. *)
let () = Playground_platform.run_app (game scene update initial_state)


(* (0,0) -> Center
(-500, 500) -> Top Left
(500, 500) ->  Top Right
(-500, -500) -> Bottom Left
(500, -500) -> Bottom Right*)




