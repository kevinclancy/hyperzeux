(** Plays through the demo without opening a window. This also serves as an example of how to test a game. *)

open Hyperzeux
open Test_support

let screen_size : Vec2.t = { x = 1600. ; y = 900. }

let start (blueprint : Blueprint.t) : Board.t =
  match Board.create ~seed:1 ~screen_size (Catalog.of_bundles Big_board.BigBoard.bundles) blueprint with
  | Ok board -> board
  | Error problems -> Alcotest.fail (String.concat "\n" problems)

let speech_is_visible (board : Board.t) : bool =
  List.exists (fun (v : CameraAgent.viewport) -> String.equal v.layer SpeechCamera.layer) (Board.viewports board)

let wait_for (board : Board.t) (description : string) (condition : unit -> bool) : unit =
  (** Advances [board] until [condition ()] is true. Fails if it takes more than a minute of game time. *)
  let rec loop (ticks : int) : unit =
    if not (condition ()) then
      if ticks = 0 then Alcotest.fail (Printf.sprintf "timed out while waiting for this: %s" description)
      else begin
        Board.step board [];
        loop (ticks - 1)
      end
  in
  loop (60 * Config.ticks_per_second)

let press_space (board : Board.t) : unit =
  Board.step board [ Pressed Space ; Released Space ];
  Sandbox.run board 5

let cases : unit Alcotest.test_case list = [
  Property.example "the board on disk can be played" (fun () ->
    match BoardFile.load "../../demo/starter.board" with
    | Ok blueprint -> Sandbox.run (start blueprint) 100
    | Error reason -> Alcotest.fail reason
  ) ;

  Property.example "the cutscene plays from start to finish" (fun () ->
    let board = start (Big_board.StarterBoard.create ()) in
    let ruffian_state () : string = Board.state_name board "Ruffian" in
    Sandbox.run board 60;
    Alcotest.(check string) "initially" "Patrolling" (ruffian_state ());

    Board.step board [ Pressed Right ];
    wait_for board "the cutscene begins" (fun () -> speech_is_visible board);
    Board.step board [ Released Right ];
    Alcotest.(check string) "during the cutscene" "Acquired" (ruffian_state ());

    press_space board;
    Property.check_true "the ruffian speaks" (speech_is_visible board);
    press_space board;
    Property.check_true "the ruffian stops speaking" (not (speech_is_visible board));
    wait_for board "the ruffian reaches the plant" (fun () -> Sandbox.cell board "Ruffian" = (59, 10));
    wait_for board "the narrator speaks" (fun () -> speech_is_visible board);
    press_space board;
    wait_for board "the ruffian is released" (fun () -> ruffian_state () = "Patrolling");

    let x, _ = Sandbox.cell board Player.agent_name in
    Board.step board [ Pressed Right ];
    Sandbox.run board 60;
    Property.check_true "the player can still walk" (fst (Sandbox.cell board Player.agent_name) > x);
    Property.check_true "the cutscene doesn't repeat" (not (speech_is_visible board));
    Board.stop board
  ) ;

  Property.example "bumping into the ruffian frightens him" (fun () ->
    let blueprint = Big_board.StarterBoard.create () in
    (* Stand right above the ruffian, who begins by walking north *)
    Blueprint.add_agent blueprint {
      name = "bystander" ; agent_class = "player" ; color = Color.white ;
      position = Position.make WorldCamera.layer 73 13 ; speed = None
    };
    let board = start blueprint in
    Sandbox.run board 5;
    Board.step board [ Pressed Down ; Released Down ];
    wait_for board "the ruffian freaks out" (fun () -> Board.state_name board "Ruffian" = "FreakingOut");
    wait_for board "the ruffian reaches the plant" (fun () -> Sandbox.cell board "Ruffian" = (59, 10));
    Board.step board [ Pressed Up ];
    Alcotest.(check string) "calms down" "Patrolling" (Board.state_name board "Ruffian")
  )
]

let () = Alcotest.run "demo" [ ("demo", cases) ]
