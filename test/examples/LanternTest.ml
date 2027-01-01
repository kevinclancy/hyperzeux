(** Plays through the lantern game *)

open Hyperzeux
open Lantern
open Test_support

let check_state (pilot : Pilot.t) (name : string) (expected : string) : unit =
  Alcotest.(check string) (Printf.sprintf "%s's state" name) expected (Pilot.state pilot name)

let wait_for_state (pilot : Pilot.t) (name : string) (expected : string) : unit =
  Pilot.wait_for pilot (Printf.sprintf "%s enters %s" name expected) (fun () -> Pilot.state pilot name = expected)

let check_gate (pilot : Pilot.t) (expected : bool) : unit =
  Pilot.run pilot 5;
  let is_open = Pilot.is_open pilot (Walkthrough.corner Grove.gate) in
  Alcotest.(check bool) "is the gate open?" expected is_open

let test_gate () : unit =
  let pilot = Walkthrough.start 1 in
  let plate = Walkthrough.corner "grove plate" in
  Pilot.read_speech pilot;
  check_gate pilot false;
  (* The player's own weight is enough to hold it open *)
  Pilot.walk_to pilot plate.x plate.y;
  check_gate pilot true;
  Pilot.tap pilot Up;
  check_gate pilot false;
  Walkthrough.open_grove pilot;
  check_gate pilot true;
  (* The lever sends the boulder home *)
  let lever = (Pilot.position pilot "Lever").cell in
  Pilot.walk_to pilot (lever.x - 1) lever.y;
  Pilot.tap pilot Right;
  Pilot.wait_for pilot "the boulder returns" (fun () ->
    (Pilot.position pilot "Boulder").cell = Walkthrough.waypoint Boulder.home
  );
  check_gate pilot false;
  Board.stop pilot.board

let cases : unit Alcotest.test_case list = [
  Property.example "the board on disk is up to date" (fun () ->
    let on_disk = In_channel.with_open_bin "../../examples/lantern/lantern.board" In_channel.input_all in
    Property.check_true "run examples/lantern/make_board.exe"
      (String.equal on_disk (BoardFile.encode (World.create ())))
  ) ;

  Property.example "the game can be won" (fun () ->
    List.iter (fun seed ->
      let pilot = Walkthrough.start seed in
      Walkthrough.win pilot;
      Property.check_true "the quest is finished" (Pilot.mentions pilot Hud.layer "The lantern is lit!");
      Pilot.wait_for pilot "the elder thanks the player" (fun () ->
        Pilot.mentions pilot SpeechCamera.layer "Thank you, traveler."
      );
      Pilot.read_speech pilot;
      Property.check_true "the end" (Pilot.mentions pilot SpeechCamera.layer "T H E   E N D");
      Pilot.run pilot 10;
      check_state pilot "Elder" "Waiting";
      Board.stop pilot.board
    ) [ 1 ; 2 ]
  ) ;

  Property.example "the goblin scatters fireflies" (fun () ->
    let pilot = Walkthrough.start 1 in
    Pilot.read_speech pilot;
    Walkthrough.catch pilot "Ember";
    (* Step into the goblin's woods, and stand still until he arrives *)
    Pilot.walk_to pilot ((Walkthrough.corner Goblin.territory).x - 1) 7;
    check_state pilot "Goblin" "Patrolling";
    Pilot.tap pilot Right;
    check_state pilot "Goblin" "Chasing";
    check_state pilot "Ember" "Following";
    wait_for_state pilot "Goblin" "Gloating";
    Pilot.run pilot 5;
    check_state pilot "Ember" "Fleeing";
    wait_for_state pilot "Ember" "Wandering";
    wait_for_state pilot "Goblin" "Patrolling";
    Board.stop pilot.board
  ) ;

  Property.example "the goblin gives up when the player leaves his woods" (fun () ->
    let pilot = Walkthrough.start 1 in
    Pilot.read_speech pilot;
    Pilot.walk_to pilot ((Walkthrough.corner Goblin.territory).x - 1) 7;
    Pilot.tap pilot Right;
    check_state pilot "Goblin" "Chasing";
    Pilot.tap pilot Left;
    check_state pilot "Goblin" "Patrolling";
    Board.stop pilot.board
  ) ;

  Property.example "the gate is open for as long as something is on the plate" test_gate ;

  Property.example "the player can't walk while somebody is speaking" (fun () ->
    let pilot = Walkthrough.start 1 in
    let cell () : Cell.t = (Pilot.position pilot Player.agent_name).cell in
    let check_stuck () : unit =
      (* Try tapping each arrow key, and then holding each of them down *)
      let before = cell () in
      List.iter (Pilot.press_toward pilot) Direction.all;
      List.iter (fun (key : Key.t) ->
        Board.step pilot.board [ Pressed key ];
        Pilot.run pilot 30;
        Property.check_true "the player stays put" (cell () = before);
        Board.step pilot.board [ Released key ]
      ) [ Up ; Right ; Down ; Left ];
      Property.check_true "the box is still open" (Pilot.speaking pilot);
      Pilot.read_speech pilot;
      Pilot.run pilot 30;
      Property.check_true "the key presses are forgotten" (cell () = before);
      check_state pilot Player.agent_name "Walking"
    in
    Pilot.wait_for pilot "the introduction" (fun () -> Pilot.speaking pilot);
    check_stuck ();
    let elder = (Pilot.position pilot "Elder").cell in
    Pilot.walk_to pilot elder.x (elder.y + 1);
    Pilot.tap pilot Up;
    Pilot.wait_for pilot "the elder speaks" (fun () -> Pilot.speaking pilot);
    check_stuck ();
    (* A key that's still held down when the box closes takes effect *)
    Pilot.tap pilot Up;
    Pilot.wait_for pilot "the elder speaks again" (fun () -> Pilot.speaking pilot);
    Board.step pilot.board [ Pressed Down ];
    Pilot.read_speech pilot;
    Pilot.run pilot 30;
    Property.check_true "the player walks away" ((cell ()).y > elder.y + 1);
    Board.stop pilot.board
  ) ;

  Property.example "the elder's advice depends on the player's progress" (fun () ->
    let pilot = Walkthrough.start 1 in
    Pilot.read_speech pilot;
    let consult (phrase : string) : unit =
      let elder = (Pilot.position pilot "Elder").cell in
      Pilot.walk_to pilot elder.x (elder.y + 1);
      Pilot.tap pilot Up;
      Pilot.wait_for pilot "the elder speaks" (fun () -> Pilot.speaking pilot);
      Property.check_true phrase (Pilot.mentions pilot SpeechCamera.layer phrase);
      Pilot.read_speech pilot
    in
    consult "Three fireflies once lived";
    Walkthrough.deliver pilot "Ember";
    Property.check_true "the display is updated" (Pilot.mentions pilot Hud.layer "Fireflies: 1 of 3");
    consult "One is home!";
    Board.stop pilot.board
  )
]
