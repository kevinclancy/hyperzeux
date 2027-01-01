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
