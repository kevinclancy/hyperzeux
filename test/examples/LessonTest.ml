(** Checks that the book's lessons behave the way that the book says they do *)

open Hyperzeux
open Lessons
open Test_support

let start (name : string) : Pilot.t =
  let lesson = Option.get (Contents.find name) in
  Pilot.start lesson.bundles (lesson.board ())

let cell (pilot : Pilot.t) (name : string) : int * int =
  let { x ; y } : Cell.t = (Pilot.position pilot name).cell in
  (x, y)

let color (pilot : Pilot.t) (name : string) : Color.t =
  Puppet.get_color (Pilot.puppet pilot name)

let check_cell (pilot : Pilot.t) (name : string) (expected : int * int) : unit =
  Alcotest.check Sandbox.coordinates (Printf.sprintf "%s's position" name) expected (cell pilot name)

let columns (pilot : Pilot.t) (names : string list) : int list =
  List.map (fun name -> fst (cell pilot name)) names

let cases : unit Alcotest.test_case list = [
  Property.example "every board on disk is up to date and can be played" (fun () ->
    List.iter (fun (lesson : Contents.lesson) ->
      let blueprint = lesson.board () in
      let on_disk = In_channel.with_open_bin ("../../" ^ Contents.board_file lesson) In_channel.input_all in
      Property.check_true ("run examples/book/make_boards.exe to update " ^ lesson.name)
        (String.equal on_disk (BoardFile.encode blueprint));
      let pilot = Pilot.start lesson.bundles blueprint in
      Pilot.run pilot 600;
      Board.stop pilot.board
    ) Contents.lessons
  ) ;

  Property.example "robots: the sentry goes back and forth" (fun () ->
    let pilot = start "robots" in
    let x, y = cell pilot "sentry" in
    Pilot.wait_for pilot "the sentry reaches the end" (fun () -> cell pilot "sentry" = (x + 6, y));
    Pilot.wait_for pilot "the sentry returns" (fun () -> cell pilot "sentry" = (x, y))
  ) ;

  Property.example "robots: the dancer ends up where it started" (fun () ->
    let pilot = start "robots" in
    let start = cell pilot "dancer" in
    Pilot.run pilot 60;
    Property.check_true "it has moved" (cell pilot "dancer" <> start);
    Pilot.run pilot 1200;
    check_cell pilot "dancer" start
  ) ;

  Property.example "grump: the third bump is one too many" (fun () ->
    let pilot = start "grump" in
    let bump () : unit =
      let x, y = cell pilot "Mr. Grump" in
      Pilot.walk_to pilot (x - 1) y;
      Pilot.tap pilot Right
    in
    let check_state (expected : string) : unit =
      Alcotest.(check string) "state" expected (Pilot.state pilot "Mr. Grump")
    in
    for _ = 1 to 2 do
      bump ();
      check_state "Grumbling";
      Pilot.run pilot 70;
      check_state "Dozing"
    done;
    bump ();
    check_state "Leaving";
    Pilot.read_speech pilot;
    Pilot.wait_for pilot "he gets some peace and quiet" (fun () -> cell pilot "Mr. Grump" = (22, 3))
  ) ;

  Property.example "hopper: one step per key press" (fun () ->
    let pilot = start "hopper" in
    let x, y = cell pilot "player" in
    Board.step pilot.board [ Pressed Right ];
    Pilot.run pilot 60;
    (* Holding the key doesn't make any difference *)
    check_cell pilot "player" (x + 1, y)
  ) ;

  Property.example "courier: visits every waypoint" (fun () ->
    let pilot = start "courier" in
    List.iter (fun goal ->
      Pilot.wait_for pilot "the courier arrives" (fun () -> cell pilot "courier" = goal)
    ) [ (3, 2) ; (24, 3) ; (21, 7) ; (3, 2) ]
  ) ;

  Property.example "conga: the line stretches out" (fun () ->
    let pilot = start "conga" in
    let marchers = [ "1" ; "2" ; "3" ; "4" ; "5" ] in
    Alcotest.(check (list int)) "initially" [ 3 ; 4 ; 5 ; 6 ; 7 ] (columns pilot marchers);
    (* Agents of speed 0.5 act on every twelfth tick *)
    let after_steps (n : int) : int list =
      Pilot.run pilot (12 * n);
      columns pilot marchers
    in
    Alcotest.(check (list int)) "after 1 step" [ 3 ; 4 ; 5 ; 6 ; 8 ] (after_steps 1);
    Alcotest.(check (list int)) "after 2 steps" [ 3 ; 4 ; 5 ; 7 ; 9 ] (after_steps 1);
    Alcotest.(check (list int)) "after 3 steps" [ 3 ; 4 ; 6 ; 8 ; 10 ] (after_steps 1);
    Alcotest.(check (list int)) "after 4 steps" [ 3 ; 5 ; 7 ; 9 ; 11 ] (after_steps 1);
    Alcotest.(check (list int)) "after 5 steps" [ 4 ; 6 ; 8 ; 10 ; 12 ] (after_steps 1)
  ) ;

  Property.example "conga: either rival may win" (fun () ->
    let lesson = Option.get (Contents.find "conga") in
    let winner (seed : int) : string =
      let pilot = Pilot.start ~seed lesson.bundles (lesson.board ()) in
      Pilot.run pilot 13;
      if cell pilot "left" = (13, 4) then "left" else "right"
    in
    let winners = List.init 20 winner in
    Property.check_true "left sometimes wins" (List.mem "left" winners);
    Property.check_true "right sometimes wins" (List.mem "right" winners)
  ) ;

  Property.example "levers: the lamps and the meter respond" (fun () ->
    let pilot = start "levers" in
    let pull () : unit =
      let x, y = cell pilot "lever" in
      Pilot.walk_to pilot (x - 1) y;
      Pilot.tap pilot Right
    in
    pull ();
    Property.check_true "on" (Color.equal (color pilot "lamp 8") Color.yellow);
    pull ();
    Property.check_true "off" (Color.equal (color pilot "lamp 1") Levers.dark);
    pull ();
    let x, y = cell pilot "Inspector" in
    Pilot.walk_to pilot (x - 1) y;
    Pilot.tap pilot Right;
    Pilot.wait_for pilot "the inspector speaks" (fun () -> Pilot.speaking pilot);
    Property.check_true "the count" (Pilot.mentions pilot SpeechCamera.layer "pulled 3 times")
  ) ;

  Property.example "vault: the boulder opens the gate, and coins can be collected once" (fun () ->
    let pilot = start "vault" in
    let is_open () : bool = Pilot.is_open pilot { x = 18 ; y = 3 } in
    Property.check_true "closed" (not (is_open ()));
    let x, y = cell pilot "boulder" in
    Pilot.walk_to pilot (x - 1) y;
    for _ = x to 13 do
      Pilot.tap pilot Right;
      Pilot.tap pilot Right
    done;
    check_cell pilot "boulder" (14, 3);
    Pilot.walk_to pilot 14 2;
    for _ = 3 to 4 do
      Pilot.tap pilot Down;
      Pilot.tap pilot Down
    done;
    check_cell pilot "boulder" (14, 5);
    Pilot.run pilot 5;
    Property.check_true "open" (is_open ());
    let coins () : int =
      let count = ref 0 in
      TileGrid.iter (Board.tiles pilot.board WorldCamera.layer) (fun _ tile -> if tile.object_name = "coin" then incr count);
      !count
    in
    Alcotest.(check int) "coins to begin with" 3 (coins ());
    Pilot.walk_to pilot 21 2;
    Pilot.run pilot 5;
    Alcotest.(check int) "coins after collecting one" 2 (coins ())
  ) ;

  Property.example "gossip: the conversation ends" (fun () ->
    let pilot = start "gossip" in
    Pilot.walk_to pilot 28 4;
    Pilot.read_speech pilot;
    Property.check_true "the last line" (Pilot.mentions pilot SpeechCamera.layer "Nothing, as far as I can tell.")
  ) ;

  Property.example "minimap: Space toggles it" (fun () ->
    let pilot = start "minimap" in
    let count () : int = List.length (Board.viewports pilot.board) in
    Alcotest.(check int) "hidden" 1 (count ());
    Pilot.tap pilot Space;
    Alcotest.(check int) "shown" 2 (count ());
    Pilot.tap pilot Space;
    Alcotest.(check int) "hidden again" 1 (count ())
  )
]
