open Property
open Sandbox

let game (agent_classes : Agent.agent_class list) (bp : Blueprint.t) : Board.t =
  start [ { bundle with agent_classes } ] bp

let cases : unit Alcotest.test_case list = [
  example "walk keeps trying until it succeeds" (fun () ->
    let patient = scripted "patient" (fun { me ; _ } -> Walking.walk me East) in
    let guard = scripted "guard" (fun { me ; _ } -> Script.wait 20; Walking.walk me South) in
    let board = game [ patient ; guard ] (blueprint [ ('A', "patient") ; ('B', "guard") ] [ "AB" ; ".." ]) in
    run board 20;
    Alcotest.check coordinates "still waiting" (0, 0) (cell board "A");
    run board 5;
    Alcotest.check coordinates "got through" (1, 0) (cell board "A")
  ) ;

  example "walking turns to face the direction walked in, even if the way is blocked" (fun () ->
    let agent = scripted "agent" (fun { me ; _ } -> ignore (Walking.try_walk me West)) in
    let board = game [ agent ] (blueprint [ ('A', "agent") ] [ "A." ]) in
    run board 1;
    check_true "faces west" (Puppet.get_facing (puppet board "A") = West)
  ) ;

  example "walk_to finds its way around walls and other agents" (fun () ->
    let traveler = scripted "traveler" (fun context -> Walking.walk_to context "home") in
    let statue = scripted "statue" (fun _ -> ()) in
    let board = game [ traveler ; statue ]
      (blueprint [ ('A', "traveler") ; ('S', "statue") ] ~waypoints:[ ("home", pos 4 0) ]
        [ "A.S.." ;
          ".#.#." ;
          "....." ])
    in
    let ticks = run_until board (fun () -> cell board "A" = (4, 0)) in
    Alcotest.(check int) "took the shortest route" 8 ticks
  ) ;

  example "walk_to finds another route if its way becomes blocked" (fun () ->
    let traveler = scripted "traveler" (fun context -> Walking.walk_to context "home") in
    let blocker = scripted "blocker" (fun { me ; _ } -> Walking.walk me North) in
    let board = game [ traveler ; blocker ]
      (blueprint [ ('A', "traveler") ; ('B', "blocker") ] ~waypoints:[ ("home", pos 4 0) ]
        [ "A...." ;
          ".#B#." ;
          "....." ])
    in
    ignore (run_until ~limit:30 board (fun () -> cell board "A" = (4, 0)))
  ) ;

  example "walk_to waits if there is no route" (fun () ->
    let traveler = scripted "traveler" (fun context -> Walking.walk_to context "home") in
    let door = scripted "door" (fun { me ; _ } -> Script.wait 50; Walking.walk me South) in
    let board = game [ traveler ; door ]
      (blueprint [ ('A', "traveler") ; ('D', "door") ] ~waypoints:[ ("home", pos 2 0) ] [ "AD." ; "#.#" ]) in
    run board 50;
    Alcotest.check coordinates "waiting" (0, 0) (cell board "A");
    ignore (run_until ~limit:30 board (fun () -> cell board "A" = (2, 0)))
  ) ;

  example "a missing waypoint is explained" (fun () ->
    let traveler = scripted "traveler" (fun context -> Walking.walk_to context "nowhere") in
    let board = game [ traveler ] (blueprint [ ('A', "traveler") ] [ "A" ]) in
    match run board 1 with
    | () -> Alcotest.fail "nobody noticed"
    | exception e -> Alcotest.(check string) "message" "the board has no waypoint named \"nowhere\"" (Printexc.to_string e)
  )
]
