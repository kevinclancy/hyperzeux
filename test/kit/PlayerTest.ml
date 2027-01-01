open Property
open Sandbox

let start_player () : Board.t =
  start [ { bundle with agent_classes = [ Player.agent_class ] } ]
    (blueprint [ ('P', "player") ] [ "P" ^ String.make 50 '.' ; String.make 51 '.' ])

let cases : unit Alcotest.test_case list = [
  example "a quick tap moves the player by one cell" (fun () ->
    let board = start_player () in
    Board.step board [ Pressed Right ; Released Right ];
    run board 60;
    Alcotest.check coordinates "one step" (1, 0) (cell board "P")
  ) ;

  example "holding a key keeps the player moving until it is released" (fun () ->
    let board = start_player () in
    Board.step board [ Pressed Right ];
    run board 60;
    let x, _ = cell board "P" in
    check_true "about eight cells per second" (8 <= x && x <= 9);
    Board.step board [ Released Right ];
    run board 60;
    check_true "stopped" (fst (cell board "P") <= x + 1)
  ) ;

  example "the most recently pressed key wins, and releasing it returns to the other" (fun () ->
    let board = start_player () in
    Board.step board [ Pressed Right ];
    run board 30;
    Board.step board [ Pressed Down ];
    run board 30;
    Alcotest.(check int) "went down" 1 (snd (cell board "P"));
    let x, _ = cell board "P" in
    Board.step board [ Released Down ];
    run board 30;
    check_true "resumed going right" (fst (cell board "P") > x + 1)
  )
]
