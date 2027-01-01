open Property
open Sandbox

let start_speaker (script : Agent.context -> unit) : Board.t =
  let bp = blueprint [ ('A', "speaker") ] [ "A...." ] in
  let blank : TileGrid.tile = { object_name = "empty" ; color = Color.white } in
  Blueprint.add_layer bp SpeechCamera.layer (TileGrid.create ~width:10 ~height:5 blank);
  let region (top : int) (bottom : int) : Region.t = {
    description = "" ;
    components = Common.StringMap.singleton "0" ({ layer = SpeechCamera.layer ; left = 0 ; right = 9 ; top ; bottom } : Region.component)
  } in
  Blueprint.add_region bp SpeechCamera.name_region (region 0 0);
  Blueprint.add_region bp SpeechCamera.text_region (region 1 4);
  start [ GlobalBundle.create (module MaestroTest.Silence) ; { (Bundle.empty "test") with agent_classes = [ scripted "speaker" script ] } ] bp

let text (board : Board.t) (row : int) (length : int) : string list =
  List.init length (fun x -> (TileGrid.get (Board.tiles board SpeechCamera.layer) { x ; y = row }).object_name)

let spell (s : string) : string list =
  List.map AsciiFont.object_for_char (List.of_seq (String.to_seq s))

let is_visible (board : Board.t) : bool =
  List.exists (fun (v : CameraAgent.viewport) -> v.layer = SpeechCamera.layer) (Board.viewports board)

let cases : unit Alcotest.test_case list = [
  example "a conversation" (fun () ->
    let finished = ref false in
    let board = start_speaker (fun context ->
      Speech.say_as context [ "hi" ; "there" ];
      Speech.say context.board [ "bye" ];
      Speech.close context.board;
      finished := true
    ) in
    check_true "nothing yet" (not (is_visible board));
    run board 10;
    check_true "visible" (is_visible board);
    Alcotest.(check (list string)) "first line" (spell "hi" @ [ "empty" ]) (text board 1 3);
    Alcotest.(check (list string)) "second line" (spell "there") (text board 2 5);
    Alcotest.(check (list string)) "speaker" (spell "A" @ [ "double_line_xexw" ]) (text board 0 2);
    Board.step board [ Pressed Space ; Released Space ];
    run board 10;
    Alcotest.(check (list string)) "next line" (spell "bye") (text board 1 3);
    Alcotest.(check (list string)) "the old text is gone" [ "empty" ; "empty" ] (text board 2 2);
    Alcotest.(check (list string)) "no speaker" [ "double_line_xexw" ] (text board 0 1);
    check_true "waiting" (not !finished);
    Board.step board [ Pressed Space ; Released Space ];
    run board 10;
    check_true "finished" !finished;
    check_true "closed" (not (is_visible board))
  )
]
