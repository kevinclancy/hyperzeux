open Property
open Sandbox

(** A music player that doesn't make a sound *)
module Silence : MusicPlayer.S = struct
  type song = unit
  let start (_ : string) : song option = None
  let update () : unit = ()
  let set_volume () (_ : float) : unit = ()
  let stop () : unit = ()
end

(** Keeps track of what is playing, without making a sound *)
module Recorder = struct
  type song = string

  let playing : song list ref = ref []
  let volume : float ref = ref 1.

  let start (filename : string) : song option =
    if filename = "missing.mp3" then None
    else begin
      playing := filename :: !playing;
      volume := 1.;
      Some filename
    end

  let update (song : song) : unit = check_true "is playing" (List.mem song !playing)
  let set_volume (_ : song) (v : float) : unit = volume := v
  let stop (song : song) : unit = playing := List.filter (fun s -> s <> song) !playing
end

let start_dj (script : Agent.context -> unit) : Board.t =
  Recorder.playing := [];
  let maestro = Maestro.ambient_agent_class (module Recorder) in
  start [ { bundle with agent_classes = [ scripted "dj" script ] ; ambient_agent_classes = [ maestro ] } ]
    (blueprint [ ('A', "dj") ] [ "A" ] ~ambient_agents:[ "Maestro" ])

let check_playing (songs : string list) : unit =
  Alcotest.(check (list string)) "playing" songs !Recorder.playing

let cases : unit Alcotest.test_case list = [
  example "starting, replacing, and stopping songs" (fun () ->
    let board = start_dj (fun { board ; _ } ->
      Music.play board "a.mp3";
      Script.wait 10;
      Music.play board "b.mp3";
      Script.wait 10;
      Music.stop board
    ) in
    run board 5;
    check_playing [ "a.mp3" ];
    run board 10;
    check_playing [ "b.mp3" ];
    run board 10;
    check_playing []
  ) ;

  example "fading in and out" (fun () ->
    let board = start_dj (fun { board ; _ } ->
      Music.play board "a.mp3" ~fade_in:1.;
      Script.wait_seconds 2.;
      Music.fade_out board 1.
    ) in
    run board 2;
    Alcotest.(check (float 0.05)) "starts silent" 0. !Recorder.volume;
    run board 30;
    Alcotest.(check (float 0.05)) "halfway in" 0.5 !Recorder.volume;
    run board 60;
    Alcotest.(check (float 0.)) "full volume" 1. !Recorder.volume;
    run board 60;
    Alcotest.(check (float 0.05)) "halfway out" 0.5 !Recorder.volume;
    run board 60;
    check_playing []
  ) ;

  example "missing files are tolerated" (fun () ->
    let board = start_dj (fun { board ; _ } ->
      Music.play board "missing.mp3";
      Script.wait 5;
      Music.play board "a.mp3"
    ) in
    run board 10;
    check_playing [ "a.mp3" ]
  ) ;

  example "the music stops when the game does" (fun () ->
    let board = start_dj (fun { board ; _ } -> Music.play board "a.mp3") in
    run board 5;
    check_playing [ "a.mp3" ];
    Board.stop board;
    check_playing []
  )
]
