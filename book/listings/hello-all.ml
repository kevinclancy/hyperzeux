open Hyperzeux

let greeter : Agent.agent_class =
  BumpBot.create "greeter" (Still "global/characters/person_south_recon.png") Color.yellow
    (fun context _ ->
      Speech.say_as context [ "Hello, stranger!" ; "Nice night for a walk." ];
      Speech.close context.board
    )

let hello : Bundle.t =
  { (Bundle.empty "hello") with agent_classes = [ greeter ] }

let () =
  let board = "hello.board" in
  if not (Sys.file_exists board) then
    Result.get_ok (BoardFile.save (GlobalBundle.starter_board ()) board);
  App.edit ~board [ global_bundle ; hello ]
