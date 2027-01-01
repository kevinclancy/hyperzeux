let deliver (pilot : Pilot.t) (firefly : string) : unit =
  (** Brings a firefly to the shrine, starting over if the goblin frightens it along the way *)
  while Pilot.state pilot firefly <> "Glowing" do
    catch pilot firefly;
    visit_shrine pilot;
    Pilot.run pilot 300
  done

let win (pilot : Pilot.t) : unit =
  (** Plays from the beginning of the game until the lantern is lit *)
  Pilot.read_speech pilot;
  List.iter (fun firefly ->
    if firefly = "Glimmer" then open_grove pilot;
    deliver pilot firefly
  ) Lantern.Quest.fireflies
