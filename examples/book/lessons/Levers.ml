(** Chapter 7: agents that talk to each other *)

open Hyperzeux

(* A lever, and the lamps that it controls *)

let switched : bool Channel.t = Channel.create "switched"
(** Announces that a lever was pulled, and whether the power is now on *)

let lever : Agent.agent_class =
  let sprite (is_on : bool) : Sprite.t =
    Still (if is_on then "book/lever_down.png" else "book/lever_up.png")
  in
  let rec resting : bool Agent.State.blueprint = {
    (Agent.State.empty "Resting") with
      on_event = (fun { board ; me } is_on (Bumped_by _) ->
        Puppet.set_sprite me (sprite (not is_on));
        board.send switched (not is_on);
        Some (Agent.State.create resting (not is_on))
      )
  } in
  {
    name = "lever" ;
    sprite = sprite false ;
    color = Color.white ;
    speed = 1. ;
    initial_state = (fun () -> Agent.State.create resting false)
  }

let dark : Color.t = Color.create 70 70 90 255

let lamp : Agent.agent_class =
  let listening : unit Agent.State.blueprint = {
    (Agent.State.empty "Listening") with
      handlers = (fun () -> [
        Agent.State.on switched (fun { me ; _ } is_on ->
          Puppet.set_color me (if is_on then Color.yellow else dark);
          None
        )
      ])
  } in
  {
    name = "lamp" ;
    sprite = Still "book/lamp.png" ;
    color = dark ;
    speed = 1. ;
    initial_state = (fun () -> Agent.State.create listening ())
  }

(* A meter that counts how often the lever is pulled, and somebody who reads it *)

let read_meter : int Reply.t Channel.t = Channel.create "read_meter" ~expected_subscribers:1
(** Asks how many times a lever has been pulled *)

let meter : AmbientAgent.ambient_agent_class =
  let rec counting : int AmbientAgent.State.blueprint = {
    (AmbientAgent.State.empty "Counting") with
      handlers = (fun count -> [
        AmbientAgent.State.on switched (fun _ _ ->
          Some (AmbientAgent.State.create counting (count + 1))
        ) ;
        AmbientAgent.State.on read_meter (fun board reply ->
          board.fulfil reply count;
          None
        )
      ])
  } in
  { name = "meter" ; initial_state = (fun () -> AmbientAgent.State.create counting 0) }

let inspector : Agent.agent_class =
  BumpBot.create "inspector" (Still "book/villager.png") Color.skyblue (fun context _ ->
    let reply = Reply.create () in
    context.board.send read_meter reply;
    let count = Script.await reply in
    Speech.say_as context [ Printf.sprintf "That lever has been pulled %d times." count ];
    Speech.close context.board
  )

let bundle : Bundle.t = {
  (Bundle.empty "levers") with
    agent_classes = [ lever ; lamp ; inspector ] ;
    ambient_agent_classes = [ meter ]
}

let board () : Blueprint.t =
  let bp =
    Sketch.board [
      "############################" ;
      "#    1    2    3    4      #" ;
      "#                          #" ;
      "#  @      /         i      #" ;
      "#                          #" ;
      "#                          #" ;
      "#    5    6    7    8      #" ;
      "############################"
    ] ~legend:([
      ('#', [ Scenery ("wall", Color.create 90 100 130 255) ] : char * Sketch.symbol list) ;
      ('@', [ Sketch.player ]) ;
      ('/', [ Agent ("lever", lever) ]) ;
      ('i', [ Agent ("Inspector", inspector) ])
    ] @ List.init 8 (fun i : (char * Sketch.symbol list) ->
      let c = Char.chr (Char.code '1' + i) in
      (c, [ Agent (Printf.sprintf "lamp %c" c, lamp) ])
    ))
  in
  Blueprint.add_ambient_agent bp { name = "meter" ; agent_class = meter.name };
  bp
