(** A goblin, who chases trespassers away from his woods *)

open Hyperzeux
module State = Agent.State

let territory = "goblin woods"
(** The region that the goblin defends *)

let trespassing : bool Channel.t = Channel.create "trespassing"
(** Announces that the player has entered ([true]) or left ([false]) the goblin's territory *)

let rec patrolling : unit State.blueprint = {
  (State.empty "Patrolling") with
    script = (fun ({ me ; _ } as context) () ->
      Puppet.set_color me Color.green;
      while true do
        Walking.walk_to context "goblin west";
        Script.wait_seconds 1.;
        Walking.walk_to context "goblin east";
        Script.wait_seconds 1.
      done
    ) ;

    handlers = (fun () -> [
      State.on trespassing (fun _ is_inside ->
        if is_inside then Some (State.create chasing ()) else None
      )
    ])
}

and chasing : unit State.blueprint = {
  (State.empty "Chasing") with
    script = (fun ({ board ; me } as context) () ->
      Puppet.set_color me Color.red;
      let player = board.get_puppet Player.agent_name in
      let pounce () : unit =
        let d = Steering.direction_to (Puppet.get_pos me) (PuppetExternal.get_pos player) in
        match Option.map (Walking.try_walk me) d with
        | Some Failure -> State.set_state (State.create gloating ())
        | Some Success | None -> () (* The player slipped away *)
      in
      while true do
        match Steering.route_to context player with
        | Some (d :: _) -> ignore (Walking.try_walk me d)
        | Some [] -> pounce ()
        | None -> Script.wait 10
      done
    ) ;

    handlers = (fun () -> [
      State.on trespassing (fun _ is_inside ->
        if is_inside then None else Some (State.create patrolling ())
      )
    ])
}

and gloating : unit State.blueprint = {
  (State.empty "Gloating") with
    script = (fun { board ; me } () ->
      board.send Firefly.scatter ();
      for _ = 1 to 4 do
        Puppet.set_color me Color.yellow;
        Script.wait_seconds 0.2;
        Puppet.set_color me Color.red;
        Script.wait_seconds 0.2
      done;
      State.set_state (State.create patrolling ())
    )
}

let agent_class : Agent.agent_class = {
  name = "goblin" ;
  sprite = Still (Scenery.image "goblin") ;
  color = Color.green ;
  speed = 0.6 ;
  initial_state = (fun () -> State.create patrolling ())
}

let border : RegionAgent.region_agent_class =
  (** Watches the goblin's territory on his behalf *)
  let watching : unit RegionAgent.State.blueprint = {
    (RegionAgent.State.empty "Watching") with
      on_event = (fun board () event ->
        let is_player (puppet : PuppetExternal.t) : bool =
          PuppetExternal.get_name puppet = Player.agent_name
        in
        begin match event with
        | Entered_by puppet -> if is_player puppet then board.send trespassing true
        | Exited_by puppet -> if is_player puppet then board.send trespassing false
        end;
        None
      )
  } in
  { name = territory ; initial_state = (fun () -> RegionAgent.State.create watching ()) }
