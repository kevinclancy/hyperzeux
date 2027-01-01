(** Fireflies, which follow whoever catches them until something frightens them *)

open Hyperzeux
module State = Agent.State

let scatter : unit Channel.t = Channel.create "scatter"
(** Frightens every firefly that is following the player *)

let gather : unit Channel.t = Channel.create "gather"
(** Tells every firefly that is following the player to settle down on the shrine *)

let perched : string Channel.t = Channel.create "perched" ~expected_subscribers:1
(** Announces that the firefly with the given name has reached the shrine *)

let home (me : Puppet.t) : string =
  (** The waypoint that a firefly flies around *)
  Puppet.get_name me ^ " home"

let perch (me : Puppet.t) : string =
  (** The waypoint on the shrine which belongs to a firefly *)
  Puppet.get_name me ^ " perch"

let leash = 4
(** How far from home a firefly will fly of its own accord *)

let gold : Color.t = Color.create 255 220 90 255
let pale : Color.t = Color.create 170 200 120 255

let random_direction () : Direction.t =
  List.nth Direction.all (Random.int 4)

let rec wandering : unit State.blueprint = {
  (State.empty "Wandering") with
    script = (fun { board ; me } () ->
      Puppet.set_color me pale;
      let home = board.get_waypoint (home me) in
      while true do
        let d = random_direction () in
        if Steering.distance (Position.step (Puppet.get_pos me) d) home <= leash then
          ignore (Walking.try_walk me d);
        Script.wait_seconds 0.3
      done
    ) ;

    on_event = (fun _ () (Bumped_by other) ->
      if PuppetExternal.get_name other = Player.agent_name then
        Some (State.create following ())
      else
        None
    )
}

and following : unit State.blueprint = {
  (State.empty "Following") with
    script = (fun ({ board ; me } as context) () ->
      Puppet.set_color me gold;
      let player = board.get_puppet Player.agent_name in
      while true do
        match Steering.route_to context player with
        | Some (d :: _ :: _) -> ignore (Walking.try_walk me d)
        | Some _ -> Script.wait 1 (* Close enough. Any closer, and we'd be in the way. *)
        | None -> Script.wait 10
      done
    ) ;

    on_event = (fun _ () (Bumped_by _) -> Some (State.create dodging ())) ;

    handlers = (fun () -> [
      State.on scatter (fun _ () -> Some (State.create fleeing ())) ;
      State.on gather (fun _ () -> Some (State.create perching ()))
    ])
}

and dodging : unit State.blueprint = {
  (* Gets out of the player's way, so that fireflies can't trap the player in a dead end *)
  (State.empty "Dodging") with
    script = (fun { me ; _ } () ->
      for _ = 1 to 3 do
        ignore (Walking.try_walk me (random_direction ()))
      done;
      State.set_state (State.create following ())
    ) ;

    handlers = (fun () -> [
      State.on scatter (fun _ () -> Some (State.create fleeing ())) ;
      State.on gather (fun _ () -> Some (State.create perching ()))
    ])
}

and fleeing : unit State.blueprint = {
  (State.empty "Fleeing") with
    script = (fun ({ me ; _ } as context) () ->
      Puppet.set_color me Color.red;
      Walking.walk_to context (home me);
      State.set_state (State.create wandering ())
    )
}

and perching : unit State.blueprint = {
  (State.empty "Perching") with
    script = (fun ({ board ; me } as context) () ->
      Walking.walk_to context (perch me);
      board.send perched (Puppet.get_name me);
      State.set_state (State.create glowing ())
    )
}

and glowing : unit State.blueprint = {
  (State.empty "Glowing") with
    script = (fun { me ; _ } () ->
      while true do
        Puppet.set_color me gold;
        Script.wait_seconds 0.5;
        Puppet.set_color me Color.white;
        Script.wait_seconds 0.5
      done
    )
}

let agent_class : Agent.agent_class = {
  name = "firefly" ;
  sprite = Still (Scenery.image "firefly") ;
  color = pale ;
  speed = 1. ;
  initial_state = (fun () -> State.create wandering ())
}
