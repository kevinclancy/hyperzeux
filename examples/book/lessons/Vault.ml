(** Chapter 8: a boulder, a pressure plate, a gate, and some treasure *)

open Hyperzeux

(* Something to push *)

let direction_between (from : Cell.t) (target : Cell.t) : Direction.t option =
  (** The direction that leads from one cell to the other, or [None] if they aren't adjacent *)
  List.find_opt (fun d -> Cell.step from d = target) Direction.all

let boulder : Agent.agent_class =
  let rec resting : unit Agent.State.blueprint = {
    (Agent.State.empty "Resting") with
      on_event = (fun { me ; _ } () (Bumped_by other) ->
        let pusher = (PuppetExternal.get_pos other).cell in
        Option.map
          (fun d -> Agent.State.create rolling d)
          (direction_between pusher (Puppet.get_pos me).cell)
      )
  }

  and rolling : Direction.t Agent.State.blueprint = {
    (Agent.State.empty "Rolling") with
      script = (fun { me ; _ } d ->
        ignore (Walking.try_walk me d);
        Agent.State.set_state (Agent.State.create resting ())
      )
  } in
  {
    name = "boulder" ;
    sprite = Still "book/boulder.png" ;
    color = Color.white ;
    speed = 1. ;
    initial_state = (fun () -> Agent.State.create resting ())
  }

(* A pressure plate that holds a gate open *)

let gate = "gate"
(** The region which the gate fills while it is closed *)

let plate : RegionAgent.region_agent_class =
  let set_gate (board : BoardInterface.t) (object_name : string) : unit =
    board.draw_text gate ~fill:object_name Color.white []
  in
  let watching : unit RegionAgent.State.blueprint = {
    (RegionAgent.State.empty "Watching") with
      on_event = (fun board () event ->
        begin match event with
        | Entered_by _ -> set_gate board "empty"
        | Exited_by _ -> set_gate board "gate"
        end;
        None
      )
  } in
  { name = "plate" ; initial_state = (fun () -> RegionAgent.State.create watching ()) }

(* Coins, each of which is the scenery inside of a region *)

let coin (name : string) : RegionAgent.region_agent_class =
  Trigger.create name (fun board _ ->
    board.draw_text name ~fill:"empty" Color.white []
  )

let coins : string list = [ "coin 1" ; "coin 2" ; "coin 3" ]

let bundle : Bundle.t = {
  (Bundle.empty "vault") with
    static_objects = [
      StaticObject.create "gate" "book/gate.png" ~traversable:false ;
      StaticObject.create "plate" "book/plate.png" ~traversable:true ;
      StaticObject.create "coin" "book/coin.png" ~traversable:true
    ] ;
    agent_classes = [ boulder ] ;
    region_agent_classes = plate :: List.map coin coins
}

let board () : Blueprint.t =
  let brown = Color.create 150 110 80 255 in
  Sketch.board [
    "############################" ;
    "#                 #        #" ;
    "#                 #  1     #" ;
    "#  @     o        G     2  #" ;
    "#                 #  3     #" ;
    "#             _   #        #" ;
    "#                 #        #" ;
    "############################"
  ] ~legend:[
    ('#', [ Scenery ("checkered_wall", brown) ]) ;
    ('@', [ Sketch.player ]) ;
    ('o', [ Agent ("boulder", boulder) ]) ;
    ('G', [ Sketch.tile "gate" ; Region gate ]) ;
    ('_', [ Sketch.tile "plate" ; Region "plate" ]) ;
    ('1', [ Sketch.tile "coin" ; Region "coin 1" ]) ;
    ('2', [ Sketch.tile "coin" ; Region "coin 2" ]) ;
    ('3', [ Sketch.tile "coin" ; Region "coin 3" ])
  ]
