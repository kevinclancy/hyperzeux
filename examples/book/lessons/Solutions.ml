(** Answers to some of the book's exercises *)

open Hyperzeux

(* Chapter 4 *)

let wanderer : Agent.agent_class =
  Robots.scripted "wanderer" "book/villager.png" Color.white (fun { me ; _ } ->
    let rec stroll (d : Direction.t) (steps : int) : unit =
      if steps > 0 then
        match Walking.try_walk me d with
        | Success -> stroll d (steps - 1)
        | Failure -> ()
    in
    while true do
      stroll (List.nth Direction.all (Random.int 4)) (1 + Random.int 5);
      Script.wait_seconds 0.5
    done
  )

(* Chapter 5 *)

let forgiving_grump : Agent.agent_class =
  let module State = Agent.State in
  let rec dozing : int State.blueprint = {
    (State.empty "Dozing") with
      script = (fun _ bumps ->
        if bumps > 0 then begin
          Script.wait_seconds 10.;
          State.set_state (State.create dozing 0)
        end
      ) ;

      on_event = (fun _ bumps (Bumped_by _) -> Some (State.create grumbling (bumps + 1)))
  }

  and grumbling : int State.blueprint = {
    (State.empty "Grumbling") with
      script = (fun { me ; _ } bumps ->
        Puppet.set_color me (if bumps < 3 then Color.yellow else Color.red);
        Script.wait_seconds 1.;
        Puppet.set_color me Color.white;
        State.set_state (State.create dozing bumps)
      )
  } in
  { Grump.agent_class with
      name = "forgiving grump" ;
      initial_state = (fun () -> State.create dozing 0) }

(* Chapter 7 *)

type switch = {
  lever : string ;
  (** The name of the lever that was pulled *)

  is_on : bool ;
}

let switch_changed : switch Channel.t = Channel.create "switch_changed"

let named_lever : Agent.agent_class =
  let rec resting : bool Agent.State.blueprint = {
    (Agent.State.empty "Resting") with
      on_event = (fun { board ; me } is_on (Bumped_by _) ->
        board.send switch_changed { lever = Puppet.get_name me ; is_on = not is_on };
        Some (Agent.State.create resting (not is_on))
      )
  } in
  { Levers.lever with
      name = "named lever" ;
      initial_state = (fun () -> Agent.State.create resting false) }

let careful_lamp : Agent.agent_class =
  (* The data is the list of levers that are on *)
  let rec listening : string list Agent.State.blueprint = {
    (Agent.State.empty "Listening") with
      script = (fun { me ; _ } levers ->
        Puppet.set_color me (if List.length levers >= 2 then Color.yellow else Levers.dark)
      ) ;

      handlers = (fun levers -> [
        Agent.State.on switch_changed (fun _ { lever ; is_on } ->
          let others = List.filter (fun name -> name <> lever) levers in
          Some (Agent.State.create listening (if is_on then lever :: others else others))
        )
      ])
  } in
  { Levers.lamp with
      name = "careful lamp" ;
      initial_state = (fun () -> Agent.State.create listening []) }

(* Chapter 8 *)

let trapdoor : RegionAgent.region_agent_class =
  Trigger.create "threshold" (fun board _ ->
    Script.wait_seconds 0.5;
    board.draw_text "doorway" ~fill:"wall" Color.white []
  )

(* Chapter 10 *)

let title_screen : CameraAgent.camera_class =
  let gone : unit CameraAgent.State.blueprint = CameraAgent.State.empty "Gone" in
  let showing : unit CameraAgent.State.blueprint = {
    (CameraAgent.State.empty "Showing") with
      view = (fun _ () -> [ { layer = "title" ; pos = Vec2.zero ; scale = 4. } ]) ;

      on_key_pressed = (fun _ () key ->
        if key = Space then Some (CameraAgent.State.create gone ()) else None
      )
  } in
  { name = "TitleScreen" ; initial_state = (fun () -> CameraAgent.State.create showing ()) }

(* Chapter 11 *)

let assemble (board : BoardInterface.t)
             (actors : (unit AgentAcquisition.channel * string) list) : unit =
  (** Sends each actor to a waypoint. They all walk at the same time. *)
  let rec acquire_all (actors : (unit AgentAcquisition.channel * string) list)
                      (arrivals : unit Reply.t list) : unit =
    match actors with
    | [] ->
      List.iter Script.await arrivals
    | (channel, waypoint) :: rest ->
      AgentAcquisition.with_acquired board channel (fun actor ->
        let arrival =
          AgentAcquisition.send_command board actor (fun context () ->
            Walking.walk_to context waypoint
          )
        in
        acquire_all rest (arrival :: arrivals)
      )
  in
  acquire_all actors []

let actor (name : string) (channel : unit AgentAcquisition.channel) : Agent.agent_class =
  (** Somebody who does nothing until [channel] is used to acquire them *)
  let rec idle : unit Agent.State.blueprint = {
    (Agent.State.empty "Idle") with
      handlers = (fun () -> [
        AgentAcquisition.handler channel () ~return_state:(fun () -> Agent.State.create idle ())
      ])
  } in
  {
    name ;
    sprite = Still "book/villager.png" ;
    color = Color.white ;
    speed = 0.5 ;
    initial_state = (fun () -> Agent.State.create idle ())
  }
