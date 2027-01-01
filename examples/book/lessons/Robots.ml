(** Chapter 4: agents whose behavior is a single script *)

open Hyperzeux

let scripted (name : string)
             (sprite : string)
             (color : Color.t)
             (script : Agent.context -> unit) : Agent.agent_class =
  (** An agent class whose agents do nothing but run [script] *)
  let running : unit Agent.State.blueprint = {
    (Agent.State.empty "Running") with
      script = (fun context () -> script context)
  } in
  {
    name ;
    sprite = Still sprite ;
    color ;
    speed = 0.5 ;
    initial_state = (fun () -> Agent.State.create running ())
  }

let walk_steps (me : Puppet.t) (d : Direction.t) (n : int) : unit =
  (** Takes [n] steps in direction [d] *)
  for _ = 1 to n do
    Walking.walk me d
  done

let sentry : Agent.agent_class =
  scripted "sentry" "book/robot.png" Color.skyblue (fun { me ; _ } ->
    while true do
      walk_steps me East 6;
      Script.wait_seconds 0.5;
      walk_steps me West 6;
      Script.wait_seconds 0.5
    done
  )

let dancer : Agent.agent_class =
  scripted "dancer" "book/robot.png" Color.yellow (fun { me ; _ } ->
    let rec dance (size : int) : unit =
      (* Trace out a square, and then a larger one *)
      List.iter (fun d -> walk_steps me d size) Direction.all;
      if size < 4 then dance (size + 1)
    in
    dance 1
  )

let turn_right (d : Direction.t) : Direction.t =
  match d with
  | North -> East
  | East -> South
  | South -> West
  | West -> North

let explorer : Agent.agent_class =
  scripted "explorer" "book/robot.png" Color.green (fun { me ; _ } ->
    let rec explore (d : Direction.t) : unit =
      match Walking.try_walk me d with
      | Success -> explore d
      | Failure -> explore (turn_right d)
    in
    explore North
  )

let beacon : Agent.agent_class =
  scripted "beacon" "book/lamp.png" Color.red (fun { me ; _ } ->
    while true do
      List.iter (fun color ->
        Puppet.set_color me color;
        Script.wait_seconds 0.25
      ) [ Color.red ; Color.yellow ; Color.white ; Color.yellow ]
    done
  )

let bundle : Bundle.t =
  { (Bundle.empty "robots") with agent_classes = [ sentry ; dancer ; explorer ; beacon ] }

let board () : Blueprint.t =
  Sketch.board [
    "############################" ;
    "#             #            #" ;
    "#  s          #            #" ;
    "#             #            #" ;
    "#      ########            #" ;
    "#                          #" ;
    "#         b         d      #" ;
    "#  @          ##           #" ;
    "#         e   ##           #" ;
    "############################"
  ] ~legend:[
    ('#', [ Scenery ("wall", Color.create 90 100 130 255) ]) ;
    ('s', [ Agent ("sentry", sentry) ]) ;
    ('d', [ Agent ("dancer", dancer) ]) ;
    ('e', [ Agent ("explorer", explorer) ]) ;
    ('b', [ Agent ("beacon", beacon) ]) ;
    ('@', [ Sketch.player ])
  ]
