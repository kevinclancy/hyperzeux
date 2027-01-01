(** Knows how to win the lantern game *)

open Hyperzeux
open Common

let blueprint : Blueprint.t = Lantern.World.create ()

let start (seed : int) : Pilot.t =
  Pilot.start ~seed Lantern.Game.bundles blueprint

let waypoint (name : string) : Cell.t =
  (StringMap.find name (Blueprint.waypoints blueprint)).position.cell

let corner (region : string) : Cell.t =
  (** The top-left corner of a region *)
  let region = StringMap.find region (Blueprint.regions blueprint) in
  let _, ({ left ; top ; _ } : Region.component) = StringMap.choose region.components in
  { x = left ; y = top }

let catch (pilot : Pilot.t) (firefly : string) : unit =
  (** Chases a firefly until it starts to follow the player *)
  let rec chase (tries : int) : unit =
    if Pilot.state pilot firefly = "Wandering" then begin
      if tries = 0 then failwith (firefly ^ " can't be caught");
      let player = Pilot.position pilot Player.agent_name in
      let target = Pilot.position pilot firefly in
      begin match Lantern.Steering.direction_to player target with
      | Some d ->
        Pilot.press_toward pilot d
      | None ->
        let beside = List.map (fun d -> (Position.step target d).cell) Direction.all in
        begin match List.find_opt (Pilot.is_open pilot) beside with
        | Some cell -> Pilot.step_toward pilot cell
        | None -> Pilot.run pilot 10
        end
      end;
      chase (tries - 1)
    end
  in
  chase 500

let visit_shrine (pilot : Pilot.t) : unit =
  (** Leaves the shrine, if we're already there, and then walks up to it *)
  Pilot.walk_to pilot 13 16;
  Pilot.walk_to pilot 12 12

let open_grove (pilot : Pilot.t) : unit =
  (** Pushes the boulder onto the plate *)
  let boulder, plate = (waypoint Lantern.Boulder.home, corner "grove plate") in
  let push (d : Direction.t) (distance : int) : unit =
    for _ = 1 to distance do
      (* Bump into it, and then step into the cell it leaves *)
      Pilot.press_toward pilot d;
      Pilot.press_toward pilot d
    done
  in
  Pilot.walk_to pilot (boulder.x - 1) boulder.y;
  push East (plate.x - boulder.x);
  Pilot.walk_to pilot plate.x (boulder.y - 1);
  push South (plate.y - boulder.y)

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
