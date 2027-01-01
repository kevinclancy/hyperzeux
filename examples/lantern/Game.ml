(** Gathers everything that the game is made out of *)

open Hyperzeux

let bundle : Bundle.t = {
  (Bundle.empty "lantern") with
    static_objects = Scenery.static_objects ;
    agent_classes = [
      Traveler.agent_class ;
      Elder.agent_class ;
      Firefly.agent_class ;
      Goblin.agent_class ;
      Boulder.agent_class ;
      Grove.lever
    ] ;
    region_agent_classes = [ Quest.shrine ; Goblin.border ; Grove.plate ] ;
    ambient_agent_classes = [ Quest.ambient_agent_class ] ;
    camera_classes = [ Hud.camera_class ]
}

let bundles : Bundle.t list =
  [ global_bundle ; bundle ]
