(** The contents of the demo game *)

open Hyperzeux

let bundle : Bundle.t = {
  (Bundle.empty "big_board") with
    agent_classes = [ Ruffian.agent_class ] ;
    region_agent_classes = [ Hotspot.region_agent_class ]
}

let bundles : Bundle.t list =
  [ global_bundle ; bundle ]
