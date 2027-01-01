(** Collections of game content. A game is made out of one or more bundles. *)

type t = {
  name : string ;
  (** The name of the bundle *)

  ascii_fonts : AsciiFont.t list ;
  (** Each character of these fonts can be used as a static object *)

  static_objects : StaticObject.t list ;
  line_styles : LineStyle.t list ;
  agent_classes : Agent.agent_class list ;
  ambient_agent_classes : AmbientAgent.ambient_agent_class list ;
  region_agent_classes : RegionAgent.region_agent_class list ;

  camera_classes : CameraAgent.camera_class list ;
  (** Cameras are drawn in the order listed, so cameras that display a user interface should come last *)
}

let empty (name : string) : t =
  (** [empty name] is a bundle containing nothing. Use it as a starting point:
      [{ (empty "my_game") with agent_classes = ... }] *)
  {
    name ;
    ascii_fonts = [] ;
    static_objects = [] ;
    line_styles = [] ;
    agent_classes = [] ;
    ambient_agent_classes = [] ;
    region_agent_classes = [] ;
    camera_classes = [] ;
  }
