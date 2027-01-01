(** Everything that a game's boards can be made out of, looked up by name.

    A catalog is an ordinary immutable value, created from bundles when the program starts and
    passed to whichever functions need it. *)

module StaticObjects : OrdMap.S with type elem = StaticObject.t
module LineStyles : OrdMap.S with type elem = LineStyle.t
module AgentClasses : OrdMap.S with type elem = Agent.agent_class
module AmbientAgentClasses : OrdMap.S with type elem = AmbientAgent.ambient_agent_class
module RegionAgentClasses : OrdMap.S with type elem = RegionAgent.region_agent_class
module CameraClasses : OrdMap.S with type elem = CameraAgent.camera_class

type t = {
  ascii_fonts : AsciiFont.t list ;
  static_objects : StaticObjects.t ;
  line_styles : LineStyles.t ;
  agent_classes : AgentClasses.t ;
  ambient_agent_classes : AmbientAgentClasses.t ;
  region_agent_classes : RegionAgentClasses.t ;
  camera_classes : CameraClasses.t ;
}

val of_bundles : Bundle.t list -> t
(** [of_bundles bundles] combines the contents of [bundles], in order.

    Raises [Invalid_argument] if two things of the same sort share a name *)

val empty_object_name : string
(** The name of the static object that fills new layers. Every game should define it. *)
