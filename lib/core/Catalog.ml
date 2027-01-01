module StaticObjects = OrdMap.Make(struct
  type t = StaticObject.t
  let name (x : t) : string = x.name
end)

module LineStyles = OrdMap.Make(LineStyle)

module AgentClasses = OrdMap.Make(struct
  type t = Agent.agent_class
  let name (x : t) : string = x.name
end)

module AmbientAgentClasses = OrdMap.Make(struct
  type t = AmbientAgent.ambient_agent_class
  let name (x : t) : string = x.name
end)

module RegionAgentClasses = OrdMap.Make(struct
  type t = RegionAgent.region_agent_class
  let name (x : t) : string = x.name
end)

module CameraClasses = OrdMap.Make(struct
  type t = CameraAgent.camera_class
  let name (x : t) : string = x.name
end)

type t = {
  ascii_fonts : AsciiFont.t list ;
  static_objects : StaticObjects.t ;
  line_styles : LineStyles.t ;
  agent_classes : AgentClasses.t ;
  ambient_agent_classes : AmbientAgentClasses.t ;
  region_agent_classes : RegionAgentClasses.t ;
  camera_classes : CameraClasses.t ;
}

let of_bundles (bundles : Bundle.t list) : t =
  let ascii_fonts = List.concat_map (fun (b : Bundle.t) -> b.ascii_fonts) bundles in
  {
    ascii_fonts ;
    static_objects =
      StaticObjects.of_list
        (List.concat_map (fun (b : Bundle.t) -> b.static_objects) bundles
         @ List.concat_map AsciiFont.static_objects ascii_fonts) ;
    line_styles = LineStyles.of_list (List.concat_map (fun (b : Bundle.t) -> b.line_styles) bundles) ;
    agent_classes = AgentClasses.of_list (List.concat_map (fun (b : Bundle.t) -> b.agent_classes) bundles) ;
    ambient_agent_classes =
      AmbientAgentClasses.of_list (List.concat_map (fun (b : Bundle.t) -> b.ambient_agent_classes) bundles) ;
    region_agent_classes =
      RegionAgentClasses.of_list (List.concat_map (fun (b : Bundle.t) -> b.region_agent_classes) bundles) ;
    camera_classes = CameraClasses.of_list (List.concat_map (fun (b : Bundle.t) -> b.camera_classes) bundles) ;
  }

let empty_object_name = "empty"
