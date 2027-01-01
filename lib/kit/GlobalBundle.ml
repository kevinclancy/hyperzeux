(** Content that is useful to most games: the player, cameras, and basic scenery *)

let image (name : string) : string =
  "global/" ^ name

let double_line : LineStyle.t =
  (** Walls drawn using double lines *)
  LineStyle.create "double_line" ~piece_name:(fun suffix -> "double_line_" ^ suffix)

let static_objects : StaticObject.t list =
  let double_line_piece (suffix : string) : StaticObject.t =
    StaticObject.create ~traversable:false
      ("double_line_" ^ suffix)
      (image (Printf.sprintf "line_styles/double_line/%s.png" suffix))
  in
  [
    StaticObject.create Catalog.empty_object_name (image "scene/empty_cell.png") ~traversable:true ;
    StaticObject.create "wall" (image "scene/solid_wall.png") ~traversable:false ;
    StaticObject.create "checkered_wall" (image "scene/checkered_wall.png") ~traversable:false ;
    StaticObject.create "plant_1" (image "scene/plant_1.png") ~traversable:true ;
    StaticObject.create "plant_2" (image "scene/plant_2.png") ~traversable:true ;

    (* Lets the layer behind it show through. Visible only in the editor. *)
    StaticObject.create "transparent" (image "scene/transparent.png") ~traversable:false ~see_through:true
      ~editor_texture_name:(image "scene/transparent_viz.png")
  ]
  @ List.map double_line_piece LineStyle.suffixes

let create (music_player : (module MusicPlayer.S)) : Bundle.t =
  (** [create music_player] is the global bundle, in which music is played using [music_player] *)
  {
    (Bundle.empty "global") with
      ascii_fonts = [ AsciiFont.standard ] ;
      static_objects ;
      line_styles = [ double_line ] ;
      agent_classes = [ Player.agent_class ] ;
      ambient_agent_classes = [ Maestro.ambient_agent_class music_player ] ;
      camera_classes = [ WorldCamera.camera_class ; SpeechCamera.camera_class ]
  }

let speech_box () : TileGrid.t =
  (** The scenery of the layer displayed by [SpeechCamera]: a box which is transparent on the outside *)
  let tiles = TileGrid.create ~width:80 ~height:25 { object_name = "transparent" ; color = Color.white } in
  for y = 13 to 22 do
    for x = 10 to 69 do
      let cell : Cell.t = { x ; y } in
      if x = 10 || x = 69 || y = 13 || y = 22 then LineStyle.draw double_line tiles cell Color.white
      else TileGrid.set tiles cell { object_name = Catalog.empty_object_name ; color = Color.white }
    done
  done;
  tiles

let starter_board () : Blueprint.t =
  (** A board on which everything in the global bundle works: an empty world containing the player and a [Maestro], along
      with a layer for displaying speech *)
  let blueprint = Blueprint.create () in
  Blueprint.add_layer blueprint WorldCamera.layer
    (TileGrid.create ~width:150 ~height:100 { object_name = Catalog.empty_object_name ; color = Color.white });
  Blueprint.add_agent blueprint {
    name = Player.agent_name ;
    agent_class = Player.agent_class.name ;
    color = Player.agent_class.color ;
    position = Position.make WorldCamera.layer 43 17 ;
    speed = None
  };
  Blueprint.add_ambient_agent blueprint { name = "Maestro" ; agent_class = "Maestro" };

  Blueprint.add_layer blueprint SpeechCamera.layer (speech_box ());
  let add_region (name : string) (description : string) ~(top : int) ~(right : int) ~(bottom : int) : unit =
    let component : Region.component = { layer = SpeechCamera.layer ; left = 11 ; top ; right ; bottom } in
    Blueprint.add_region blueprint name { description ; components = Common.StringMap.singleton "0" component }
  in
  add_region SpeechCamera.text_region "Where speech appears" ~top:14 ~right:68 ~bottom:21;
  add_region SpeechCamera.name_region "Where the name of the speaker appears" ~top:13 ~right:56 ~bottom:13;
  blueprint
