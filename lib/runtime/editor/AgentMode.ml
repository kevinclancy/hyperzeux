open Common

type t = {
  mutable agent_class : Agent.agent_class option ;
  (** The class of the agents being placed. None if the game doesn't define any classes. *)

  mutable color : Color.t ;
  mutable speed : float ;
}

let title = "Agents"

let select (mode : t) (agent_class : Agent.agent_class) : unit =
  mode.agent_class <- Some agent_class;
  mode.color <- agent_class.color;
  mode.speed <- agent_class.speed

let create (session : Session.t) : t =
  let mode = { agent_class = None ; color = Color.white ; speed = 1. } in
  Option.iter (select mode) (Catalog.AgentClasses.first session.catalog.agent_classes);
  mode

let draw_panel (mode : t) (session : Session.t) (_ : Input.t) : Raylib.Rectangle.t =
  Gui.panel ~width:350. ~height:470. title (fun panel ->
    match mode.agent_class with
    | None ->
      Gui.text panel "This game has no agent classes"
    | Some agent_class ->
      Gui.text panel agent_class.name ~color:Raylib.Color.raywhite;
      Gui.preview panel session.assets (Sprite.texture_name agent_class.sprite South) mode.color;
      let classes = session.catalog.agent_classes in
      Option.iter (fun move -> select mode (move classes agent_class))
        (Gui.buttons panel [ ("<", Catalog.AgentClasses.prev) ; (">", Catalog.AgentClasses.next) ]);
      mode.color <- Gui.color panel mode.color;
      Gui.text panel (Printf.sprintf "speed: %.2f" mode.speed);
      let speed = Raygui.slider (Gui.row panel 20.) "" "" mode.speed ~min:0.05 ~max:3. in
      (* Dragging the slider chooses a multiple of 0.05 *)
      if Float.abs (speed -. mode.speed) > 1e-3 then mode.speed <- Float.round (speed *. 20.) /. 20.;
      Gui.text panel "Ctrl-A: search by name";
      Gui.text panel "Click: place an agent";
      Gui.text panel "Delete: remove hovered agent"
  )

let is_solid (session : Session.t) (cell : Cell.t) : bool =
  let tile = TileGrid.get (Session.tiles session) cell in
  match Catalog.StaticObjects.find_opt session.catalog.static_objects tile.object_name with
  | Some static_object -> not static_object.traversable
  | None -> false

let place (mode : t) (session : Session.t) (agent_class : Agent.agent_class) (cell : Cell.t) : unit =
  let position = Session.position session cell in
  match Blueprint.agent_at session.blueprint position with
  | Some agent ->
    Session.notify session (Printf.sprintf "\"%s\" is already here" agent.name)
  | None ->
    if is_solid session cell then Session.notify session "An agent can't be placed inside of something solid"
    else
      let taken (name : string) : bool = StringMap.mem name (Blueprint.agents session.blueprint) in
      let initial = if taken agent_class.name then "" else agent_class.name in
      let { color ; speed ; _ } = mode in
      Session.ask_name session "Name of the new agent:" ~initial ~taken (fun name ->
        Blueprint.add_agent session.blueprint {
          name ;
          agent_class = agent_class.name ;
          color ;
          position ;
          speed = if speed = agent_class.speed then None else Some speed
        }
      )

let update (mode : t) (session : Session.t) (input : Input.t) (pointer : Mode.pointer) : unit =
  let classes = session.catalog.agent_classes in
  Option.iter (fun agent_class ->
    if input.pressed Comma then select mode (Catalog.AgentClasses.prev classes agent_class);
    if input.pressed Period then select mode (Catalog.AgentClasses.next classes agent_class);
    Option.iter (place mode session agent_class) (Mode.clicked input pointer)
  ) mode.agent_class;
  Option.iter (fun cell ->
    if input.pressed Delete || input.pressed Backspace then
      Option.iter (fun (agent : Blueprint.agent) -> Blueprint.remove_agent session.blueprint agent.name)
        (Blueprint.agent_at session.blueprint (Session.position session cell))
  ) pointer.hovered

let draw_overlay (_ : t) (session : Session.t) (pointer : Mode.pointer) : unit =
  Option.iter (fun cell -> Overlay.outline session.view cell Raylib.Color.white) pointer.hovered;
  StringMap.iter (fun name (agent : Blueprint.agent) ->
    if String.equal agent.position.layer session.layer then
      Overlay.label session.view agent.position.cell name Raylib.Color.skyblue
  ) (Blueprint.agents session.blueprint)
