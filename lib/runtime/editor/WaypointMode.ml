(** Places waypoints *)

open Common

type t = {
  list_state : Gui.list_state ;

  mutable selected : string option ;
  (** The name of the selected waypoint *)
}

let title = "Waypoints"

let create (_ : Session.t) : t =
  { list_state = Gui.create_list () ; selected = None }

let selected (mode : t) (session : Session.t) : Blueprint.waypoint option =
  Option.bind mode.selected (fun name -> StringMap.find_opt name (Blueprint.waypoints session.blueprint))

let draw_panel (mode : t) (session : Session.t) (input : Input.t) : Raylib.Rectangle.t =
  Gui.panel ~width:350. ~height:690. title (fun panel ->
    let names = List.map fst (StringMap.to_list (Blueprint.waypoints session.blueprint)) in
    mode.selected <- Gui.choose mode.list_state (Gui.row panel 320.) names mode.selected;
    begin match selected mode session with
    | None ->
      Gui.text panel "Click a cell to add a waypoint.";
      Gui.text panel "Right-click one to select it."
    | Some waypoint ->
      Gui.text panel "Description:";
      let description = TextField.edit input waypoint.description ~multiline:true in
      if not (String.equal description waypoint.description) then
        Blueprint.add_waypoint session.blueprint { waypoint with description };
      TextField.draw (Gui.row panel 200.) description ~multiline:true;
      if Gui.buttons panel [ ("Delete", ()) ] = Some () then
        Blueprint.remove_waypoint session.blueprint waypoint.name
    end
  )

let update (mode : t) (session : Session.t) (input : Input.t) (pointer : Mode.pointer) : unit =
  Option.iter (fun cell ->
    let position = Session.position session cell in
    let here = Blueprint.waypoint_at session.blueprint position in
    if input.right_pressed then
      Option.iter (fun (waypoint : Blueprint.waypoint) -> mode.selected <- Some waypoint.name) here;
    if input.left_pressed then
      match here with
      | Some waypoint ->
        Session.notify session (Printf.sprintf "\"%s\" is already here" waypoint.name)
      | None ->
        let taken (name : string) : bool = StringMap.mem name (Blueprint.waypoints session.blueprint) in
        Session.ask_name session "Name of the new waypoint:" ~taken (fun name ->
          Blueprint.add_waypoint session.blueprint { name ; position ; description = "" };
          mode.selected <- None
        )
  ) pointer.hovered

let draw_overlay (mode : t) (session : Session.t) (pointer : Mode.pointer) : unit =
  let highlight (waypoint : Blueprint.waypoint) : unit =
    if String.equal waypoint.position.layer session.layer then
      Overlay.label session.view waypoint.position.cell waypoint.name Raylib.Color.white
  in
  Option.iter (fun cell ->
    Overlay.outline session.view cell Raylib.Color.white;
    Option.iter highlight (Blueprint.waypoint_at session.blueprint (Session.position session cell))
  ) pointer.hovered;
  Option.iter (fun (waypoint : Blueprint.waypoint) ->
    if String.equal waypoint.position.layer session.layer then
      Overlay.outline session.view waypoint.position.cell Raylib.Color.yellow
  ) (selected mode session)
