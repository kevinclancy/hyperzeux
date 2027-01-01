(** Creates and edits regions *)

open Common

type placement = {
  region_name : string ;
  component_name : string ;

  corner : Cell.t option ;
  (** The first corner of the component, once the user has chosen it *)
}
(** A component in the process of being added *)

type t = {
  region_list : Gui.list_state ;
  component_list : Gui.list_state ;

  mutable selected_region : string option ;
  mutable selected_component : string option ;
  mutable placement : placement option ;
}

let title = "Regions"

let create (_ : Session.t) : t =
  {
    region_list = Gui.create_list () ;
    component_list = Gui.create_list () ;
    selected_region = None ;
    selected_component = None ;
    placement = None
  }

let find (session : Session.t) (name : string) : Region.t option =
  StringMap.find_opt name (Blueprint.regions session.blueprint)

let add_region (mode : t) (session : Session.t) : unit =
  let taken (name : string) : bool = Option.is_some (find session name) in
  Session.ask_name session "Name of the new region:" ~taken (fun name ->
    Blueprint.add_region session.blueprint name Region.empty;
    mode.selected_region <- Some name
  )

let add_component (mode : t) (region_name : string) (region : Region.t) : unit =
  (* Use the smallest number that isn't already taken *)
  let rec unused (n : int) : string =
    let name = Int.to_string n in
    if StringMap.mem name region.components then unused (n + 1) else name
  in
  mode.placement <- Some { region_name ; component_name = unused 0 ; corner = None }

let draw_menu (mode : t) (session : Session.t) (input : Input.t) (panel : Gui.panel) : unit =
  let names = List.map fst (StringMap.to_list (Blueprint.regions session.blueprint)) in
  let selected = Gui.choose mode.region_list (Gui.row panel 220.) names mode.selected_region in
  if selected <> mode.selected_region then mode.selected_component <- None;
  mode.selected_region <- selected;
  begin match Gui.buttons panel [ ("New region", `New) ; ("Delete region", `Delete) ] with
  | Some `New -> add_region mode session
  | Some `Delete -> Option.iter (Blueprint.remove_region session.blueprint) mode.selected_region
  | None -> ()
  end;
  Option.iter (fun (name, (region : Region.t)) ->
    Gui.text panel "Components:";
    let components = List.map fst (StringMap.to_list region.components) in
    mode.selected_component <- Gui.choose mode.component_list (Gui.row panel 140.) components mode.selected_component;
    begin match Gui.buttons panel [ ("New component", `New) ; ("Delete component", `Delete) ] with
    | Some `New ->
      add_component mode name region
    | Some `Delete ->
      Option.iter (fun component ->
        Blueprint.add_region session.blueprint name { region with components = StringMap.remove component region.components }
      ) mode.selected_component
    | None ->
      ()
    end;
    Gui.text panel "Description:";
    let description = TextField.edit input region.description ~multiline:true in
    if not (String.equal description region.description) then
      Blueprint.add_region session.blueprint name { region with description };
    TextField.draw (Gui.row panel 180.) description ~multiline:true
  ) (Option.bind mode.selected_region (fun name -> Option.map (fun region -> (name, region)) (find session name)))

let draw_panel (mode : t) (session : Session.t) (input : Input.t) : Raylib.Rectangle.t =
  match mode.placement with
  | Some { region_name ; component_name ; corner } ->
    Gui.panel ~width:420. ~height:130. title (fun panel ->
      Gui.text panel (Printf.sprintf "Adding component %s to \"%s\"" component_name region_name);
      Gui.text panel ~color:Raylib.Color.raywhite
        (if corner = None then "Click one corner of the component" else "Click the opposite corner");
      Gui.text panel "Escape: cancel"
    )
  | None ->
    Gui.panel ~width:420. ~height:770. title (draw_menu mode session input)

let update (mode : t) (session : Session.t) (input : Input.t) (pointer : Mode.pointer) : unit =
  Option.iter (fun placement ->
    if input.pressed Escape then mode.placement <- None;
    Option.iter (fun (cell : Cell.t) ->
      match placement.corner, find session placement.region_name with
      | None, _ ->
        mode.placement <- Some { placement with corner = Some cell }
      | Some corner, Some region ->
        let component : Region.component = {
          layer = session.layer ;
          left = min corner.x cell.x ;
          top = min corner.y cell.y ;
          right = max corner.x cell.x ;
          bottom = max corner.y cell.y
        } in
        Blueprint.add_region session.blueprint placement.region_name
          { region with components = StringMap.add placement.component_name component region.components };
        mode.placement <- None
      | Some _, None ->
        mode.placement <- None
    ) (Mode.clicked input pointer)
  ) mode.placement

let draw_overlay (mode : t) (session : Session.t) (pointer : Mode.pointer) : unit =
  let { view ; _ } : Session.t = session in
  begin match mode.placement, pointer.hovered with
  | Some { corner ; _ }, Some cell ->
    let corner = Option.value corner ~default:cell in
    Raylib.draw_rectangle_rec (Overlay.cells view corner cell) (Raylib.Color.create 20 200 200 100)
  | _ ->
    ()
  end;
  let highlight (region_name : string) (component_name : string) : unit =
    Option.iter (fun (region : Region.t) ->
      Option.iter (fun (c : Region.component) ->
        if String.equal c.layer session.layer then
          Raylib.draw_rectangle_lines_ex
            (Overlay.cells view { x = c.left ; y = c.top } { x = c.right ; y = c.bottom }) 2. Raylib.Color.yellow
      ) (StringMap.find_opt component_name region.components)
    ) (find session region_name)
  in
  match mode.selected_region, mode.selected_component with
  | Some region_name, Some component_name -> highlight region_name component_name
  | _ -> ()
