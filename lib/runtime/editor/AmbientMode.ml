(** Adds and removes ambient agents *)

open Common

type t = {
  list_state : Gui.list_state ;

  mutable selected : string option ;
  (** The name of the selected ambient agent *)
}

let title = "Ambient agents"

let create (_ : Session.t) : t =
  { list_state = Gui.create_list () ; selected = None }

let add (mode : t) (session : Session.t) : unit =
  let add_class (agent_class : AmbientAgent.ambient_agent_class) : unit =
    let name = agent_class.name in
    if StringMap.mem name (Blueprint.ambient_agents session.blueprint) then
      Session.notify session (Printf.sprintf "The board already has a \"%s\"" name)
    else begin
      Blueprint.add_ambient_agent session.blueprint { name ; agent_class = name };
      mode.selected <- Some name
    end
  in
  let find (text : string) : Dialog.choice list =
    List.map
      (fun (agent_class : AmbientAgent.ambient_agent_class) : Dialog.choice ->
        { label = agent_class.name ; image = None ; choose = (fun () -> add_class agent_class) })
      (Catalog.AmbientAgentClasses.search session.catalog.ambient_agent_classes text)
  in
  session.dialog <- Some (Dialog.search "Choose an ambient agent:" find)

let draw_panel (mode : t) (session : Session.t) (_ : Input.t) : Raylib.Rectangle.t =
  Gui.panel ~width:350. ~height:600. title (fun panel ->
    let names = List.map fst (StringMap.to_list (Blueprint.ambient_agents session.blueprint)) in
    mode.selected <- Gui.choose mode.list_state (Gui.row panel 480.) names mode.selected;
    match Gui.buttons panel [ ("Add", `Add) ; ("Delete", `Delete) ] with
    | Some `Add -> add mode session
    | Some `Delete -> Option.iter (Blueprint.remove_ambient_agent session.blueprint) mode.selected
    | None -> ()
  )

let update (_ : t) (_ : Session.t) (_ : Input.t) (_ : Mode.pointer) : unit = ()
let draw_overlay (_ : t) (_ : Session.t) (_ : Mode.pointer) : unit = ()
