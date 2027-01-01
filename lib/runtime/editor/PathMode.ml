(** Creates and edits paths *)

open Common

type t = {
  path_list : Gui.list_state ;
  node_list : Gui.list_state ;

  mutable selected_path : string option ;

  mutable selected_node : int option ;
  (** The index of the selected node. New nodes go right after it. *)
}

let title = "Paths"

let create (_ : Session.t) : t =
  { path_list = Gui.create_list () ; node_list = Gui.create_list () ; selected_path = None ; selected_node = None }

let selected (mode : t) (session : Session.t) : (string * Path.t) option =
  Option.bind mode.selected_path (fun name ->
    Option.map (fun path -> (name, path)) (StringMap.find_opt name (Blueprint.paths session.blueprint))
  )

let add_path (mode : t) (session : Session.t) : unit =
  let taken (name : string) : bool = StringMap.mem name (Blueprint.paths session.blueprint) in
  Session.ask_name session "Name of the new path:" ~taken (fun name ->
    Blueprint.add_path session.blueprint name Path.empty;
    mode.selected_path <- Some name;
    mode.selected_node <- None
  )

let draw_panel (mode : t) (session : Session.t) (input : Input.t) : Raylib.Rectangle.t =
  Gui.panel ~width:420. ~height:770. title (fun panel ->
    let names = List.map fst (StringMap.to_list (Blueprint.paths session.blueprint)) in
    let path_name = Gui.choose mode.path_list (Gui.row panel 180.) names mode.selected_path in
    if path_name <> mode.selected_path then mode.selected_node <- None;
    mode.selected_path <- path_name;
    begin match Gui.buttons panel [ ("New path", `New) ; ("Delete path", `Delete) ] with
    | Some `New -> add_path mode session
    | Some `Delete -> Option.iter (Blueprint.remove_path session.blueprint) mode.selected_path
    | None -> ()
    end;
    Option.iter (fun (name, (path : Path.t)) ->
      Gui.text panel "Click cells to add nodes:";
      let nodes = List.mapi (fun i ({ x ; y } : Cell.t) -> Printf.sprintf "%d: (%d,%d)" i x y) path.nodes in
      mode.selected_node <- Gui.choose_index mode.node_list (Gui.row panel 180.) nodes mode.selected_node;
      if Gui.buttons panel [ ("Delete node", ()) ] = Some () then
        Option.iter (fun index ->
          Blueprint.add_path session.blueprint name { path with nodes = List.filteri (fun i _ -> i <> index) path.nodes };
          mode.selected_node <- None
        ) mode.selected_node;
      Gui.text panel "Description:";
      let description = TextField.edit input path.description ~multiline:true in
      if not (String.equal description path.description) then
        Blueprint.add_path session.blueprint name { path with description };
      TextField.draw (Gui.row panel 180.) description ~multiline:true
    ) (selected mode session)
  )

let insert_after (index : int) (node : Cell.t) (nodes : Cell.t list) : Cell.t list =
  (** Adds [node] to [nodes], right after the node at [index] *)
  List.concat (List.mapi (fun i other -> if i = index then [ other ; node ] else [ other ]) nodes)

let update (mode : t) (session : Session.t) (input : Input.t) (pointer : Mode.pointer) : unit =
  match selected mode session, Mode.clicked input pointer with
  | Some (name, path), Some cell ->
    let nodes =
      match mode.selected_node with
      | Some index ->
        mode.selected_node <- Some (index + 1);
        insert_after index cell path.nodes
      | None ->
        path.nodes @ [ cell ]
    in
    Blueprint.add_path session.blueprint name { path with nodes }
  | None, Some _ ->
    Session.notify session "Create or select a path first"
  | _, None ->
    ()

let draw_overlay (mode : t) (session : Session.t) (pointer : Mode.pointer) : unit =
  Option.iter (fun cell -> Overlay.outline session.view cell Raylib.Color.white) pointer.hovered;
  Option.iter (fun (_, (path : Path.t)) ->
    Overlay.path session.view path Raylib.Color.yellow;
    Option.iter (fun index ->
      Option.iter (fun node -> Overlay.outline session.view node Raylib.Color.orange) (List.nth_opt path.nodes index)
    ) mode.selected_node
  ) (selected mode session)
