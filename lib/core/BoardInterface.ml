(** What an agent can see of, and do to, the board that it lives on.

    Functions that look something up by name raise [Not_on_board] if the level designer hasn't placed
    anything with that name on the board. *)

exception Not_on_board of string
(** [Not_on_board description] is raised when a script refers to something that isn't there *)

let () =
  (Printexc.register_printer [@alert "-unsafe_multidomain"]) (function
    | Not_on_board description ->
      Some (Printf.sprintf "the board has no %s" description)
    | _ ->
      None
  )

type t = {
  send : 'msg. 'msg Channel.t -> 'msg -> unit ;
  (** [send channel msg] broadcasts [msg] to all agents that subscribe to [channel] on the next tick *)

  fulfil : 'a. 'a Reply.t -> 'a -> unit ;
  (** [fulfil reply answer] makes [answer] arrive at [reply] on the next tick *)

  get_waypoint : string -> Position.t ;
  (** Retrieve the position of the waypoint with the given name *)

  get_region : string -> Region.t ;
  (** Retrieve the region with the given name *)

  get_puppet : string -> PuppetExternal.t ;
  (** Retrieve the puppet with the given name *)

  find_puppet : string -> PuppetExternal.t option ;
  (** Like [get_puppet], but returns [None] rather than raising an exception *)

  get_named_path : string -> Path.t ;
  (** Retrieve the path with the given name *)

  get_path : Position.t -> Position.t -> Direction.t list option ;
  (** [get_path start goal] is a shortest list of steps leading from [start] to [goal] which avoids
      solid cells and other agents, or [None] if there isn't one *)

  draw_text : string -> fill:string -> Color.t -> string list -> unit ;
  (** [draw_text region_name ~fill color lines] writes [lines] into the region named [region_name], one per row, and fills
      the rest of the region with the static object named [fill]. Text that doesn't fit is cut off.
      The text appears at the end of the current tick.
      Precondition: the region has exactly one component *)

  layer_size : string -> Vec2.t ;
  (** The dimensions of the layer with the given name, in pixels *)

  screen_size : unit -> Vec2.t ;
  (** The dimensions of the screen that the game is displayed on, in pixels *)
}
