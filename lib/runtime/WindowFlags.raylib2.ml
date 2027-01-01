(** Options that have to be chosen before opening a window. This is the version for raylib 2 and later. *)

let request_resizable () : unit =
  (** The next window will be resizable, and will be redrawn in sync with the monitor *)
  Raylib.set_config_flags Raylib.ConfigFlags.(window_resizable + vsync_hint)

let request_hidden () : unit =
  (** The next window won't be visible *)
  Raylib.set_config_flags Raylib.ConfigFlags.window_hidden
