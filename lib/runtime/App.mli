(** Runs games and the level editor in a window *)

val edit : ?title:string ->
           ?size:int * int ->
           ?asset_directories:string list ->
           ?board:string ->
           Bundle.t list ->
           unit
(** [edit bundles] opens the level editor for the game made out of [bundles]. Returns when the user closes the window.

    While editing, Ctrl-P plays the board and Escape returns to the editor. If one of the game's scripts raises an
    exception, the editor displays it.

    ## Parameters

    * [title] - The title of the window

    * [size] - The width and height of the window in pixels, which is reduced if it doesn't fit on the monitor.
               [(2048, 1120)] by default.

    * [asset_directories] - Where to look for images, as described in [Assets]. [["images"]] by default.

    * [board] - A file containing the board to start out with. If omitted, the editor starts out with an empty board. *)

val play : ?title:string ->
           ?size:int * int ->
           ?asset_directories:string list ->
           board:string ->
           Bundle.t list ->
           unit
(** [play ~board bundles] plays the board stored in the file named [board], without the editor. This is intended for
    finished games. Returns when the user presses Escape or closes the window. Exceptions raised by scripts pass through.

    The parameters are the same as those of [edit].

    Raises [Failure] if the board can't be read, or refers to things that aren't in [bundles] *)
