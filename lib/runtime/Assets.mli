(** Finds, loads, and draws images.

    Images are loaded when they are first drawn. An image that can't be found is drawn as a magenta rectangle, so that a
    missing file is easy to notice but doesn't stop the game. *)

type t

val create : ?directories:string list -> AsciiFont.t list -> t
(** [create ?directories fonts] is a cache of images.

    The image named [name] is loaded from the first of [directories] that contains a file at the path [name]. Failing that, it's
    one of the images built into Hyperzeux. [directories] defaults to ["images"].

    The characters of each of [fonts] can be drawn as if they were images, using the names given by [AsciiFont.glyph_name].

    Precondition: the window is open *)

val draw : t -> string -> Raylib.Rectangle.t -> Color.t -> unit
(** [draw assets name destination color] draws the image named [name], tinted by [color], so that it fills [destination] *)

val missing : t -> string list
(** The name of each image that we have tried and failed to find, in alphabetical order *)

val unload : t -> unit
(** Frees all images. They will be loaded again if needed. *)
