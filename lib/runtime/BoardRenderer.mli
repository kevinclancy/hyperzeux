(** Draws a game in progress *)

type t

val create : Assets.t -> Catalog.t -> Board.t -> t
(** [create assets catalog board] draws [board], which was created using [catalog] *)

val draw : t -> unit
(** Draws the current state of the board onto the whole screen *)

val unload : t -> unit
(** Frees the resources used by the renderer. Doesn't affect the board. *)
