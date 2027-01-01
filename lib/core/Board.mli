(** A game in progress.

    Time passes in discrete ticks. During each tick, all agents act at the same instant:

    1. Each agent receives everything that reached it since the last tick: the outcome of its last action,
       bumps, messages, replies, and key presses.

    2. Each agent decides on its next action by resuming its script. Nobody's body has moved yet, and nothing that
       an agent says during this step can be heard until the next tick, so it makes no difference which agent goes first.

    3. The environment performs all of the actions at once, as described in [Movement].

    The reasoning behind this design is laid out in
    https://kevinclancy.github.io/modelling-computer-games/. *)

type t
(** A board on which a game is being played *)

val create : ?seed:int -> screen_size:Vec2.t -> Catalog.t -> Blueprint.t -> (t, string list) result
(** [create ?seed ~screen_size catalog blueprint] sets up a new game.

    ## Parameters

    * [seed] - Determines the outcome of all random choices. If omitted, every game is different.

    * [screen_size] - The dimensions, in pixels, of the screen that the game will be displayed on

    * [catalog] - Defines everything that the blueprint refers to by name

    * [blueprint] - The initial layout of the board. Playing the game does not modify it.

    ## Returns

    * [Ok board], or

    * [Error problems], describing each thing in the blueprint which the catalog doesn't define *)

val step : t -> Key.event list -> unit
(** [step board keys] advances [board] by one tick. [keys] lists the keys pressed and released since the previous tick, in
    order. Any exception raised by an agent passes through, after which [board] should only be stopped. *)

val stop : t -> unit
(** [stop board] ends the game, giving all scripts the opportunity to clean up *)

val set_screen_size : t -> Vec2.t -> unit
(** Informs cameras that the dimensions of the screen have changed *)

(** {1 Observing the board} *)

val layer_names : t -> string list
(** The name of each layer *)

val tiles : t -> string -> TileGrid.t
(** [tiles board layer_name] is the scenery of the given layer. Use [set_static_object] to modify it. *)

val puppets : t -> Puppet.t list
(** The body of each agent *)

val state_name : t -> string -> string
(** [state_name board agent_name] is the name of the state that the given agent is in *)

val viewports : t -> CameraAgent.viewport list
(** What the cameras display, from back to front *)

val draw_ambient_agents : t -> unit
(** Has each ambient agent draw itself to the screen *)

(** {1 Modifying the board} *)

val set_static_object : t -> Position.t -> TileGrid.tile -> unit
(** [set_static_object board pos tile] replaces the scenery at [pos].

    ## Requires

    * [pos] is on the board, and [tile] refers to a static object in the catalog *)

(* LAW:
   No two agents ever occupy the same position
*)

(* LAW:
   An agent's position changes by at most one cell per tick, and never into a cell which was
   solid, off the board, or occupied at the beginning of the tick
*)

(* LAW:
   A message sent on one tick is received on the next one
*)

(* LAW:
   Renaming agents (which changes the order that they're processed in) doesn't affect how the game plays out,
   except for the outcome of random choices
*)
