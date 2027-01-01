(** Plays a game without opening a window, by pressing keys and watching what happens.

    Time only passes when one of these functions lets it, so nothing happens in the game between two calls. *)

open Hyperzeux

type t = {
  board : Board.t ;
  (** The game being played. Pass it to [Board.stop] when you're finished with it. *)

  catalog : Catalog.t ;
  (** Defines everything that the board refers to by name *)
}
(** A game in progress *)

val start : ?seed:int -> ?screen_size:Vec2.t -> Bundle.t list -> Blueprint.t -> t
(** [start ?seed ?screen_size bundles blueprint] starts a game on the board described by [blueprint].

    ## Parameters

    * [seed] - Determines the outcome of all random choices, including those that scripts make using OCaml's [Random] module.
               The same seed always leads to the same game. [1] by default.

    * [screen_size] - The dimensions, in pixels, of the imaginary screen. 1600 by 900 by default.

    * [bundles] - Define everything that the blueprint refers to by name

    Raises [Failure] if the blueprint refers to something that isn't in [bundles] *)

(** {1 Letting time pass} *)

val run : t -> int -> unit
(** [run pilot ticks] lets [ticks] ticks pass without pressing or releasing any keys. There are
    [Config.ticks_per_second] ticks in a second. *)

val wait_for : ?seconds:int -> t -> string -> (unit -> bool) -> unit
(** [wait_for ?seconds pilot description condition] lets time pass until [condition ()] is true. It's checked before each
    tick, so no time passes if it's already true.

    ## Parameters

    * [seconds] - How much time to allow, measured in game time. [60] by default.

    * [description] - What we're waiting for, such as ["the elder speaks"]. Only used in the error message.

    Raises [Failure] if time runs out *)

val tap : t -> Key.t -> unit
(** [tap pilot key] presses and releases [key], and then lets ten ticks pass so that the game can react *)

(** {1 Looking around} *)

val puppet : t -> string -> Puppet.t
(** [puppet pilot name] is the body of the agent named [name].

    Raises [Not_found] if there's no such agent *)

val position : t -> string -> Position.t
(** [position pilot name] is where the agent named [name] is now.

    Raises [Not_found] if there's no such agent *)

val state : t -> string -> string
(** [state pilot name] is the name of the state that the agent named [name] is in, such as ["Wandering"].

    Raises [Not_found] if there's no such agent *)

val is_open : t -> Cell.t -> bool
(** [is_open pilot cell] Could somebody step into [cell]? True if [cell] contains neither solid scenery nor an agent.
    Looks at the world's main layer.

    Precondition: [cell] is inside the world *)

val mentions : t -> string -> string -> bool
(** [mentions pilot layer phrase] Is [phrase] written somewhere on the layer named [layer]? It has to fit on a single row.
    To find out what somebody is saying, use [SpeechCamera.layer].

    Raises [Not_found] if there's no such layer *)

val speaking : t -> bool
(** Is the speech box on the screen? *)

(** {1 Doing things} *)

val read_speech : t -> unit
(** Waits for the speech box to open, and then taps Space until it closes.

    Raises [Failure] if nobody speaks within a minute of game time *)

val press_toward : t -> Direction.t -> unit
(** [press_toward pilot d] taps the arrow key that points in direction [d]. The player takes a step, or bumps into
    whatever is in the way. *)

val step_toward : t -> Cell.t -> unit
(** [step_toward pilot goal] has the player take one step along a shortest route to [goal], going around solid scenery and
    other agents. If there's no route at the moment, or the player is already there, lets ten ticks pass instead.

    Precondition: [goal] is inside the world *)

val walk_to : t -> int -> int -> unit
(** [walk_to pilot x y] has the player walk to column [x] and row [y] of the world. The route is reconsidered after each
    step, since other agents may have moved.

    Precondition: the cell is inside the world

    Raises [Failure] if the player hasn't arrived after 400 tries, each of which is a step or a short wait *)
