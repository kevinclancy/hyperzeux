(** Turns a picture made out of characters into a board.

    Boards are usually drawn using the editor. This is for boards that would rather live next to the code that
    depends on them, such as the examples in the book. *)

open Hyperzeux

type symbol =
  | Scenery of string * Color.t
  (** [Scenery (object_name, color)] fills the cell with a static object *)
  | Agent of string * Agent.agent_class
  (** [Agent (name, agent_class)] puts an agent in the cell *)
  | Waypoint of string
  (** [Waypoint name] puts a waypoint in the cell *)
  | Region of string
  (** [Region name] stretches the region named [name] so that it includes the cell. The
      region is the smallest rectangle containing all of the cells marked with it. *)

val player : symbol
(** The agent controlled by the user *)

val tile : string -> symbol
(** [tile object_name] is scenery in its original colors *)

val board : legend:(char * symbol list) list -> string list -> Blueprint.t
(** [board ~legend rows] is a board whose main layer looks like [rows], each of which is a row of cells. It also has
    everything from [GlobalBundle.starter_board], except for the player.

    ## Parameters

    * [legend] - What each character stands for. Characters that aren't listed are empty cells.

    * [rows] - Strings of equal length

    Raises [Invalid_argument] if [rows] is empty, or if its strings have different lengths *)

(* LAW:
   The cell in column x and row y of the main layer is described by the character (List.nth rows y).[x]
*)
