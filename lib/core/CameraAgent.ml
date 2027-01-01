(** Agents which decide what part of the board is displayed.

    See [StateMachine] for how their behavior is described. *)

type context = BoardInterface.t
(** What a camera's scripts and callbacks have access to *)

type event = |
(** Nothing happens to cameras, besides receiving messages and key presses *)

type viewport = {
  layer : string ;
  (** The name of the layer to display *)

  pos : Vec2.t ;
  (** The point of the layer to display at the top-left corner of the screen, in pixels *)

  scale : float ;
  (** How many times larger than its actual size to display the layer *)
}
(** A view of a single layer *)

module State = StateMachine.Make(struct
  type nonrec context = context
  type nonrec event = event

  type view = viewport list
  (** The layers to display, from back to front; for example, a user interface layer should be listed last *)

  let blank = []
end)
(** The states that a camera can be in *)

type camera_class = {
  name : string ;
  (** The name of the camera class *)

  initial_state : unit -> State.t ;
  (** Creates the state that the camera starts out in *)
}
(** A type of camera. Every board gets one camera of each class that the game defines. *)
