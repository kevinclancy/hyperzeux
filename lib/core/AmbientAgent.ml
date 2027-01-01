(** Agents which have no body, such as the one in charge of playing music.

    See [StateMachine] for how their behavior is described. *)

type context = BoardInterface.t
(** What an ambient agent's scripts and callbacks have access to *)

type event = |
(** Nothing happens to ambient agents, besides receiving messages and key presses *)

module State = StateMachine.Make(struct
  type nonrec context = context
  type nonrec event = event

  type view = unit
  (** Ambient agents display things by drawing them directly to the screen whenever their view is evaluated *)

  let blank = ()
end)
(** The states that an ambient agent can be in *)

type ambient_agent_class = {
  name : string ;
  (** The name of the ambient agent class *)

  initial_state : unit -> State.t ;
  (** Creates the state that each new agent of this class starts out in *)
}
(** A type of ambient agent that can be added to a board using the editor *)
