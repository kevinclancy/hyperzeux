(** Agents which watch over a region of the board.

    See [StateMachine] for how their behavior is described. *)

type context = BoardInterface.t
(** What a region agent's scripts and callbacks have access to *)

type event =
  | Entered_by of PuppetExternal.t
  (** A puppet walked into the region *)
  | Exited_by of PuppetExternal.t
  (** A puppet walked out of the region *)

module State = StateMachine.Make(struct
  type nonrec context = context
  type nonrec event = event
  type view = unit
  let blank = ()
end)
(** The states that a region agent can be in *)

type region_agent_class = {
  name : string ;
  (** The name of the region agent class. Every region with the same name gets an agent of this class. *)

  initial_state : unit -> State.t ;
  (** Creates the state that each new agent of this class starts out in *)
}
(** A type of region agent *)
