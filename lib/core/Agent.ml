(** Agents which have a physical body and occupy a cell of the board, such as people.

    See [StateMachine] for how their behavior is described. *)

type context = {
  board : BoardInterface.t ;
  (** The board that the agent lives on *)

  me : Puppet.t ;
  (** The agent's own body *)
}
(** What an agent's scripts and callbacks have access to *)

type event =
  | Bumped_by of PuppetExternal.t
  (** Another agent tried to walk into this one *)

module State = StateMachine.Make(struct
  type nonrec context = context
  type nonrec event = event
  type view = unit
  let blank = ()
end)
(** The states that an agent can be in *)

type agent_class = {
  name : string ;
  (** The name of the agent class *)

  sprite : Sprite.t ;
  (** What agents of this class initially look like *)

  color : Color.t ;
  (** The color that the editor suggests for agents of this class *)

  speed : float ;
  (** How quickly agents of this class act by default. An agent with speed [1.0] can
      walk [Config.speed] cells per second. *)

  initial_state : unit -> State.t ;
  (** Creates the state that each new agent of this class starts out in *)
}
(** A type of agent that can be placed on the board using the editor *)
