(** Lets one agent's script take control of another agent for a while.

    This is meant for interactions that involve several agents over many ticks, such as conversations and cutscenes. Instead
    of splitting the interaction across all of the agents involved, a single script (typically run by a region agent)
    acquires each of them and tells them what to do.

    An agent decides for itself when it can be acquired, by including [handler] in the handlers of certain states. *)

module type STATE = sig
  (** The states of some kind of agent *)

  include StateMachine.S

  val board : context -> BoardInterface.t
  (** The board that an agent lives on *)
end

module Make (State : STATE) : sig
  type 'data channel
  (** The address of an agent that can be acquired. The commands given to the agent have access to
      data of type ['data], such as the point that a camera is aimed at. *)

  type 'data lease
  (** Exclusive control over an agent *)

  val create : string -> 'data channel
  (** [create name] creates an address for acquiring some agent. [name] describes it to humans. *)

  (** {1 For the agent being acquired} *)

  val handler : ?view:(State.context -> 'data -> State.view) ->
                return_state:('data -> State.t) ->
                'data channel -> 'data -> State.handler
  (** [handler ?view ~return_state channel data] makes an agent available for acquisition using [channel]. While
      it is acquired, the agent does nothing except obey commands.

      ## Parameters

      * [view] - What the agent displays while it is acquired. Blank by default.

      * [return_state] - Creates the state that the agent enters after being released

      * [data] - What to provide to commands, and to [view] and [return_state] *)

  (** {1 For the script doing the acquiring} *)

  val acquire : BoardInterface.t -> 'data channel -> 'data lease
  (** [acquire board channel] waits until the agent addressed by [channel] is available and then takes control of it.

      Prefer [with_acquired], which ensures that the agent is released. *)

  val release : BoardInterface.t -> 'data lease -> unit
  (** [release board lease] lets the agent go back to what it was doing. Any commands that the agent
      hasn't finished are abandoned, and any commands sent using [lease] afterward are ignored. *)

  val with_acquired : BoardInterface.t -> 'data channel -> ('data lease -> 'a) -> 'a
  (** [with_acquired board channel f] acquires the agent addressed by [channel], calls [f] with the lease, and
      then releases the agent, even if [f] is cancelled or raises an exception *)

  val send_command : BoardInterface.t -> 'data lease -> (State.context -> 'data -> unit) -> unit Reply.t
  (** [send_command board lease script] tells the agent to run [script] once it has finished all previous commands.
      Returns immediately; the reply arrives when [script] is finished.

      Precondition: [script] doesn't call [set_state] *)

  val perform_command : BoardInterface.t -> 'data lease -> (State.context -> 'data -> unit) -> unit
  (** [perform_command board lease script] is like [send_command], but waits until [script] is finished *)

  (* LAW:
     At most one unreleased lease exists for each agent
  *)

  (* LAW:
     An agent acquired using (with_acquired board channel f) returns to [return_state data] on the tick after f
     returns, raises an exception, or is cancelled, provided that the board is still running
  *)
end
