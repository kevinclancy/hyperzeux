(** State machines whose states can run scripts: the "brains" shared by every kind of agent.

    At each moment, an agent is in one state. The state determines which script the agent runs, which messages
    it listens to, and how it reacts to things that happen to it. Any of these can send the agent into another state,
    at which point the old state's script is abandoned. *)

module type KIND = sig
  (** What distinguishes one kind of agent from another *)

  type context
  (** What an agent of this kind has access to *)

  type event
  (** The things that can happen to an agent of this kind *)

  type view
  (** What an agent of this kind contributes to the display *)

  val blank : view
  (** The view of an agent that contributes nothing *)
end

module type S = sig
  type context
  type event
  type view

  (** {1 For writing agents} *)

  type t
  (** A state, including any private data that goes along with it.

      A state carries the progress of its script, so it belongs to one agent at a time. Call [create] again
      to obtain a fresh one rather than re-using an old one. *)

  type handler
  (** A reaction to messages on a particular channel *)

  val on : 'msg Channel.t -> (context -> 'msg -> t option) -> handler
  (** [on channel f] subscribes to [channel]. Each message [msg] is handled by calling [f context msg], which returns
      either the state to change to or [None] to stay in the current state. *)

  type 's blueprint = {
    name : string ;
    (** The name of the state *)

    script : context -> 's -> unit ;
    (** Runs while the agent is in this state. Once it returns, the agent stays in this state without doing anything. *)

    handlers : 's -> handler list ;
    (** The channels that the agent listens to while it is in this state *)

    on_event : context -> 's -> event -> t option ;
    (** Called when something happens to the agent. Returns the state to change to, if any. *)

    on_key_pressed : context -> 's -> Key.t -> t option ;
    (** Called when the user presses a key. Returns the state to change to, if any. *)

    on_key_released : context -> 's -> Key.t -> t option ;
    (** Called when the user releases a key. Returns the state to change to, if any. *)

    assert_invariants : context -> 's -> unit ;
    (** Called on each tick to check the assumptions that this state makes. Should raise an exception if one is violated. *)

    view : context -> 's -> view ;
    (** What to display while the agent is in this state. Called between ticks, so it sees the board exactly as it is
        about to be drawn. Must not change anything. *)
  }
  (** A description of a state, where ['s] is the type of the state's private data *)

  val empty : string -> 's blueprint
  (** [empty name] describes a state named [name] that does nothing at all. Use it as a starting point:
      [{ (empty "Sleeping") with on_event = ... }] *)

  val create : 's blueprint -> 's -> t
  (** [create blueprint data] is a state described by [blueprint] with private data [data] *)

  val name : t -> string
  (** The name of a state *)

  val set_state : t -> 'a
  (** [set_state s] ends the current script and changes to state [s]. It never returns.

      Precondition: called from within a script *)

  (** {1 For running agents} *)

  module Runner : sig
    type state := t

    type t
    (** An agent's brain: the state that it is currently in *)

    val create : context -> state -> t
    (** [create context state] starts out in [state] *)

    val state_name : t -> string
    (** The name of the current state *)

    val subscribes_to : t -> 'msg Channel.t -> bool
    (** Does the current state listen to the given channel? *)

    val receive : t -> event list -> PostOffice.letter list -> Key.event list -> unit
    (** [receive runner events letters keys] reacts to each event, then each letter, and then each key event, changing
        states as needed. Each stimulus is handled by whichever state the agent is in when its turn comes. *)

    val resume : t -> Action.result -> Action.t option
    (** [resume runner result] resumes the current state's script, where [result] is the outcome of its last action.
        Returns the next action submitted by the script. Returns [None] if the script has finished or changed states. *)

    val view : t -> view
    (** What the current state displays *)

    val stop : t -> unit
    (** Abandons the current script, letting it clean up *)
  end
end

module Make (Kind : KIND) : S with type context = Kind.context
                               and type event = Kind.event
                               and type view = Kind.view
