(** Carries information between agents, taking exactly one tick to do so.

    All agents that act on the same tick are considered to act at the same instant, so nothing that one agent does
    on a tick can be noticed by another agent until the next one. This is true of both forms of communication:

    * Messages, which are broadcast along a [Channel.t]

    * Replies, which answer a question asked by a single agent *)

module Reply : sig
  type 'a t
  (** A slot for an answer that hasn't necessarily arrived yet. To ask a question, create a reply and send it
      as part of a message; whoever receives the message can then fulfil it. *)

  val create : unit -> 'a t
  (** A reply which has not arrived *)

  val peek : 'a t -> 'a option
  (** The answer, or [None] if it hasn't arrived *)
end

type t
(** A post office, serving a single board *)

type letter =
  | Letter : 'msg Channel.t * 'msg -> letter
  (** A message along with the channel it was sent on *)

val create : Random.State.t -> t
(** [create rng] is an empty post office, which uses [rng] to decide the order that letters are read in *)

val send : t -> sender:int -> 'msg Channel.t -> 'msg -> unit
(** [send post ~sender channel msg] stages [msg] for delivery on the next tick.
    [sender] identifies the agent that sent it. *)

val fulfil : t -> 'a Reply.t -> 'a -> unit
(** [fulfil post reply answer] stages [answer] to arrive at [reply] on the next tick.
    If [reply] is fulfilled more than once, only the first answer counts. *)

val next_tick : t -> unit
(** [next_tick post] delivers everything staged since the last call, and discards the letters delivered by it *)

val arrivals : t -> letter list
(** [arrivals post] lists the letters delivered by the last call to [next_tick].

    Letters sent by different agents are interleaved randomly, and differently for each call, because they were sent at
    the same instant. Letters from a single agent are listed in the order that it sent them. *)

(* LAW:
   A letter is in [arrivals post] iff it was sent between the last two calls to [next_tick post]
*)

(* LAW:
   If an agent sends m1 before m2 on the same tick, then m1 comes before m2 in every list of arrivals
*)

(* LAW:
   Reply.peek r changes only during next_tick, and never changes once it is not None
*)
