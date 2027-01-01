(** Named, typed channels for broadcasting messages between agents.

    A channel is only an address: it holds no messages and no list of subscribers. Messages in transit belong to
    the board that they were sent on (see [PostOffice]), so channels can be safely defined at the top level of
    a module and shared by every board. *)

type 'msg t
(** A channel whose message type is ['msg] *)

val create : ?expected_subscribers:int -> string -> 'msg t
(** [create ?expected_subscribers name] creates a channel named [name], distinct from all existing channels.

    If [expected_subscribers] is provided, the board raises an error when a message arrives and the number of
    agents subscribed to the channel doesn't match. This is useful for catching messages that nobody hears. *)

val name : 'msg t -> string
(** The name of the channel, which is only used to describe it to humans *)

val expected_subscribers : 'msg t -> int option
(** The number of subscribers declared when the channel was created *)

val same : 'a t -> 'b t -> ('a, 'b) Type.eq option
(** [same a b] is a proof that [a] and [b] have the same message type if they are the same channel,
    or [None] if they are different channels *)
