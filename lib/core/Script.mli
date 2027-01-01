(** Coroutines which control agents over the course of many ticks.

    A script is an ordinary OCaml function that occasionally calls [submit], or one of the functions built on top
    of it, such as [wait]. Each call suspends the script until a later tick, so scripts can be nested
    and sequenced like any other functions.

    Everything that a script does between two calls to [submit] happens at a single instant of game time. A script must
    therefore never run forever without calling it: that would freeze the whole game. For example, [while true do () done]
    hangs, whereas [while true do wait 1 done] does not. *)

(** {1 For writing scripts} *)

exception Cancelled
(** Raised from [submit] if the agent abandons its script while the script is suspended, which happens when the agent
    changes state. Scripts that need to clean up can do so using [Fun.protect]. *)

val submit : Action.t -> Action.result
(** [submit action] requests [action] from the environment, and returns with the outcome once the agent is ready
    to act again. After waiting, that's on the next tick. After walking, it depends on the agent's speed.

    Precondition: called from within a script *)

val wait : int -> unit
(** [wait n] waits for [n] ticks. If [n] isn't positive, it returns immediately. *)

val wait_seconds : float -> unit
(** [wait_seconds s] waits for the number of ticks that fits best into [s] seconds *)

val wait_until : (unit -> bool) -> unit
(** [wait_until condition] waits until the first tick on which [condition ()] is true *)

val await : 'a Reply.t -> 'a
(** [await reply] waits until [reply] has arrived, and returns the answer *)

(** {1 For running scripts} *)

type 'a t
(** A script which, if it ever finishes, produces a result of type ['a] *)

type 'a progress =
  | Submitted of Action.t
  (** The script has submitted an action and is now suspended *)
  | Finished of 'a
  (** The script has returned *)

val create : (unit -> 'a) -> 'a t
(** [create f] is a script which will run [f ()] when it is first resumed *)

val resume : 'a t -> Action.result -> 'a progress
(** [resume script result] runs [script] until it either submits another action or finishes.
    [result] is the outcome of the last action that it submitted; it is ignored the first time around.
    Exceptions raised by the script pass through.

    Precondition: [script] has neither finished, raised an exception, nor been cancelled *)

val cancel : 'a t -> unit
(** [cancel script] abandons [script], raising [Cancelled] at the point where it is suspended so that it can clean up.
    Does nothing if [script] never started or is already over. *)

(* LAW:
   If f calls submit n times and then returns v, then the first n resumptions of (create f)
   produce Submitted, and the one after that produces Finished v
*)
