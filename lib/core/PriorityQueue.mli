(** Mutable priority queues with integer priorities *)

type 'a t
(** A collection of elements of type ['a], each with a priority *)

val create : unit -> 'a t
(** An empty queue *)

val is_empty : 'a t -> bool

val push : 'a t -> int -> 'a -> unit
(** [push q priority v] adds [v] to [q] in O(log n) time *)

val pop : 'a t -> (int * 'a) option
(** [pop q] removes an element with the lowest priority in O(log n) time and returns it along with its priority,
    or returns [None] if [q] is empty *)

(* LAW:
   Popping until the queue is empty produces exactly the elements that were pushed,
   in nondecreasing order of priority
*)
