(** Composable descriptions of how to convert values to and from compact binary data.

    A codec pairs a writer with the reader that undoes it. Building large codecs out of small ones, rather than writing
    each direction by hand, guarantees that the two directions agree with each other. *)

type 'a t
(** A binary format for values of type ['a] *)

val encode : 'a t -> 'a -> string
(** [encode codec v] is the binary representation of [v] *)

val decode : 'a t -> string -> ('a, string) result
(** [decode codec data] is the value represented by [data], or [Error reason] if [data] doesn't represent one *)

(** {1 Basic codecs} *)

val int : int t
(** An integer. Integers close to zero take up less space: those between -64 and 63 take up one byte. *)

val float : float t
val string : string t

(** {1 Combining codecs} *)

val pair : 'a t -> 'b t -> ('a * 'b) t
val option : 'a t -> 'a option t
val list : 'a t -> 'a list t

val runs : 'a t -> 'a array t
(** [runs codec] is a format for arrays which stores runs of consecutive equal elements once, along with a count *)

val map : 'a t -> 'a Common.StringMap.t t
(** [map codec] is a format for string maps whose values are represented using [codec] *)

val convert : ('b -> 'a) -> ('a -> 'b) -> 'a t -> 'b t
(** [convert to_a of_a codec] represents a value [v] of type ['b] by representing [to_a v] using [codec].
    If [of_a] raises [Invalid_argument] then decoding fails.

    ## Requires

    * [of_a (to_a v) = v] *)

(* LAW:
   For every codec c built using the above functions and every value v, decode c (encode c v) = Ok v
*)

(* LAW:
   For every codec c and string s, decode c s returns, rather than raising an exception
*)
