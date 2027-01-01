(** Colors with an alpha channel *)

type t
(** A color *)

val create : int -> int -> int -> int -> t
(** [create r g b a] is the color with the given red, green, blue, and alpha channels.
    Channels are clamped to the range 0-255. *)

val r : t -> int
val g : t -> int
val b : t -> int
val a : t -> int

val equal : t -> t -> bool

val to_int : t -> int
(** [to_int c] packs [c] into the number [0xRRGGBBAA] *)

val of_int : int -> t
(** [of_int n] unpacks a color from the lowest 32 bits of [n] *)

val white : t
val black : t
val red : t
val green : t
val blue : t
val yellow : t
val purple : t
val skyblue : t

(* LAW:
   For all channels r,g,b,a in the range 0-255,
     r (create r g b a) = r, and likewise for g, b, and a
*)

(* LAW:
   For all colors c, of_int (to_int c) = c
*)
