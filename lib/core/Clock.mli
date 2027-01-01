(** Decides how many ticks should happen during each frame, so that the game runs at the same speed on every computer *)

type t
(** A clock, which remembers the time that hasn't been accounted for yet *)

val create : unit -> t

val advance : t -> float -> int
(** [advance clock seconds] is the number of ticks to perform now that [seconds] more seconds of real time have passed.

    If a single frame takes longer than [max_frame] seconds, the rest of it is ignored: it's better for a struggling
    computer to slow down than to fall further and further behind. *)

val max_frame : float

(* LAW:
   If no frame is longer than max_frame, then the total number of ticks differs from
   (total seconds * Config.ticks_per_second) by at most one
*)
