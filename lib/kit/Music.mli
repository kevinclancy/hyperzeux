(** Controls the background music.

    The music is played by the [Maestro] ambient agent. On a board without a Maestro, these do nothing. *)

type command =
  | Play of { filename : string ; fade_in : float }
  (** Start playing a music file, replacing whatever is currently playing.
      The volume rises from zero to its maximum over the course of [fade_in] seconds. *)
  | Fade of { start_volume : float ; end_volume : float ; duration : float }
  (** Gradually change the volume of the current song, where [0.] is silent and [1.] is as loud as possible.
      [duration] is in seconds. *)
  | Stop
  (** Stop playing music *)

val channel : command Channel.t
(** Controls the background music *)

val play : ?fade_in:float -> BoardInterface.t -> string -> unit
(** [play ?fade_in board filename] starts playing the music file at [filename], fading
    it in over [fade_in] seconds if provided *)

val fade_out : BoardInterface.t -> float -> unit
(** [fade_out board duration] fades out the current song over [duration] seconds, and then stops it.
    Returns once the song has stopped. *)

val stop : BoardInterface.t -> unit
(** [stop board] abruptly stops the current song *)
