(** The means of playing music, which depends on the platform *)

module type S = sig
  type song
  (** A song that has been started and not yet stopped *)

  val start : string -> song option
  (** [start filename] starts playing the music file at [filename], or returns [None] if it can't be played *)

  val update : song -> unit
  (** Keeps a song playing. Must be called at least several times per second. *)

  val set_volume : song -> float -> unit
  (** [set_volume song volume] changes the volume of [song], where [volume] is between 0 and 1 *)

  val stop : song -> unit
  (** Stops a song, after which it can't be used anymore *)
end
