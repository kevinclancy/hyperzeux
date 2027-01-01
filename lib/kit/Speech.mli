(** Displays text in a speech box.

    The box is drawn by [SpeechCamera]. For it to work, a board must have a layer named "speech_box", and two regions on that
    layer, each consisting of one component: "speech_box", where the text goes, and "speech_name_tag", where the name of the
    speaker goes. *)

type command =
  | Display of { lines : string list ; speaker : PuppetExternal.t option ; acknowledged : unit Reply.t }
  (** Show the speech box and fill it with [lines], along with the name and color of [speaker] if there is one.
      [acknowledged] is fulfilled when the user indicates that they have finished reading. *)
  | Close
  (** Hide the speech box *)

val channel : command Channel.t
(** Controls the speech box *)

val say : BoardInterface.t -> ?speaker:PuppetExternal.t -> string list -> unit
(** [say board ?speaker lines] displays [lines] in the speech box, and waits until the user has finished reading them.
    The speech box remains open so that the speaker can say something else. *)

val say_as : Agent.context -> string list -> unit
(** [say_as context lines] is like [say], but the agent running the script is the speaker *)

val close : BoardInterface.t -> unit
(** [close board] hides the speech box. Call this when a conversation is over. *)
