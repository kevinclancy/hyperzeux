(** Questions which the user must answer before continuing to edit *)

type t
(** A dialog *)

type choice = {
  label : string ;

  image : (string * Color.t) option ;
  (** The name and color of an image to display next to the label *)

  choose : unit -> unit ;
  (** What to do if the user picks this *)
}

val prompt : ?initial:string -> string -> (string -> (unit, string) result) -> t
(** [prompt ?initial question submit] asks the user to type something, where [initial] is already filled in.
    When they press enter, [submit text] is called. If it returns [Error reason], the user is told the reason and can try again. *)

val search : string -> (string -> choice list) -> t
(** [search question find] lets the user pick one of the choices listed by [find text], where [text]
    is whatever they have typed so far *)

val ask : string list -> choice list -> t
(** [ask lines choices] displays [lines] and offers a button for each of [choices] *)

type outcome =
  | Unanswered
  (** The dialog should be displayed again on the next frame *)
  | Dismissed
  (** The user pressed escape *)
  | Answered of (unit -> (unit, string) result)
  (** Call the function to act on the answer. If it returns [Error reason], call [complain]
      with the reason and keep displaying the dialog. *)

val draw : t -> Assets.t -> Input.t -> outcome
(** [draw dialog assets input] draws the dialog and lets the user interact with it *)

val complain : t -> string -> unit
(** [complain dialog reason] tells the user why their answer was unacceptable *)
