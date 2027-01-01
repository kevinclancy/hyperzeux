let ask_progress : int Reply.t Channel.t =
  Channel.create "ask_progress" ~expected_subscribers:1
(** Asks how many fireflies have reached the shrine *)

let advice (found : int) : string list =
  match found with
  | 0 ->
    [ "Three fireflies once lived in the lantern." ;
      "Walk into one, and it will follow you." ;
      "Then bring it here to the shrine." ]
  | 1 ->
    [ "One is home! Beware of the goblin in the" ;
      "northern woods. If he catches you, your" ;
      "fireflies will scatter." ]
  | _ ->
    [ "Only one left! If the grove is shut, find" ;
      "something heavy to put on the plate." ]
