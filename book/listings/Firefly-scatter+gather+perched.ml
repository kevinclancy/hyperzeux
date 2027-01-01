let scatter : unit Channel.t = Channel.create "scatter"
(** Frightens every firefly that is following the player *)

let gather : unit Channel.t = Channel.create "gather"
(** Tells every firefly that is following the player to settle down on the shrine *)

let perched : string Channel.t = Channel.create "perched" ~expected_subscribers:1
(** Announces that the firefly with the given name has reached the shrine *)
