(** The player's character, who stands still while somebody is speaking *)

open Hyperzeux
module State = Agent.State

let rec walking : Player.data State.blueprint = {
  Player.walking with
    handlers = (fun keys -> [
      State.on Speech.channel (fun _ command ->
        match command with
        | Display _ -> Some (State.create listening keys)
        | Close -> None
      )
    ])
}

and listening : Player.data State.blueprint = {
  (* Keeps track of which keys are held down, but doesn't act on them *)
  Player.walking with
    name = "Listening" ;
    script = (fun _ _ -> ()) ;

    handlers = (fun keys -> [
      State.on Speech.channel (fun _ command ->
        match command with
        | Display _ -> None
        | Close ->
          Queue.clear keys.taps;
          Some (State.create walking keys)
      )
    ])
}

let agent_class : Agent.agent_class = {
  Player.agent_class with
    name = "traveler" ;
    initial_state = (fun () -> State.create walking { taps = Queue.create () ; held = [] })
}
