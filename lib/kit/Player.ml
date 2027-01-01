(** The agent that the user controls with the arrow keys *)

let agent_name = "player"
(** The level designer should give this name to the player's agent, so that other agents can find it *)

type data = {
  taps : Direction.t Queue.t ;
  (** Arrow keys that have been pressed but not responded to. Each results in at least one step,
      even if the key was released before the player got the chance to take it. *)

  mutable held : Direction.t list ;
  (** The arrow keys currently held down, most recently pressed first *)
}

let direction_of_key (key : Key.t) : Direction.t option =
  match key with
  | Up -> Some North
  | Right -> Some East
  | Down -> Some South
  | Left -> Some West
  | Space -> None

let walking : data Agent.State.blueprint = {
  (Agent.State.empty "Walking") with
    script = (fun { me ; _ } data ->
      while true do
        match Queue.take_opt data.taps, data.held with
        | Some d, _ | None, d :: _ ->
          ignore (Walking.try_walk me d)
        | None, [] ->
          Script.wait 1
      done
    ) ;

    on_key_pressed = (fun _ data key ->
      Option.iter (fun d ->
        Queue.push d data.taps;
        data.held <- d :: data.held
      ) (direction_of_key key);
      None
    ) ;

    on_key_released = (fun _ data key ->
      Option.iter (fun d ->
        data.held <- List.filter (fun held -> held <> d) data.held
      ) (direction_of_key key);
      None
    )
}

let agent_class : Agent.agent_class = {
  name = "player" ;
  sprite = Facing {
    north = "global/characters/woman1_north.png" ;
    east = "global/characters/woman1_east.png" ;
    south = "global/characters/woman1_south.png" ;
    west = "global/characters/woman1_west.png"
  } ;
  color = Color.skyblue ;
  speed = 0.8 ;
  initial_state = (fun () -> Agent.State.create walking { taps = Queue.create () ; held = [] })
}
