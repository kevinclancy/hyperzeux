let territory = "goblin woods"
(** The region that the goblin defends *)

let trespassing : bool Channel.t = Channel.create "trespassing"
(** Announces that the player has entered ([true]) or left ([false]) the goblin's territory *)

let border : RegionAgent.region_agent_class =
  (** Watches the goblin's territory on his behalf *)
  let watching : unit RegionAgent.State.blueprint = {
    (RegionAgent.State.empty "Watching") with
      on_event = (fun board () event ->
        let is_player (puppet : PuppetExternal.t) : bool =
          PuppetExternal.get_name puppet = Player.agent_name
        in
        begin match event with
        | Entered_by puppet -> if is_player puppet then board.send trespassing true
        | Exited_by puppet -> if is_player puppet then board.send trespassing false
        end;
        None
      )
  } in
  { name = territory ; initial_state = (fun () -> RegionAgent.State.create watching ()) }
