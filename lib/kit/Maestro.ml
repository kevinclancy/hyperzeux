type fade = {
  start_volume : float ;
  end_volume : float ;

  duration : int ;
  (** The total number of ticks that the fade takes *)

  mutable elapsed : int ;
  (** The number of ticks since the fade began *)
}

type playing_data = {
  filename : string ;
  (** The music file being played *)

  mutable fade : fade option ;
  (** The fade in progress, if any *)
}

let create_fade (start_volume : float) (end_volume : float) (seconds : float) : fade =
  { start_volume ; end_volume ; duration = Config.ticks_of_seconds seconds ; elapsed = 0 }

let volume (fade : fade) : float =
  (** The current volume according to [fade] *)
  if fade.elapsed >= fade.duration then fade.end_volume
  else
    let progress = Float.of_int fade.elapsed /. Float.of_int fade.duration in
    fade.start_volume +. progress *. (fade.end_volume -. fade.start_volume)

let ambient_agent_class (module Player : MusicPlayer.S) : AmbientAgent.ambient_agent_class =
  let module State = AmbientAgent.State in

  let rec idle : unit State.blueprint = {
    (State.empty "Idle") with
      handlers = (fun () -> [
        State.on Music.channel (fun _ command ->
          match command with
          | Play { filename ; fade_in } ->
            Some (State.create playing { filename ; fade = Some (create_fade 0. 1. fade_in) })
          | Fade _ | Stop ->
            None
        )
      ])
  }

  and playing : playing_data State.blueprint = {
    (State.empty "Playing") with
      script = (fun _ data ->
        match Player.start data.filename with
        | None ->
          State.set_state (State.create idle ())
        | Some song ->
          Fun.protect ~finally:(fun () -> Player.stop song) (fun () ->
            while true do
              Option.iter (fun fade ->
                Player.set_volume song (volume fade);
                if fade.elapsed >= fade.duration then data.fade <- None;
                fade.elapsed <- fade.elapsed + 1
              ) data.fade;
              Player.update song;
              Script.wait 1
            done
          )
      ) ;

      handlers = (fun data -> [
        State.on Music.channel (fun _ command ->
          match command with
          | Play { filename ; fade_in } ->
            Some (State.create playing { filename ; fade = Some (create_fade 0. 1. fade_in) })
          | Fade { start_volume ; end_volume ; duration } ->
            data.fade <- Some (create_fade start_volume end_volume duration);
            None
          | Stop ->
            Some (State.create idle ())
        )
      ])
  } in

  { name = "Maestro" ; initial_state = (fun () -> State.create idle ()) }
