let wait_for ?(seconds : int = 60)
             (pilot : t)
             (description : string)
             (condition : unit -> bool) : unit =
  (** Lets time pass until [condition ()] is true. Fails if it takes too long. *)
  let rec loop (ticks : int) : unit =
    if not (condition ()) then
      if ticks = 0 then failwith ("timed out while waiting for this: " ^ description)
      else begin
        run pilot 1;
        loop (ticks - 1)
      end
  in
  loop (seconds * Config.ticks_per_second)

let tap (pilot : t) (key : Key.t) : unit =
  (** Presses and releases a key, and then gives the game some time to react *)
  Board.step pilot.board [ Pressed key ; Released key ];
  run pilot 10

let read_speech (pilot : t) : unit =
  (** Waits for somebody to start talking, and then presses Space until they're finished *)
  wait_for pilot "somebody speaks" (fun () -> speaking pilot);
  while speaking pilot do
    tap pilot Space
  done
