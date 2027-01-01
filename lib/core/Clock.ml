type t = {
  mutable unspent : float ;
  (** The number of seconds that have passed without being converted into ticks. Always less than the length of a tick. *)
}

let max_frame = 0.1

let create () : t =
  { unspent = 0. }

let advance (clock : t) (seconds : float) : int =
  let available = clock.unspent +. Float.min max_frame (Float.max 0. seconds) in
  let ticks = Float.to_int (available /. Config.seconds_per_tick) in
  clock.unspent <- available -. Float.of_int ticks *. Config.seconds_per_tick;
  ticks
