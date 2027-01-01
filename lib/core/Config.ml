(** Constants that fix the scale of the game world *)

let char_width = 8
(** The width of a board cell in pixels *)

let char_height = 14
(** The height of a board cell in pixels *)

let char_width_f = Float.of_int char_width
let char_height_f = Float.of_int char_height

let ticks_per_second = 60
(** How many times per second the simulation advances, regardless of frame rate *)

let seconds_per_tick = 1.0 /. Float.of_int ticks_per_second

let speed = 10.0
(** The number of actions per second performed by an agent of speed [1.0] *)

let max_layer_size = 1000
(** The greatest width or height of a layer, in cells. Chosen so that a layer's picture
    fits into a single GPU texture. *)

let ticks_of_seconds (seconds : float) : int =
  (** The number of ticks that best approximates a duration of [seconds] *)
  max 0 (Float.to_int (Float.round (seconds *. Float.of_int ticks_per_second)))
