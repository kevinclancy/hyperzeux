type command =
  | Play of { filename : string ; fade_in : float }
  | Fade of { start_volume : float ; end_volume : float ; duration : float }
  | Stop

let channel : command Channel.t = Channel.create "music"

let play ?(fade_in : float = 0.) (board : BoardInterface.t) (filename : string) : unit =
  board.send channel (Play { filename ; fade_in })

let stop (board : BoardInterface.t) : unit =
  board.send channel Stop

let fade_out (board : BoardInterface.t) (duration : float) : unit =
  board.send channel (Fade { start_volume = 1. ; end_volume = 0. ; duration });
  Script.wait_seconds duration;
  stop board
