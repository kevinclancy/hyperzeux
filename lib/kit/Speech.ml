type command =
  | Display of { lines : string list ; speaker : PuppetExternal.t option ; acknowledged : unit Reply.t }
  | Close

let channel : command Channel.t = Channel.create "speech"

let say (board : BoardInterface.t) ?(speaker : PuppetExternal.t option) (lines : string list) : unit =
  let acknowledged = Reply.create () in
  board.send channel (Display { lines ; speaker ; acknowledged });
  Script.await acknowledged

let say_as ({ board ; me } : Agent.context) (lines : string list) : unit =
  say board ~speaker:(PuppetExternal.from me) lines

let close (board : BoardInterface.t) : unit =
  board.send channel Close
