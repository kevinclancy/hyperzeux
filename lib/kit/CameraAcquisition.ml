(** Takes control of cameras. See [Acquisition]. *)

include Acquisition.Make(struct
  include CameraAgent.State
  let board (board : CameraAgent.context) : BoardInterface.t = board
end)
