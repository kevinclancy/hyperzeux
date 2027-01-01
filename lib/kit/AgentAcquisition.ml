(** Takes control of agents that have bodies. See [Acquisition]. *)

include Acquisition.Make(struct
  include Agent.State
  let board ({ board ; _ } : Agent.context) : BoardInterface.t = board
end)
