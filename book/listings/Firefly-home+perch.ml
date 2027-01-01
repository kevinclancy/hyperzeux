let home (me : Puppet.t) : string =
  (** The waypoint that a firefly flies around *)
  Puppet.get_name me ^ " home"

let perch (me : Puppet.t) : string =
  (** The waypoint on the shrine which belongs to a firefly *)
  Puppet.get_name me ^ " perch"
