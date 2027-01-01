type t = Puppet.t

let from (puppet : Puppet.t) : t = puppet

let get_name : t -> string = Puppet.get_name

let get_pos : t -> Position.t = Puppet.get_pos

let get_color : t -> Color.t = Puppet.get_public_color
