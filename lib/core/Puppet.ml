type t = {
  name : string ;
  mutable pos : Position.t ;
  mutable color : Color.t ;

  mutable public_color : Color.t ;
  (** The value that [color] had at the beginning of the current tick *)

  mutable facing : Direction.t ;
  mutable sprite : Sprite.t ;
}

type controls = {
  move : Position.t -> unit ;
  publish_color : unit -> unit ;
}

let create (name : string) (pos : Position.t) (color : Color.t) (sprite : Sprite.t) : t * controls =
  let puppet = { name ; pos ; color ; public_color = color ; facing = South ; sprite } in
  let controls = {
    move = (fun pos -> puppet.pos <- pos) ;
    publish_color = (fun () -> puppet.public_color <- puppet.color)
  } in
  (puppet, controls)

let get_name (puppet : t) : string =
  puppet.name

let get_pos (puppet : t) : Position.t =
  puppet.pos

let get_color (puppet : t) : Color.t =
  puppet.color

let set_color (puppet : t) (color : Color.t) : unit =
  puppet.color <- color

let get_public_color (puppet : t) : Color.t =
  puppet.public_color

let get_facing (puppet : t) : Direction.t =
  puppet.facing

let set_facing (puppet : t) (facing : Direction.t) : unit =
  puppet.facing <- facing

let set_sprite (puppet : t) (sprite : Sprite.t) : unit =
  puppet.sprite <- sprite

let set_texture (puppet : t) (texture_name : string) : unit =
  puppet.sprite <- Still texture_name

let get_texture (puppet : t) : string =
  Sprite.texture_name puppet.sprite puppet.facing
