(** Types of scenery: things that occupy a cell but never do anything *)

type t = {
  name : string ;
  (** The name of the static object, which boards use to refer to it *)

  texture_name : string ;
  (** The texture that depicts the static object *)

  editor_texture_name : string ;
  (** The texture that depicts the static object in the editor. Differs from [texture_name] for
      objects that are invisible while playing. *)

  see_through : bool ;
  (** Do the transparent parts of the texture reveal the layers behind this one? If not, they're black. *)

  traversable : bool ;
  (** Can agents occupy the same cell as the static object? *)
}

let create ?(editor_texture_name : string option)
           ?(see_through : bool = false)
           ~(traversable : bool)
           (name : string)
           (texture_name : string) : t =
  (** [create ?editor_texture_name ?see_through ~traversable name texture_name] is a static object that looks the same in
      the editor as it does while playing, unless [editor_texture_name] is provided. It covers whatever is behind it,
      unless [see_through] is true. *)
  {
    name ;
    texture_name ;
    editor_texture_name = Option.value editor_texture_name ~default:texture_name ;
    see_through ;
    traversable
  }
