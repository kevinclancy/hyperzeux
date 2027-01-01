(** Types of scenery: things that occupy a cell but never do anything *)

type t = {
  name : string ;
  (** The name of the static object, which boards use to refer to it *)

  texture_name : string ;
  (** The texture that depicts the static object *)

  editor_texture_name : string ;
  (** The texture that depicts the static object in the editor. Differs from [texture_name] for
      objects that are invisible while playing. *)

  traversable : bool ;
  (** Can agents occupy the same cell as the static object? *)
}

let create ?(editor_texture_name : string option) ~(traversable : bool) (name : string) (texture_name : string) : t =
  (** [create ?editor_texture_name ~traversable name texture_name] is a static object that looks the same in
      the editor as it does while playing, unless [editor_texture_name] is provided *)
  {
    name ;
    texture_name ;
    editor_texture_name = Option.value editor_texture_name ~default:texture_name ;
    traversable
  }
