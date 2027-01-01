(** Images containing a character set, which allow text to be written into the cells of a layer *)

type t = {
  prefix : string ;
  (** The character with code [n] is available as a texture, and as a static object, named [prefix ^ string_of_int n] *)

  image : string ;
  (** The image containing the characters, arranged into three rows of 32 in order of their codes *)
}

let first_code = 32
let last_code = 127
let characters_per_row = 32

let glyph_name (font : t) (code : int) : string =
  (** The name of the texture and static object that depict the character with the given code *)
  font.prefix ^ Int.to_string code

let codes : int list =
  (** The codes of the characters included in an ASCII font *)
  List.init (last_code - first_code + 1) (fun i -> first_code + i)

let static_objects (font : t) : StaticObject.t list =
  (** A static object for each character of the font *)
  List.map
    (fun code -> StaticObject.create ~traversable:false (glyph_name font code) (glyph_name font code))
    codes

let standard : t =
  (** The font that [BoardInterface.draw_text] and the editor's text tool write with *)
  { prefix = "global/ascii" ; image = "global/ascii_fonts/ascii.png" }

let object_for_char (c : char) : string =
  (** The name of the static object depicting [c] in the standard font. Unprintable characters are depicted as '?'. *)
  let code = Char.code c in
  glyph_name standard (if code >= first_code && code <= last_code then code else Char.code '?')
