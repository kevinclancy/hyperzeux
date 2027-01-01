type image = {
  texture : Raylib.Texture.t ;

  source : Raylib.Rectangle.t ;
  (** The part of [texture] to draw *)
}

type t = {
  directories : string list ;
  fonts : AsciiFont.t list ;

  textures : (string, Raylib.Texture.t option) Hashtbl.t ;
  (** Maps the name of each file that we've tried to load to its contents, or [None] if it couldn't be found *)

  images : (string, image option) Hashtbl.t ;
  (** Maps the name of each image that we've tried to draw to the image, or [None] if it couldn't be found *)
}

let create ?(directories : string list = [ "images" ]) (fonts : AsciiFont.t list) : t =
  { directories ; fonts ; textures = Hashtbl.create 64 ; images = Hashtbl.create 64 }

let memoize (cache : (string, 'a) Hashtbl.t) (compute : string -> 'a) (name : string) : 'a =
  (** [memoize cache compute name] is [compute name], unless the answer is already in [cache] *)
  match Hashtbl.find_opt cache name with
  | Some v ->
    v
  | None ->
    let v = compute name in
    Hashtbl.add cache name v;
    v

let read (assets : t) (name : string) : string option =
  (** The contents of the image file named [name] *)
  let paths = List.map (fun directory -> Filename.concat directory name) assets.directories in
  match List.find_opt (fun path -> Sys.file_exists path && not (Sys.is_directory path)) paths with
  | Some path ->
    Some (In_channel.with_open_bin path In_channel.input_all)
  | None ->
    List.assoc_opt name Hyperzeux_assets.Embedded.files

let load_texture (assets : t) (name : string) : Raylib.Texture.t option =
  Option.bind (read assets name) (fun data ->
    let image = Raylib.load_image_from_memory (Filename.extension name) data (String.length data) in
    let texture =
      if Raylib.Image.width image > 0 then Some (Raylib.load_texture_from_image image) else None
    in
    Raylib.unload_image image;
    texture
  )

let load_image (assets : t) (name : string) : image option =
  let texture = memoize assets.textures (load_texture assets) in
  let glyph (font : AsciiFont.t) : image option =
    (** The character of [font] named [name], if there is one *)
    let prefix_length = String.length font.prefix in
    if not (String.starts_with ~prefix:font.prefix name) then None
    else
      match int_of_string_opt (String.sub name prefix_length (String.length name - prefix_length)) with
      | Some code when AsciiFont.first_code <= code && code <= AsciiFont.last_code ->
        let index = code - AsciiFont.first_code in
        let column = index mod AsciiFont.characters_per_row in
        let row = index / AsciiFont.characters_per_row in
        Option.map (fun texture ->
          {
            texture ;
            source =
              Raylib.Rectangle.create
                (Float.of_int (column * Config.char_width)) (Float.of_int (row * Config.char_height))
                Config.char_width_f Config.char_height_f
          }
        ) (texture font.image)
      | _ ->
        None
  in
  match List.find_map glyph assets.fonts with
  | Some image ->
    Some image
  | None ->
    (* Anything that sticks out of the cell is cut off *)
    Option.map (fun texture ->
      { texture ; source = Raylib.Rectangle.create 0. 0. Config.char_width_f Config.char_height_f }
    ) (texture name)

let draw (assets : t) (name : string) (destination : Raylib.Rectangle.t) (color : Color.t) : unit =
  match memoize assets.images (load_image assets) name with
  | Some { texture ; source } ->
    Raylib.draw_texture_pro texture source destination (Raylib.Vector2.create 0. 0.) 0. (Rl.color color)
  | None ->
    Raylib.draw_rectangle_rec destination Raylib.Color.magenta

let missing (assets : t) : string list =
  Hashtbl.fold (fun name image names -> if Option.is_none image then name :: names else names) assets.images []
  |> List.sort String.compare

let unload (assets : t) : unit =
  Hashtbl.iter (fun _ texture -> Option.iter Raylib.unload_texture texture) assets.textures;
  Hashtbl.reset assets.textures;
  Hashtbl.reset assets.images
