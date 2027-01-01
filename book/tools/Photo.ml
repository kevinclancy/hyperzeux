(** Saves parts of the screen to files *)

type area = {
  left : int ;
  top : int ;
  width : int ;
  height : int ;
}
(** A part of the screen, in pixels *)

let directory = ref "."
(** Where photos are stored *)

let save ?(area : area option) (name : string) : unit =
  (** [save ?area name] saves what was last drawn to the file [name].ppm *)
  let area =
    Option.value area
      ~default:{ left = 0 ; top = 0 ; width = Raylib.get_screen_width () ; height = Raylib.get_screen_height () }
  in
  (* On high-density displays, several pixels are rendered for each pixel of the screen *)
  let width, height = (Raylib.get_render_width (), Raylib.get_render_height ()) in
  let density = width / Raylib.get_screen_width () in
  let pixels = Raylib.Rlgl.read_screen_pixels width height in
  let filename = Filename.concat !directory (name ^ ".ppm") in
  Out_channel.with_open_bin filename (fun file ->
    Printf.fprintf file "P6\n%d %d\n255\n" area.width area.height;
    for y = area.top to area.top + area.height - 1 do
      for x = area.left to area.left + area.width - 1 do
        let start = 4 * (y * density * width + x * density) in
        for channel = 0 to 2 do
          Out_channel.output_byte file (Unsigned.UChar.to_int Ctypes.(!@ (pixels +@ (start + channel))))
        done
      done
    done
  )
