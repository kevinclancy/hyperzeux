(** Building blocks for the editor's control panels *)

open Raylib

let margin = 10.
(** The distance between neighboring controls *)

let font_size = 20

type panel = {
  left : float ;
  width : float ;

  mutable top : float ;
  (** Where the next control goes *)
}

let panel ~(width : float) ~(height : float) (title : string) (draw_contents : panel -> unit) : Rectangle.t =
  (** [panel ~width ~height title draw_contents] draws a panel at the top-right corner of the screen and calls [draw_contents]
      to fill it with controls, which are stacked from top to bottom. Returns the area covered by the panel. *)
  let left = Float.of_int (get_screen_width ()) -. width -. margin in
  let bounds = Rectangle.create left margin width height in
  draw_rectangle_rec bounds (color_alpha Color.black 0.9);
  draw_rectangle_lines_ex bounds 1. Color.darkgray;
  Raygui.set_style (Default `Text_size) font_size;
  draw_text title (Float.to_int (left +. margin)) (Float.to_int (2. *. margin)) font_size Color.skyblue;
  draw_contents { left = left +. margin ; width = width -. 2. *. margin ; top = 3. *. margin +. Float.of_int font_size };
  bounds

let row (panel : panel) (height : float) : Rectangle.t =
  (** Sets aside the next [height] pixels of the panel *)
  let bounds = Rectangle.create panel.left panel.top panel.width height in
  panel.top <- panel.top +. height +. margin;
  bounds

let columns (bounds : Rectangle.t) (count : int) : Rectangle.t list =
  (** Splits [bounds] into [count] equally wide columns *)
  let width = (Rectangle.width bounds -. margin *. Float.of_int (count - 1)) /. Float.of_int count in
  List.init count (fun i ->
    Rectangle.create
      (Rectangle.x bounds +. Float.of_int i *. (width +. margin)) (Rectangle.y bounds)
      width (Rectangle.height bounds)
  )

let text ?(color : Color.t = Color.lightgray) (panel : panel) (line : string) : unit =
  (** Draws a line of text *)
  let bounds = row panel (Float.of_int font_size) in
  draw_text line (Float.to_int (Rectangle.x bounds)) (Float.to_int (Rectangle.y bounds)) font_size color

let buttons (panel : panel) (labels : (string * 'a) list) : 'a option =
  (** Draws a row of buttons. Returns the value associated with the button that was pressed, if any. *)
  let pressed =
    List.map2
      (fun bounds (label, v) -> if Raygui.button bounds label then Some v else None)
      (columns (row panel 32.) (List.length labels)) labels
  in
  List.find_map Fun.id pressed

(* Lists *)

type list_state = {
  mutable scroll : int ;
  mutable focus : int ;
}
(** How far a list has been scrolled, and which of its items the mouse is over *)

let create_list () : list_state =
  { scroll = 0 ; focus = -1 }

let choose_index (state : list_state) (bounds : Rectangle.t) (items : string list) (selected : int option) : int option =
  (** Draws a list. Returns the index of the selected item, after taking the user's clicks into account. *)
  let index, focus, scroll =
    Raygui.list_view_ex bounds items state.focus state.scroll (Option.value selected ~default:(-1))
  in
  state.focus <- focus;
  state.scroll <- scroll;
  if 0 <= index && index < List.length items then Some index else None

let choose (state : list_state) (bounds : Rectangle.t) (items : string list) (selected : string option) : string option =
  (** Like [choose_index], but for lists without duplicates, where items can be identified by name *)
  let index = Option.bind selected (fun name -> List.find_index (String.equal name) items) in
  Option.map (List.nth items) (choose_index state bounds items index)

(* Controls for choosing colors and speeds *)

let color (panel : panel) (c : Hyperzeux_core.Color.t) : Hyperzeux_core.Color.t =
  (** Draws a color picker, and returns the chosen color *)
  let bounds = row panel 100. in
  (* The picker draws a slider for the hue to the right of its bounds *)
  let square = Rectangle.create (Rectangle.x bounds) (Rectangle.y bounds) (Rectangle.width bounds -. 40.) 100. in
  let chosen = Raygui.color_picker square (Rl.color c) in
  Rl.of_color chosen

let preview (panel : panel) (assets : Assets.t) (texture_name : string) (c : Hyperzeux_core.Color.t) : unit =
  (** Draws an enlarged image *)
  let bounds = row panel (4. *. Config.char_height_f) in
  let width = 4. *. Config.char_width_f in
  let left = Rectangle.x bounds +. (Rectangle.width bounds -. width) /. 2. in
  let destination = Rectangle.create left (Rectangle.y bounds) width (Rectangle.height bounds) in
  draw_rectangle_lines_ex
    (Rectangle.create (left -. 2.) (Rectangle.y bounds -. 2.) (width +. 4.) (Rectangle.height bounds +. 4.))
    1. Color.darkgray;
  Assets.draw assets texture_name destination c
