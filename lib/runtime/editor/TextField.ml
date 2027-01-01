(** Edits short pieces of text. The caret is always at the end. *)

let edit ?(multiline : bool = false) (input : Input.t) (text : string) : string =
  (** [edit ?multiline input text] is [text] after applying whatever the user has typed. The
      enter key inserts a line break if [multiline] is true, and is otherwise ignored. *)
  let text =
    if input.pressed Backspace && text <> "" then String.sub text 0 (String.length text - 1) else text
  in
  let text = text ^ input.typed in
  if multiline && input.pressed Enter then text ^ "\n" else text

let rec wrap ~(fits : string -> bool) (line : string) : string list =
  (** Splits [line] into pieces that fit. It's split at spaces, each of which is replaced by the break, except that a word
      which is too long to fit by itself is split wherever necessary. *)
  let length = String.length line in
  let rec longest_fit (n : int) : int =
    if n < length && fits (String.sub line 0 (n + 1)) then longest_fit (n + 1) else n
  in
  (* Always make progress, even if nothing fits *)
  let n = longest_fit (min 1 length) in
  if n = length then [ line ]
  else
    let split (stop : int) (resume : int) : string list =
      String.sub line 0 stop :: wrap ~fits (String.sub line resume (length - resume))
    in
    match String.rindex_from_opt line n ' ' with
    | Some space -> split space (space + 1)
    | None -> split n n

let draw ?(multiline : bool = false) (bounds : Raylib.Rectangle.t) (text : string) : unit =
  (** Draws a box containing the end of [text] followed by a caret. Lines that are too long to fit
      are wrapped if [multiline] is true. Otherwise, only the end of the text is visible. *)
  let open Raylib in
  let font_size = 20 in
  let padding = 8 in
  let left, top = Float.to_int (Rectangle.x bounds), Float.to_int (Rectangle.y bounds) in
  let width, height = Float.to_int (Rectangle.width bounds), Float.to_int (Rectangle.height bounds) in
  draw_rectangle_rec bounds Color.raywhite;
  draw_rectangle_lines_ex bounds 2. Color.skyblue;
  begin_scissor_mode left top width height;
  let available = width - 2 * padding in
  let lines = String.split_on_char '\n' (text ^ "_") in
  let lines =
    if multiline then List.concat_map (wrap ~fits:(fun line -> measure_text line font_size <= available)) lines
    else lines
  in
  let line_height = font_size + 4 in
  let num_visible = max 1 ((height - 2 * padding + 4) / line_height) in
  let num_hidden = max 0 (List.length lines - num_visible) in
  List.iteri (fun i line ->
    if i >= num_hidden then begin
      (* If the line is too long, shift it so that its end is visible *)
      let overflow = max 0 (measure_text line font_size - available) in
      draw_text line (left + padding - overflow) (top + padding + (i - num_hidden) * line_height) font_size Color.black
    end
  ) lines;
  end_scissor_mode ()
