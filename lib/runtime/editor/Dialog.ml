type choice = {
  label : string ;
  image : (string * Color.t) option ;
  choose : unit -> unit ;
}

type kind =
  | Prompt of (string -> (unit, string) result)
  (** [Prompt submit] *)
  | Search of (string -> choice list) * Gui.list_state
  (** [Search (find, list_state)] *)
  | Ask of choice list

type t = {
  lines : string list ;
  (** What the dialog says *)

  kind : kind ;

  mutable text : string ;
  (** What the user has typed *)

  mutable selected : int ;
  (** The index of the currently selected choice *)

  mutable complaint : string option ;
  (** Why the last answer wasn't acceptable *)
}

type outcome =
  | Unanswered
  | Dismissed
  | Answered of (unit -> (unit, string) result)

let create (lines : string list) (kind : kind) (text : string) : t =
  { lines ; kind ; text ; selected = 0 ; complaint = None }

let prompt ?(initial : string = "") (question : string) (submit : string -> (unit, string) result) : t =
  create [ question ] (Prompt submit) initial

let search (question : string) (find : string -> choice list) : t =
  create [ question ] (Search (find, Gui.create_list ())) ""

let ask (lines : string list) (choices : choice list) : t =
  create lines (Ask choices) ""

let complain (dialog : t) (reason : string) : unit =
  dialog.complaint <- Some reason

let answer (choice : choice) : outcome =
  Answered (fun () -> choice.choose (); Ok ())

let type_text (dialog : t) (input : Input.t) : unit =
  let text = TextField.edit input dialog.text in
  if not (String.equal text dialog.text) then begin
    dialog.text <- text;
    dialog.selected <- 0;
    dialog.complaint <- None
  end

let draw_search (dialog : t) (find : string -> choice list) (list_state : Gui.list_state) (panel : Gui.panel)
                (assets : Assets.t) (input : Input.t) : outcome =
  type_text dialog input;
  TextField.draw (Gui.row panel 36.) dialog.text;
  let choices = find dialog.text in
  let last = List.length choices - 1 in
  if input.pressed Down then dialog.selected <- min last (dialog.selected + 1);
  if input.pressed Up then dialog.selected <- max 0 (dialog.selected - 1);
  let labels = List.map (fun choice -> choice.label) choices in
  let previous = if choices = [] then None else Some dialog.selected in
  let clicked = Gui.choose_index list_state (Gui.row panel 300.) labels previous in
  Option.iter (fun index -> dialog.selected <- index) clicked;
  begin match List.nth_opt choices dialog.selected with
  | None ->
    Gui.text panel "Nothing matches";
    Unanswered
  | Some choice ->
    Option.iter (fun (name, color) -> Gui.preview panel assets name color) choice.image;
    if input.pressed Enter || Gui.buttons panel [ ("Select", ()) ] = Some () then answer choice else Unanswered
  end

let draw (dialog : t) (assets : Assets.t) (input : Input.t) : outcome =
  let open Raylib in
  let screen = Rl.screen_size () in
  draw_rectangle 0 0 (Float.to_int screen.x) (Float.to_int screen.y) (color_alpha Color.black 0.5);
  let line_height = Float.of_int Gui.font_size +. Gui.margin in
  let text_width = List.fold_left (fun width line -> max width (measure_text line Gui.font_size)) 0 dialog.lines in
  let width = Float.min (screen.x -. 20.) (Float.max 520. (Float.of_int text_width +. 40.)) in
  let contents_height =
    match dialog.kind with
    | Prompt _ -> 36. +. Gui.margin +. line_height
    | Search _ -> 36. +. 300. +. 56. +. 32. +. 5. *. Gui.margin
    | Ask _ -> 32. +. Gui.margin
  in
  let height = Float.of_int (List.length dialog.lines) *. line_height +. contents_height +. 2. *. Gui.margin in
  let bounds = Rectangle.create ((screen.x -. width) /. 2.) (screen.y /. 6.) width height in
  draw_rectangle_rec bounds (Color.create 30 30 40 255);
  draw_rectangle_lines_ex bounds 2. Color.skyblue;
  Raygui.set_style (Default `Text_size) Gui.font_size;
  let panel : Gui.panel = {
    left = Rectangle.x bounds +. 2. *. Gui.margin ;
    width = width -. 4. *. Gui.margin ;
    top = Rectangle.y bounds +. Gui.margin
  } in
  List.iter (Gui.text ~color:Color.raywhite panel) dialog.lines;
  let outcome =
    match dialog.kind with
    | Prompt submit ->
      type_text dialog input;
      TextField.draw (Gui.row panel 36.) dialog.text;
      begin match dialog.complaint with
      | Some reason -> Gui.text ~color:Color.orange panel reason
      | None -> Gui.text ~color:Color.gray panel "Enter to accept, Escape to cancel"
      end;
      let text = dialog.text in
      if input.pressed Enter then Answered (fun () -> submit text) else Unanswered
    | Search (find, list_state) ->
      draw_search dialog find list_state panel assets input
    | Ask choices ->
      begin match Gui.buttons panel (List.map (fun choice -> (choice.label, choice)) choices) with
      | Some choice -> answer choice
      | None -> Unanswered
      end
  in
  if input.pressed Escape then Dismissed else outcome
