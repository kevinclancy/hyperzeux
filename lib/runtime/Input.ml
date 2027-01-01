(** What the user has done with the mouse and keyboard since the last frame *)

type t = {
  mouse : Vec2.t ;
  (** Where the mouse is on the screen *)

  mouse_movement : Vec2.t ;
  wheel : float ;
  left_pressed : bool ;
  left_down : bool ;
  right_pressed : bool ;
  right_down : bool ;
  control : bool ;
  (** Is the control key held down? *)

  alt : bool ;
  (** Is the alt (or option) key held down? *)

  typed : string ;
  (** The printable ASCII characters typed, excluding those typed while holding control or alt *)

  pressed : Raylib.Key.t -> bool ;
  (** Was the given key pressed? Includes repetitions caused by holding the key down. *)

  game_keys : Key.event list ;
  (** The keys pressed and released that are relevant to games *)
}

let nothing : t =
  (** The user has done nothing, and the mouse is off of the screen *)
  {
    mouse = { x = -1. ; y = -1. } ;
    mouse_movement = Vec2.zero ;
    wheel = 0. ;
    left_pressed = false ;
    left_down = false ;
    right_pressed = false ;
    right_down = false ;
    control = false ;
    alt = false ;
    typed = "" ;
    pressed = (fun _ -> false) ;
    game_keys = []
  }

let raylib_key (key : Key.t) : Raylib.Key.t =
  match key with
  | Left -> Left
  | Right -> Right
  | Up -> Up
  | Down -> Down
  | Space -> Space

let read_typed () : string =
  (** Empties raylib's queue of typed characters *)
  let buffer = Buffer.create 4 in
  let rec loop () : unit =
    let c = Uchar.to_int (Raylib.get_char_pressed ()) in
    if c <> 0 then begin
      if 32 <= c && c <= 126 then Buffer.add_char buffer (Char.chr c);
      loop ()
    end
  in
  loop ();
  Buffer.contents buffer

let read_game_keys () : Key.event list =
  (* If a key was both pressed and released since the last frame, then it was pressed first, unless it's still down *)
  List.concat_map (fun key ->
    let raylib_key = raylib_key key in
    let pressed : Key.event list = if Raylib.is_key_pressed raylib_key then [ Pressed key ] else [] in
    let released : Key.event list = if Raylib.is_key_released raylib_key then [ Released key ] else [] in
    if Raylib.is_key_down raylib_key then released @ pressed else pressed @ released
  ) Key.all

let read () : t =
  (** What the user has done since the last frame. Call this exactly once per frame. *)
  let open Raylib in
  let control = is_key_down Key.Left_control || is_key_down Key.Right_control in
  let alt = is_key_down Key.Left_alt || is_key_down Key.Right_alt in
  let typed = read_typed () in
  {
    mouse = Rl.of_vec2 (get_mouse_position ()) ;
    mouse_movement = Rl.of_vec2 (get_mouse_delta ()) ;
    wheel = get_mouse_wheel_move () ;
    left_pressed = is_mouse_button_pressed MouseButton.Left ;
    left_down = is_mouse_button_down MouseButton.Left ;
    right_pressed = is_mouse_button_pressed MouseButton.Right ;
    right_down = is_mouse_button_down MouseButton.Right ;
    control ;
    alt ;
    typed = if control || alt then "" else typed ;
    pressed = (fun key -> is_key_pressed key || is_key_pressed_repeat key) ;
    game_keys = read_game_keys ()
  }
