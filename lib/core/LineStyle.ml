open Common

type t = {
  name : string ;

  pieces : string StringMap.t ;
  (** Maps each of [suffixes] to the name of the static object for that piece *)
}

let suffixes : string list = [
  "nesw" ; "nesx" ; "nexw" ; "nexx" ; "nxsw" ; "nxsx" ;
  "nxxw" ; "xesw" ; "xesx" ; "xexw" ; "xxsw" ; "xxxx"
]

let create (name : string) ~(piece_name : string -> string) : t =
  { name ; pieces = StringMap.of_list (List.map (fun suffix -> (suffix, piece_name suffix)) suffixes) }

let name (style : t) : string =
  style.name

let is_piece (style : t) (object_name : string) : bool =
  StringMap.exists (fun _ piece -> String.equal piece object_name) style.pieces

let piece (style : t) ~(n : bool) ~(e : bool) ~(s : bool) ~(w : bool) : string =
  let suffix =
    match n, e, s, w with
    | true, false, false, false
    | false, false, true, false ->
      "nxsx"
    | false, true, false, false
    | false, false, false, true ->
      "xexw"
    | _ ->
      let letter (connects : bool) (c : string) : string = if connects then c else "x" in
      letter n "n" ^ letter e "e" ^ letter s "s" ^ letter w "w"
  in
  StringMap.find suffix style.pieces

let draw (style : t) (grid : TileGrid.t) (cell : Cell.t) (color : Color.t) : unit =
  let is_line (cell : Cell.t) : bool =
    TileGrid.contains grid cell && is_piece style (TileGrid.get grid cell).object_name
  in
  let connect (cell : Cell.t) (color : Color.t) : unit =
    let connects (d : Direction.t) : bool = is_line (Cell.step cell d) in
    let object_name =
      piece style ~n:(connects North) ~e:(connects East) ~s:(connects South) ~w:(connects West)
    in
    TileGrid.set grid cell { object_name ; color }
  in
  connect cell color;
  List.iter (fun d ->
    let neighbor = Cell.step cell d in
    if is_line neighbor then connect neighbor (TileGrid.get grid neighbor).color
  ) Direction.all
