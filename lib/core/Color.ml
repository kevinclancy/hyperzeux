type t = int
(* Refinement: 0 <= c <= 0xFFFFFFFF, laid out as 0xRRGGBBAA. A packed integer makes colors
   cheap to compare, which flood fill and the board file format do a lot. *)

let clamp (channel : int) : int =
  max 0 (min 255 channel)

let create (r : int) (g : int) (b : int) (a : int) : t =
  (clamp r lsl 24) lor (clamp g lsl 16) lor (clamp b lsl 8) lor clamp a

let r (c : t) : int = (c lsr 24) land 0xFF
let g (c : t) : int = (c lsr 16) land 0xFF
let b (c : t) : int = (c lsr 8) land 0xFF
let a (c : t) : int = c land 0xFF

let equal : t -> t -> bool = Int.equal

let to_int (c : t) : int = c

let of_int (n : int) : t = n land 0xFFFFFFFF

let white = create 255 255 255 255
let black = create 0 0 0 255
let red = create 230 41 55 255
let green = create 0 228 48 255
let blue = create 0 121 241 255
let yellow = create 253 249 0 255
let purple = create 200 122 255 255
let skyblue = create 102 191 255 255
