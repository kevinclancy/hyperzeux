(** Two dimensional vectors, measured in pixels *)

type t = {
  x : float ;
  y : float ;
}

let zero : t = { x = 0. ; y = 0. }

let add (a : t) (b : t) : t =
  { x = a.x +. b.x ; y = a.y +. b.y }

let sub (a : t) (b : t) : t =
  { x = a.x -. b.x ; y = a.y -. b.y }

let scale (k : float) (v : t) : t =
  { x = k *. v.x ; y = k *. v.y }
