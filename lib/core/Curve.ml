type t = {
  points : Vec2.t array ;
  (** Closely spaced points along the curve, in order *)

  distances : float array ;
  (** The distance traveled along the curve upon reaching each point *)
}

let samples_per_segment = 64
(** The number of points that we sample for each pair of consecutive points that the curve passes through *)

let through (points : Vec2.t list) : t option =
  match points with
  | [] | [_] ->
    None
  | _ ->
    let points = Array.of_list points in
    let parameters = Array.mapi (fun i _ -> Float.of_int i) points in
    let x = CubicSpline.create parameters (Array.map (fun (p : Vec2.t) -> p.x) points) in
    let y = CubicSpline.create parameters (Array.map (fun (p : Vec2.t) -> p.y) points) in
    let num_samples = (Array.length points - 1) * samples_per_segment + 1 in
    let sample (i : int) : Vec2.t =
      let t = Float.of_int i /. Float.of_int samples_per_segment in
      { x = CubicSpline.eval x t ; y = CubicSpline.eval y t }
    in
    let samples = Array.init num_samples sample in
    let distances = Array.make num_samples 0. in
    for i = 1 to num_samples - 1 do
      let step = Vec2.sub samples.(i) samples.(i - 1) in
      distances.(i) <- distances.(i - 1) +. Float.hypot step.x step.y
    done;
    Some { points = samples ; distances }

let length (curve : t) : float =
  curve.distances.(Array.length curve.distances - 1)

let at (curve : t) (s : float) : Vec2.t =
  let last = Array.length curve.points - 1 in
  if s <= 0. then curve.points.(0)
  else if s >= length curve then curve.points.(last)
  else
    (* Invariant: distances.(lo) <= s < distances.(hi) *)
    let rec search (lo : int) (hi : int) : Vec2.t =
      if hi - lo <= 1 then
        let fraction = (s -. curve.distances.(lo)) /. (curve.distances.(hi) -. curve.distances.(lo)) in
        Vec2.add curve.points.(lo) (Vec2.scale fraction (Vec2.sub curve.points.(hi) curve.points.(lo)))
      else
        let mid = (lo + hi) / 2 in
        if curve.distances.(mid) <= s then search mid hi else search lo mid
    in
    search 0 last
