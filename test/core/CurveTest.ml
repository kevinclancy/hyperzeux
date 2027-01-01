open Property

let point : Vec2.t generator =
  fun rng -> let x = Float.of_int (int 0 500 rng) in { x ; y = Float.of_int (int 0 500 rng) }

let distance (a : Vec2.t) (b : Vec2.t) : float =
  Float.hypot (a.x -. b.x) (a.y -. b.y)

let cases : unit Alcotest.test_case list = [
  holds "a spline passes through its points" (list ~min:2 8 (int (-50) 50)) (fun ys ->
    let ys = Array.of_list (List.map Float.of_int ys) in
    let xs = Array.mapi (fun i _ -> Float.of_int i) ys in
    let spline = CubicSpline.create xs ys in
    Array.iteri (fun i x -> Alcotest.(check (float 1e-6)) "passes through" ys.(i) (CubicSpline.eval spline x)) xs
  ) ;

  holds "a spline through a line is that line" (pair (int (-9) 9) (int 2 8)) (fun (slope, n) ->
    let xs = Array.init n Float.of_int in
    let line (x : float) : float = Float.of_int slope *. x +. 3. in
    let spline = CubicSpline.create xs (Array.map line xs) in
    for i = 0 to 10 * (n - 1) do
      let x = Float.of_int i /. 10. in
      Alcotest.(check (float 1e-6)) "on the line" (line x) (CubicSpline.eval spline x)
    done
  ) ;

  holds "a curve starts at its first point and ends at its last" (list ~min:2 8 point) (fun points ->
    let curve = Option.get (Curve.through points) in
    check_true "start" (distance (Curve.at curve 0.) (List.hd points) < 1e-6);
    check_true "end" (distance (Curve.at curve (Curve.length curve)) (List.nth points (List.length points - 1)) < 1e-6)
  ) ;

  holds "a curve is traveled at a constant speed" (list ~min:2 8 point) (fun points ->
    let curve = Option.get (Curve.through points) in
    let steps = Float.to_int (Curve.length curve) in
    for i = 1 to steps do
      let traveled = distance (Curve.at curve (Float.of_int (i - 1))) (Curve.at curve (Float.of_int i)) in
      check_true "at most one pixel per pixel" (traveled <= 1. +. 1e-6)
    done
  ) ;

  example "there is no curve through a single point" (fun () ->
    check_true "none" (Option.is_none (Curve.through [ Vec2.zero ]))
  )
]
