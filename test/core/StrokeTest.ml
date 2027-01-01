open Property

let cell : Cell.t generator =
  fun rng -> let x = int (-10) 10 rng in { x ; y = int (-10) 10 rng }

let cases : unit Alcotest.test_case list = [
  holds "a stroke is a shortest connected path between its ends" (pair cell cell) (fun (a, b) ->
    let cells = Stroke.between a b in
    check_true "start" (List.hd cells = a);
    check_true "end" (List.nth cells (List.length cells - 1) = b);
    Alcotest.(check int) "length" (abs (a.x - b.x) + abs (a.y - b.y) + 1) (List.length cells);
    List.iteri (fun i (cell : Cell.t) ->
      if i > 0 then
        check_true "connected" (List.exists (fun d -> Cell.step (List.nth cells (i - 1)) d = cell) Direction.all)
    ) cells
  ) ;

  holds "a stroke stays close to a straight line" (pair cell cell) (fun (a, b) ->
    let dx, dy = Float.of_int (b.x - a.x), Float.of_int (b.y - a.y) in
    let length = Float.hypot dx dy in
    List.iter (fun (cell : Cell.t) ->
      let cross = dx *. Float.of_int (cell.y - a.y) -. dy *. Float.of_int (cell.x - a.x) in
      check_true "close" (length = 0. || Float.abs cross /. length <= 1.)
    ) (Stroke.between a b)
  )
]
