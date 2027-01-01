open Property

let point : Vec2.t generator =
  fun rng -> let x = Float.of_int (int (-2000) 2000 rng) /. 3. in { x ; y = Float.of_int (int (-2000) 2000 rng) /. 3. }

let scale : float generator =
  fun rng -> Float.of_int (int 1 40 rng) /. 5.

let view : View.t generator =
  fun rng -> let pos = point rng in { pos ; scale = scale rng }

let check_close (expected : Vec2.t) (actual : Vec2.t) : unit =
  check_true "close" (CurveTest.distance expected actual < 1e-6)

let cases : unit Alcotest.test_case list = [
  holds "to_layer and to_screen are inverses" (pair view point) (fun (view, p) ->
    check_close p (View.to_layer view (View.to_screen view p));
    check_close p (View.to_screen view (View.to_layer view p))
  ) ;

  holds "cells are found where they are displayed" (pair view (pair (int (-50) 50) (int (-50) 50))) (fun (view, (x, y)) ->
    check_true "same cell" (View.cell_at view (View.to_screen view (Cell.center { x ; y })) = { x ; y })
  ) ;

  holds "zooming keeps the point under the mouse fixed" (pair view (pair point scale)) (fun (view, (mouse, scale)) ->
    check_close (View.to_layer view mouse) (View.to_layer (View.zoom view ~around:mouse scale) mouse)
  ) ;

  holds "dragging moves things by the given offset" (pair view (pair point point)) (fun (view, (p, offset)) ->
    check_close (Vec2.add (View.to_screen view p) offset) (View.to_screen (View.drag view offset) p)
  )
]
