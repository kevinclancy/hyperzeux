open Property

let style : LineStyle.t = LineStyle.create "test" ~piece_name:(fun suffix -> "test_" ^ suffix)

let blank : TileGrid.tile = { object_name = "empty" ; color = Color.white }

let cells : Cell.t list generator =
  list 20 (fun rng : Cell.t -> let x = int 0 5 rng in { x ; y = int 0 5 rng })

let drawing (cells : Cell.t list) : TileGrid.t =
  let grid = TileGrid.create ~width:6 ~height:6 blank in
  List.iter (fun cell -> LineStyle.draw style grid cell Color.red) cells;
  grid

let shuffle (rng : Random.State.t) (items : 'a list) : 'a list =
  List.map snd (List.sort compare (List.map (fun item -> (Random.State.bits rng, item)) items))

let cases : unit Alcotest.test_case list = [
  example "every combination of sides has a piece" (fun () ->
    let sides = [ true ; false ] in
    List.iter (fun n -> List.iter (fun e -> List.iter (fun s -> List.iter (fun w ->
      check_true "is a piece" (LineStyle.is_piece style (LineStyle.piece style ~n ~e ~s ~w))
    ) sides) sides) sides) sides
  ) ;

  holds "drawing order doesn't matter" cells (fun cells ->
    let rng = Random.State.make [| List.length cells |] in
    check_true "same drawing" (TileGridTest.same (drawing cells) (drawing (shuffle rng cells)))
  ) ;

  example "drawing a corner" (fun () ->
    let grid = drawing [ { x = 1 ; y = 1 } ; { x = 2 ; y = 1 } ; { x = 2 ; y = 2 } ] in
    let piece (x : int) (y : int) : string = (TileGrid.get grid { x ; y }).object_name in
    Alcotest.(check (list string)) "pieces" [ "test_xexw" ; "test_xxsw" ; "test_nxsx" ] [ piece 1 1 ; piece 2 1 ; piece 2 2 ]
  ) ;

  example "connecting to a line doesn't change its color" (fun () ->
    let grid = drawing [ { x = 1 ; y = 1 } ] in
    LineStyle.draw style grid { x = 2 ; y = 1 } Color.blue;
    check_true "still red" (Color.equal (TileGrid.get grid { x = 1 ; y = 1 }).color Color.red)
  )
]
