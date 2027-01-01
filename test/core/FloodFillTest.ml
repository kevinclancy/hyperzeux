open Property

let start : (TileGrid.t * Cell.t) generator =
  fun rng -> let grid = TileGridTest.grid rng in (grid, TileGridTest.cell_of grid rng)

let cases : unit Alcotest.test_case list = [
  holds "the area is uniform, and everything around it is different" start (fun (grid, start) ->
    let tile = TileGrid.get grid start in
    let area = FloodFill.area grid start in
    check_true "contains the start" (List.mem start area);
    check_true "no duplicates" (List.length area = List.length (List.sort_uniq compare area));
    List.iter (fun cell ->
      check_true "uniform" (TileGrid.get grid cell = tile);
      List.iter (fun d ->
        let neighbor = Cell.step cell d in
        if TileGrid.contains grid neighbor && not (List.mem neighbor area) then
          check_true "stops only at other tiles" (TileGrid.get grid neighbor <> tile)
      ) Direction.all
    ) area
  ) ;

  example "doesn't leak between diagonal walls" (fun () ->
    let bp = Sandbox.blueprint [] [ ".#" ; "#." ] in
    Alcotest.(check int) "one cell" 1 (List.length (FloodFill.area (Blueprint.layer bp Sandbox.layer) { x = 0 ; y = 0 }))
  )
]
