open Property

let tile : TileGrid.tile generator =
  (** One of a few tiles, so that equal tiles often end up next to each other *)
  fun rng -> { object_name = one_of [ "empty" ; "wall" ; "plant" ] rng ; color = one_of Color.[ white ; red ] rng }

let grid : TileGrid.t generator =
  fun rng ->
    let width = int 1 12 rng in
    let height = int 1 12 rng in
    TileGrid.init ~width ~height (fun _ -> tile rng)

let cell_of (grid : TileGrid.t) : Cell.t generator =
  fun rng -> let x = int 0 (TileGrid.width grid - 1) rng in { x ; y = int 0 (TileGrid.height grid - 1) rng }

let edits : (TileGrid.t * (Cell.t * TileGrid.tile) list) generator =
  fun rng ->
    let grid = grid rng in
    (grid, list 20 (pair (cell_of grid) tile) rng)

let to_list (grid : TileGrid.t) : (Cell.t * TileGrid.tile) list =
  let tiles = ref [] in
  TileGrid.iter grid (fun cell tile -> tiles := (cell, tile) :: !tiles);
  List.rev !tiles

let same (a : TileGrid.t) (b : TileGrid.t) : bool =
  TileGrid.width a = TileGrid.width b && TileGrid.height a = TileGrid.height b && to_list a = to_list b

let cases : unit Alcotest.test_case list = [
  holds "set affects only the given cell" edits (fun (grid, edits) ->
    List.iter (fun (cell, tile) ->
      let before = to_list grid in
      TileGrid.set grid cell tile;
      let expected = List.map (fun (c, t) -> (c, if c = cell then tile else t)) before in
      check_true "only that cell changed" (to_list grid = expected)
    ) edits
  ) ;

  holds "every changed cell is reported, once" edits (fun (grid, edits) ->
    check_true "initially everything" (TileGrid.take_changes grid = Everything);
    let before = to_list grid in
    List.iter (fun (cell, tile) -> TileGrid.set grid cell tile) edits;
    begin match TileGrid.take_changes grid with
    | Everything ->
      ()
    | Cells cells ->
      List.iter2 (fun (cell, a) (_, b) -> if a <> b then check_true "reported" (List.mem cell cells)) before (to_list grid);
      check_true "no duplicates" (List.length cells = List.length (List.sort_uniq compare cells))
    end;
    check_true "nothing afterward" (TileGrid.take_changes grid = Cells [])
  ) ;

  holds "copies are independent" edits (fun (grid, edits) ->
    let copy = TileGrid.copy grid in
    check_true "same contents" (same grid copy);
    let before = to_list grid in
    List.iter (fun (cell, tile) -> TileGrid.set copy cell tile) edits;
    check_true "original is unaffected" (to_list grid = before)
  ) ;

  holds "resize keeps common cells and fills the rest" (pair grid (pair (int 1 15) (int 1 15)))
    (fun (grid, (width, height)) ->
      let filler : TileGrid.tile = { object_name = "filler" ; color = Color.blue } in
      let resized = TileGrid.resize grid ~width ~height filler in
      check_true "dimensions" (TileGrid.width resized = width && TileGrid.height resized = height);
      TileGrid.iter resized (fun cell tile ->
        check_true "contents" (tile = if TileGrid.contains grid cell then TileGrid.get grid cell else filler)
      )
    ) ;

  example "nonsensical dimensions are rejected" (fun () ->
    List.iter (fun (width, height) ->
      match TileGrid.create ~width ~height { object_name = "empty" ; color = Color.white } with
      | _ -> Alcotest.fail "accepted bad dimensions"
      | exception Invalid_argument _ -> ()
    ) [ (0, 5) ; (5, 0) ; (-1, 5) ; (Config.max_layer_size + 1, 5) ]
  )
]
