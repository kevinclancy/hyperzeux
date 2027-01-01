open Property

type maze = {
  width : int ;
  height : int ;
  walls : bool array ;
  start : Cell.t ;
  goal : Cell.t ;
}

let maze : maze generator =
  fun rng ->
    let width = int 1 10 rng in
    let height = int 1 10 rng in
    let cell () : Cell.t = let x = int 0 (width - 1) rng in { x ; y = int 0 (height - 1) rng } in
    let start = cell () in
    { width ; height ; walls = Array.init (width * height) (fun _ -> int 1 10 rng <= 3) ; start ; goal = cell () }

let walkable (maze : maze) (cell : Cell.t) : bool =
  not maze.walls.(cell.y * maze.width + cell.x)

let inside (maze : maze) (cell : Cell.t) : bool =
  0 <= cell.x && cell.x < maze.width && 0 <= cell.y && cell.y < maze.height

let distance (maze : maze) : int option =
  (** The distance from start to goal, calculated in the most obvious way: by repeatedly growing the set of cells
      that can be reached in [n] steps *)
  let rec grow (n : int) (reached : Cell.t list) (frontier : Cell.t list) : int option =
    if List.mem maze.goal frontier then Some n
    else if frontier = [] then None
    else
      let neighbors = List.concat_map (fun cell -> List.map (Cell.step cell) Direction.all) frontier in
      let next =
        List.sort_uniq compare neighbors
        |> List.filter (fun cell -> inside maze cell && walkable maze cell && not (List.mem cell reached))
      in
      grow (n + 1) (next @ reached) next
  in
  grow 0 [ maze.start ] [ maze.start ]

let find (maze : maze) : Direction.t list option =
  Pathfinder.find ~width:maze.width ~height:maze.height ~walkable:(walkable maze) maze.start maze.goal

let cases : unit Alcotest.test_case list = [
  holds "paths lead to the goal through walkable cells" ~count:1000 maze (fun maze ->
    Option.iter (fun path ->
      let finish =
        List.fold_left (fun cell d ->
          let next = Cell.step cell d in
          check_true "walkable" (inside maze next && walkable maze next);
          next
        ) maze.start path
      in
      check_true "ends at the goal" (finish = maze.goal)
    ) (find maze)
  ) ;

  holds "paths are as short as possible, and found whenever they exist" ~count:1000 maze (fun maze ->
    Alcotest.(check (option int)) "length" (distance maze) (Option.map List.length (find maze))
  )
]
