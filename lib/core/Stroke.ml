(** Connects the dots left by a quickly moving mouse *)

let between (a : Cell.t) (b : Cell.t) : Cell.t list =
  (** [between a b] lists the cells on a straight path from [a] to [b], including both ends.
      Each cell is north, east, south, or west of the one before it. *)
  (* LAW: The length of [between a b] is the number of steps from a to b, plus one *)
  let dx = abs (b.x - a.x) in
  let dy = abs (b.y - a.y) in
  let step_x (cell : Cell.t) : Cell.t = { cell with x = cell.x + compare b.x a.x } in
  let step_y (cell : Cell.t) : Cell.t = { cell with y = cell.y + compare b.y a.y } in
  let rec walk (cell : Cell.t) (taken_x : int) (taken_y : int) : Cell.t list =
    if taken_x = dx && taken_y = dy then [ cell ]
    else if taken_y = dy || (taken_x < dx && (2 * taken_x + 1) * dy < (2 * taken_y + 1) * dx) then
      cell :: walk (step_x cell) (taken_x + 1) taken_y
    else
      cell :: walk (step_y cell) taken_x (taken_y + 1)
  in
  walk a 0 0
