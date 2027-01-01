let turn_right (d : Direction.t) : Direction.t =
  match d with
  | North -> East
  | East -> South
  | South -> West
  | West -> North

let explorer : Agent.agent_class =
  scripted "explorer" "book/robot.png" Color.green (fun { me ; _ } ->
    let rec explore (d : Direction.t) : unit =
      match Walking.try_walk me d with
      | Success -> explore d
      | Failure -> explore (turn_right d)
    in
    explore North
  )
