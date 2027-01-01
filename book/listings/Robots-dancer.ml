let dancer : Agent.agent_class =
  scripted "dancer" "book/robot.png" Color.yellow (fun { me ; _ } ->
    let rec dance (size : int) : unit =
      (* Trace out a square, and then a larger one *)
      List.iter (fun d -> walk_steps me d size) Direction.all;
      if size < 4 then dance (size + 1)
    in
    dance 1
  )
