let inspector : Agent.agent_class =
  BumpBot.create "inspector" (Still "book/villager.png") Color.skyblue (fun context _ ->
    let reply = Reply.create () in
    context.board.send read_meter reply;
    let count = Script.await reply in
    Speech.say_as context [ Printf.sprintf "That lever has been pulled %d times." count ];
    Speech.close context.board
  )
