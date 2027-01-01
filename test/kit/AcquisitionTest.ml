open Property
open Sandbox

let channel : unit AgentAcquisition.channel = AgentAcquisition.create "actor"

let acting : unit Agent.State.blueprint = {
  (Agent.State.empty "Acting") with
    handlers = (fun () -> [
      AgentAcquisition.handler channel () ~return_state:(fun () -> Agent.State.create {
        (Agent.State.empty "Released") with handlers = (fun () -> [])
      } ())
    ])
}

let actor : Agent.agent_class =
  agent_class "actor" (fun () -> Agent.State.create acting ())

let eager_actor : Agent.agent_class =
  (** Can be acquired over and over again *)
  let rec idle : unit Agent.State.blueprint = {
    (Agent.State.empty "Idle") with
      handlers = (fun () -> [
        AgentAcquisition.handler channel () ~return_state:(fun () -> Agent.State.create idle ())
      ])
  } in
  agent_class "actor" (fun () -> Agent.State.create idle ())

let start_directors ?(actor : Agent.agent_class = eager_actor) (directors : (Agent.context -> unit) list) : Board.t =
  (** Starts a game containing an actor named A, and a director running each of the given scripts, named 1, 2, ... *)
  let classes = List.mapi (fun i script -> scripted (Printf.sprintf "director %d" (i + 1)) script) directors in
  let names = List.mapi (fun i _ -> (Char.chr (Char.code '1' + i), Printf.sprintf "director %d" (i + 1))) directors in
  let row = "A....." ^ String.concat "" (List.map (fun (c, _) -> String.make 1 c) names) in
  start [ { bundle with agent_classes = actor :: classes } ] (blueprint (('A', "actor") :: names) [ row ])

let step_east : Agent.context -> unit -> unit =
  fun { me ; _ } () -> Walking.walk me East

let cases : unit Alcotest.test_case list = [
  example "commands are performed in order, and then the agent is released" (fun () ->
    let log = ref [] in
    let board = start_directors ~actor [ (fun { board ; _ } ->
      AgentAcquisition.with_acquired board channel (fun lease ->
        let first = AgentAcquisition.send_command board lease (fun _ () -> Script.wait 5; log := "first" :: !log) in
        let second = AgentAcquisition.send_command board lease (fun _ () -> log := "second" :: !log) in
        Script.await second;
        check_true "first already finished" (Option.is_some (Reply.peek first));
        AgentAcquisition.perform_command board lease step_east
      )
    ) ] in
    run board 3;
    Alcotest.(check string) "acquired" "Acquired" (Board.state_name board "A");
    ignore (run_until ~limit:50 board (fun () -> Board.state_name board "A" = "Released"));
    Alcotest.(check (list string)) "log" [ "first" ; "second" ] (List.rev !log);
    Alcotest.check coordinates "walked" (1, 0) (cell board "A")
  ) ;

  example "acquiring waits until the agent becomes available" (fun () ->
    let busy = agent_class "actor" (fun () ->
      Agent.State.create {
        (Agent.State.empty "Busy") with script = (fun _ () -> Script.wait 30; Agent.State.set_state (Agent.State.create acting ()))
      } ()
    ) in
    let acquired_at = ref None in
    let tick = ref 0 in
    let board = start_directors ~actor:busy [ (fun { board ; _ } ->
      AgentAcquisition.with_acquired board channel (fun _ -> acquired_at := Some !tick)
    ) ] in
    for t = 1 to 50 do
      tick := t;
      run board 1
    done;
    check_true "soon after the agent became available" (match !acquired_at with Some t -> 31 <= t && t <= 35 | None -> false)
  ) ;

  holds "at most one director holds the lease at a time" ~count:50 (int 0 1000) (fun seed ->
    let holders = ref 0 in
    let turns = ref 0 in
    let director ({ board ; _ } : Agent.context) : unit =
      for _ = 1 to 3 do
        AgentAcquisition.with_acquired board channel (fun lease ->
          incr holders;
          incr turns;
          Alcotest.(check int) "holders" 1 !holders;
          AgentAcquisition.perform_command board lease (fun _ () -> Script.wait (1 + seed mod 4));
          decr holders
        )
      done
    in
    let board = start_directors [ director ; director ; director ] in
    ignore (run_until ~limit:500 board (fun () -> !turns = 9 && !holders = 0))
  ) ;

  example "the agent is released no matter when its director is interrupted" (fun () ->
    (* A director that abandons its script after a given number of ticks *)
    let interrupt : unit Channel.t = Channel.create "interrupt" in
    for delay = 1 to 15 do
      let director = agent_class "director" (fun () ->
        Agent.State.create {
          (Agent.State.empty "Directing") with
            script = (fun { board ; _ } () ->
              AgentAcquisition.with_acquired board channel (fun lease ->
                AgentAcquisition.perform_command board lease (fun _ () -> Script.wait 1000)
              )
            ) ;
            handlers = (fun () -> [
              Agent.State.on interrupt (fun _ () -> Some (Agent.State.create (Agent.State.empty "Interrupted") ()))
            ])
        } ()
      ) in
      let boss = scripted "boss" (fun { board ; _ } -> Script.wait delay; board.send interrupt ()) in
      let board = start [ { bundle with agent_classes = [ eager_actor ; director ; boss ] } ]
        (blueprint [ ('A', "actor") ; ('D', "director") ; ('B', "boss") ] [ "ADB" ]) in
      run board (delay + 10);
      Alcotest.(check string) "interrupted" "Interrupted" (Board.state_name board "D");
      Alcotest.(check string) (Printf.sprintf "released after interruption at tick %d" delay) "Idle" (Board.state_name board "A")
    done
  ) ;

  example "the agent is released if its director's script raises an exception that gets handled" (fun () ->
    let board = start_directors ~actor [ (fun { board ; _ } ->
      try AgentAcquisition.with_acquired board channel (fun _ -> failwith "stage fright") with
      | Failure _ -> ()
    ) ] in
    run board 10;
    Alcotest.(check string) "released" "Released" (Board.state_name board "A")
  )
]
