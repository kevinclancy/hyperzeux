open Common
open Property
open Sandbox

let walk (d : Direction.t) : Action.result =
  Script.submit (Walk d)

let bundle_with (agent_classes : Agent.agent_class list) : Bundle.t list =
  [ { bundle with agent_classes } ]

(* A crowd of agents that walk around randomly *)

let crowd : (string list * int) generator =
  (** A random map, along with a seed *)
  fun rng ->
    let width = int 2 8 rng in
    let row (_ : int) : string =
      String.init width (fun _ -> match int 0 9 rng with 0 | 1 -> '#' | 2 | 3 | 4 -> '*' | _ -> '.')
    in
    (List.init (int 2 8 rng) row, int 0 1000 rng)

let start_crowd ((rows, seed) : string list * int) : Board.t =
  (** Starts a game where each ['*'] is an agent that walks around randomly *)
  let wanderer = scripted "wanderer" (fun _ ->
    let rng = Random.State.make [| seed |] in
    while true do
      if int 0 5 rng = 0 then Script.wait (int 1 3 rng) else ignore (walk (one_of Direction.all rng))
    done
  ) in
  let bp = blueprint [] rows in
  List.iteri (fun y row ->
    String.iteri (fun x c ->
      if c = '*' then
        Blueprint.add_agent bp {
          name = Printf.sprintf "%d,%d" x y ; agent_class = "wanderer" ;
          color = Color.white ; position = pos x y ; speed = None
        }
    ) row
  ) rows;
  start ~seed (bundle_with [ wanderer ]) bp

let positions (board : Board.t) : Position.t StringMap.t =
  StringMap.of_list (List.map (fun p -> (Puppet.get_name p, Puppet.get_pos p)) (Board.puppets board))

let cases : unit Alcotest.test_case list = [
  holds "agents never overlap, pass through each other, or enter walls" crowd (fun (rows, seed) ->
    let board = start_crowd (rows, seed) in
    for _ = 1 to 50 do
      let before = positions board in
      run board 1;
      let after = positions board in
      let all (m : Position.t StringMap.t) : Position.t list = List.map snd (StringMap.to_list m) in
      check_true "distinct positions" (List.length (List.sort_uniq compare (all after)) = StringMap.cardinal after);
      StringMap.iter (fun name (pos : Position.t) ->
        let old : Position.t = StringMap.find name before in
        if pos <> old then begin
          let { x ; y } : Cell.t = pos.cell in
          check_true "moved by one cell" (abs (x - old.cell.x) + abs (y - old.cell.y) = 1);
          check_true "was not occupied" (not (List.mem pos (all before)));
          check_true "not a wall" ((List.nth rows y).[x] <> '#')
        end
      ) after
    done
  ) ;

  holds "the same seed leads to the same game" crowd (fun crowd ->
    let a = start_crowd crowd in
    let b = start_crowd crowd in
    run a 50;
    run b 50;
    check_true "same" (positions a = positions b)
  ) ;

  example "an agent can't step into a cell that is being vacated, whatever the agents are called" (fun () ->
    let runner = scripted "runner" (fun _ -> ignore (walk East)) in
    let check (row : string) (follower : string) (leader : string) : unit =
      let board = start (bundle_with [ runner ]) (blueprint [ ('A', "runner") ; ('B', "runner") ] [ row ]) in
      run board 1;
      Alcotest.check coordinates "the leader moved" (2, 0) (cell board leader);
      Alcotest.check coordinates "the follower didn't" (0, 0) (cell board follower)
    in
    check "AB." "A" "B";
    check "BA." "B" "A"
  ) ;

  example "agents that run into each other head-on both stay put, and both feel it" (fun () ->
    let bumps = ref [] in
    let class_ (name : string) (d : Direction.t) : Agent.agent_class =
      agent_class name (fun () ->
        Agent.State.create {
          (Agent.State.empty "Charging") with
            script = (fun _ () -> ignore (walk d)) ;
            on_event = (fun { me ; _ } () (Bumped_by other) ->
              bumps := (Puppet.get_name me, PuppetExternal.get_name other) :: !bumps;
              None
            )
        } ()
      )
    in
    let board = start (bundle_with [ class_ "right" East ; class_ "left" West ])
      (blueprint [ ('A', "right") ; ('B', "left") ] [ "AB" ]) in
    run board 1;
    check_true "nobody has been told yet" (!bumps = []);
    run board 1;
    Alcotest.(check (list (pair string string))) "bumps" [ ("A", "B") ; ("B", "A") ] (List.sort compare !bumps);
    Alcotest.check coordinates "A" (0, 0) (cell board "A");
    Alcotest.check coordinates "B" (1, 0) (cell board "B")
  ) ;

  example "walls and the edges of the board are impassable" (fun () ->
    let results = ref [] in
    let prisoner = scripted "prisoner" (fun _ ->
      results := List.map walk Direction.all
    ) in
    let board = start (bundle_with [ prisoner ]) (blueprint [ ('A', "prisoner") ] [ "A#" ; "#." ]) in
    run board 5;
    check_true "all failed" (!results = Action.[ Failure ; Failure ; Failure ; Failure ])
  ) ;

  example "messages are received one tick after they are sent, whatever the agents are called" (fun () ->
    let channel : string Channel.t = Channel.create "gossip" in
    let check (speaker : char) (listener : char) : unit =
      let tick = ref 0 in
      let heard = ref None in
      let speaker_class = scripted "speaker" (fun { board ; _ } -> Script.wait 3; board.send channel (string_of_int !tick)) in
      let listener_class = agent_class "listener" (fun () ->
        Agent.State.create {
          (Agent.State.empty "Listening") with
            handlers = (fun () -> [ Agent.State.on channel (fun _ msg -> heard := Some (msg, !tick); None) ])
        } ()
      ) in
      let board = start (bundle_with [ speaker_class ; listener_class ])
        (blueprint [ (speaker, "speaker") ; (listener, "listener") ] [ "A.B" ]) in
      for t = 1 to 10 do
        tick := t;
        run board 1
      done;
      Alcotest.(check (option (pair string int))) "sent on tick 4, heard on tick 5" (Some ("4", 5)) !heard
    in
    check 'A' 'B';
    check 'B' 'A'
  ) ;

  example "a broadcast reaches every subscriber" (fun () ->
    let channel : unit Channel.t = Channel.create "alarm" in
    let heard = ref [] in
    let guard = agent_class "guard" (fun () ->
      Agent.State.create {
        (Agent.State.empty "OnDuty") with
          handlers = (fun () -> [
            Agent.State.on channel (fun { me ; _ } () -> heard := Puppet.get_name me :: !heard; None)
          ])
      } ()
    ) in
    let thief = scripted "thief" (fun { board ; _ } -> board.send channel ()) in
    let board = start (bundle_with [ guard ; thief ])
      (blueprint [ ('A', "guard") ; ('B', "guard") ; ('C', "guard") ; ('T', "thief") ] [ "ABCT" ]) in
    run board 2;
    Alcotest.(check (list string)) "everyone heard" [ "A" ; "B" ; "C" ] (List.sort compare !heard)
  ) ;

  example "a message that should have been heard, but wasn't, is an error" (fun () ->
    let channel : unit Channel.t = Channel.create ~expected_subscribers:1 "hotline" in
    let caller = scripted "caller" (fun { board ; _ } -> board.send channel ()) in
    let board = start (bundle_with [ caller ]) (blueprint [ ('A', "caller") ] [ "A" ]) in
    run board 1;
    match run board 1 with
    | () -> Alcotest.fail "nobody noticed"
    | exception Failure _ -> ()
  ) ;

  example "color changes are noticed on the next tick, whatever the agents are called" (fun () ->
    let check (chameleon : char) (observer : char) : unit =
      let seen = ref [] in
      let chameleon_class = scripted "chameleon" (fun { me ; _ } -> Script.wait 2; Puppet.set_color me Color.red) in
      let observer_class = scripted "observer" (fun { board ; _ } ->
        for _ = 1 to 5 do
          seen := Color.equal Color.red (PuppetExternal.get_color (board.get_puppet (String.make 1 chameleon))) :: !seen;
          Script.wait 1
        done
      ) in
      let board = start (bundle_with [ chameleon_class ; observer_class ])
        (blueprint [ (chameleon, "chameleon") ; (observer, "observer") ] [ "AB" ]) in
      run board 5;
      Alcotest.(check (list bool)) "red from tick 4 onward" [ false ; false ; false ; true ; true ] (List.rev !seen)
    in
    check 'A' 'B';
    check 'B' 'A'
  ) ;

  example "speeds are accurate, even if they don't divide the tick rate" (fun () ->
    List.iter (fun speed ->
      let runner = scripted ~speed "runner" (fun _ -> while true do ignore (walk East) done) in
      let board = start (bundle_with [ runner ]) (blueprint [ ('A', "runner") ] [ "A" ^ String.make 200 '.' ]) in
      run board (10 * Config.ticks_per_second);
      let expected = Float.to_int (speed *. Config.speed *. 10.) in
      check_true (Printf.sprintf "speed %g" speed) (abs (fst (cell board "A") - expected) <= 1)
    ) [ 0.3 ; 0.8 ; 1. ; 1.7 ]
  ) ;

  example "region agents are told who enters and leaves" (fun () ->
    let log = ref [] in
    let watcher : RegionAgent.region_agent_class = {
      name = "vault" ;
      initial_state = (fun () ->
        RegionAgent.State.create {
          (RegionAgent.State.empty "Watching") with
            on_event = (fun _ () event ->
              log := (match event with
                | Entered_by p -> "+" ^ PuppetExternal.get_name p
                | Exited_by p -> "-" ^ PuppetExternal.get_name p) :: !log;
              None
            )
        } ()
      )
    } in
    let runner = scripted "runner" (fun _ -> for _ = 1 to 4 do ignore (walk East) done) in
    let board = start [ { bundle with agent_classes = [ runner ] ; region_agent_classes = [ watcher ] } ]
      (blueprint [ ('A', "runner") ] [ "A...." ] ~regions:[ ("vault", (1, 0, 2, 0)) ]) in
    run board 6;
    Alcotest.(check (list string)) "events" [ "+A" ; "-A" ] (List.rev !log)
  ) ;

  example "every key event is handled, even if several happen during one tick" (fun () ->
    let log = ref [] in
    let pianist = agent_class "pianist" (fun () ->
      Agent.State.create {
        (Agent.State.empty "Playing") with
          on_key_pressed = (fun _ () key -> log := Key.Pressed key :: !log; None) ;
          on_key_released = (fun _ () key -> log := Key.Released key :: !log; None)
      } ()
    ) in
    let board = start (bundle_with [ pianist ]) (blueprint [ ('A', "pianist") ] [ "A" ]) in
    let keys = Key.[ Pressed Up ; Pressed Left ; Released Up ; Pressed Space ; Released Down ] in
    Board.step board keys;
    check_true "all keys, in order" (List.rev !log = keys)
  ) ;

  example "text appears in regions, and is cut off where it doesn't fit" (fun () ->
    let writer = scripted "writer" (fun { board ; _ } ->
      board.draw_text "sign" ~fill:"wall" Color.red [ "hello" ; "x" ; "too low" ]
    ) in
    let board = start (bundle_with [ writer ])
      (blueprint [ ('A', "writer") ] [ "A...." ; "....." ; "....." ] ~regions:[ ("sign", (1, 1, 3, 2)) ]) in
    run board 1;
    let object_name (x : int) (y : int) : string = (TileGrid.get (Board.tiles board layer) { x ; y }).object_name in
    let row (y : int) : string list = List.init 5 (fun x -> object_name x y) in
    let c = AsciiFont.object_for_char in
    Alcotest.(check (list string)) "first row" [ "empty" ; c 'h' ; c 'e' ; c 'l' ; "empty" ] (row 1);
    Alcotest.(check (list string)) "second row" [ "empty" ; c 'x' ; "wall" ; "wall" ; "empty" ] (row 2)
  ) ;

  example "every mistake in a blueprint is reported" (fun () ->
    let bp = blueprint [ ('A', "unicorn") ] [ "A." ] ~ambient_agents:[ "ghost" ] in
    TileGrid.set (Blueprint.layer bp layer) { x = 1 ; y = 0 } { object_name = "lava" ; color = Color.red };
    match Board.create ~screen_size (Catalog.of_bundles [ bundle ]) bp with
    | Ok _ -> Alcotest.fail "accepted a bad blueprint"
    | Error problems -> Alcotest.(check int) "number of problems" 3 (List.length problems)
  ) ;

  example "playing doesn't modify the blueprint, or affect later games" (fun () ->
    let runner = agent_class "runner" (fun () ->
      Agent.State.create {
        (Agent.State.empty "Running") with
          script = (fun { board ; _ } steps ->
            board.draw_text "sign" ~fill:"wall" Color.red [];
            while !steps < 3 do
              incr steps;
              ignore (walk East)
            done
          )
      } (ref 0)
    ) in
    let bp = blueprint [ ('A', "runner") ] [ "A..." ; "...." ] ~regions:[ ("sign", (0, 1, 3, 1)) ] in
    let before = BlueprintTest.contents (Result.get_ok (BoardFile.decode (BoardFile.encode bp))) in
    for _ = 1 to 2 do
      let board = start (bundle_with [ runner ]) bp in
      run board 5;
      Alcotest.check coordinates "ran three cells" (3, 0) (cell board "A")
    done;
    check_true "unmodified" (BlueprintTest.contents bp = before)
  ) ;

  example "stopping a game lets scripts clean up" (fun () ->
    let cleaned_up = ref false in
    let tidy = scripted "tidy" (fun _ -> Fun.protect ~finally:(fun () -> cleaned_up := true) (fun () -> Script.wait 100)) in
    let board = start (bundle_with [ tidy ]) (blueprint [ ('A', "tidy") ] [ "A" ]) in
    run board 1;
    Board.stop board;
    check_true "cleaned up" !cleaned_up
  )
]
