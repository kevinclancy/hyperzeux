open Property

module State = StateMachine.Make(struct
  type context = string -> unit
  (** Writes to a log *)

  type event = string
  type view = int
  let blank = 0
end)

module Runner = State.Runner

let a_channel : string Channel.t = Channel.create "a"
let b_channel : string Channel.t = Channel.create "b"

let start (state : State.t) : Runner.t * (unit -> string list) =
  (** Starts an agent, and returns it along with a function for reading its log *)
  let log = ref [] in
  (Runner.create (fun line -> log := line :: !log) state, fun () -> List.rev !log)

let rec first : unit State.blueprint = {
  (State.empty "First") with
    script = (fun log () ->
      Fun.protect ~finally:(fun () -> log "first cleaned up") (fun () ->
        log "first started";
        Script.wait 1000
      )
    ) ;
    handlers = (fun () -> [ State.on a_channel (fun log msg -> log ("first heard " ^ msg); Some (State.create second 7)) ]) ;
    on_event = (fun log () event -> log ("first saw " ^ event); None)
}

and second : int State.blueprint = {
  (State.empty "Second") with
    script = (fun log n -> log (Printf.sprintf "second started with %d" n); Script.wait 1; State.set_state (State.create first ())) ;
    handlers = (fun _ -> [ State.on b_channel (fun log msg -> log ("second heard " ^ msg); None) ]) ;
    view = (fun _ n -> n)
}

let cases : unit Alcotest.test_case list = [
  example "changing states abandons the old script and starts the new one" (fun () ->
    let runner, log = start (State.create first ()) in
    ignore (Runner.resume runner Success);
    Runner.receive runner [ "a bird" ] [ Letter (a_channel, "hello") ] [];
    Alcotest.(check string) "state" "Second" (Runner.state_name runner);
    Alcotest.(check int) "view" 7 (Runner.view runner);
    ignore (Runner.resume runner Success);
    Alcotest.(check (list string)) "log"
      [ "first started" ; "first saw a bird" ; "first heard hello" ; "first cleaned up" ; "second started with 7" ]
      (log ())
  ) ;

  example "each letter is read by the state that the agent is in when its turn comes" (fun () ->
    let runner, log = start (State.create first ()) in
    Runner.receive runner [] [ Letter (b_channel, "1") ; Letter (a_channel, "2") ; Letter (b_channel, "3") ; Letter (a_channel, "4") ] [];
    Alcotest.(check (list string)) "log" [ "first heard 2" ; "second heard 3" ] (log ())
  ) ;

  example "a script can change states by itself" (fun () ->
    let runner, _ = start (State.create second 1) in
    check_true "waits" (Runner.resume runner Success = Some Wait);
    check_true "changes states" (Runner.resume runner Success = None);
    Alcotest.(check string) "state" "First" (Runner.state_name runner)
  ) ;

  example "subscriptions depend on the state" (fun () ->
    let runner, _ = start (State.create first ()) in
    check_true "a" (Runner.subscribes_to runner a_channel);
    check_true "not b" (not (Runner.subscribes_to runner b_channel))
  ) ;

  example "violated invariants are noticed" (fun () ->
    let careless = { (State.empty "Careless") with assert_invariants = (fun _ () -> failwith "violated") } in
    let runner, _ = start (State.create careless ()) in
    Alcotest.check_raises "raised" (Failure "violated") (fun () -> Runner.receive runner [] [] [])
  )
]
