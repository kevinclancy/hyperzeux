open Property

let count_ticks (script : unit -> 'a) : int * 'a =
  (** Runs [script] to completion, and returns the number of ticks that passed along with the result *)
  let script = Script.create script in
  let rec loop (ticks : int) : int * 'a =
    match Script.resume script Success with
    | Submitted _ -> loop (ticks + 1)
    | Finished v -> (ticks, v)
  in
  loop 0

let cases : unit Alcotest.test_case list = [
  holds "submitting n actions takes n ticks" (int 0 20) (fun n ->
    let script () : string =
      for _ = 1 to n do
        ignore (Script.submit Wait)
      done;
      "done"
    in
    Alcotest.(check (pair int string)) "ticks and result" (n, "done") (count_ticks script)
  ) ;

  holds "waiting for n ticks takes n ticks" (int (-3) 20) (fun n ->
    Alcotest.(check int) "ticks" (max 0 n) (fst (count_ticks (fun () -> Script.wait n)))
  ) ;

  example "submit returns the result of the action" (fun () ->
    let script = Script.create (fun () -> let first = Script.submit (Walk North) in (first, Script.submit Wait)) in
    check_true "walks" (Script.resume script Success = Submitted (Action.Walk North));
    check_true "waits" (Script.resume script Failure = Submitted Action.Wait);
    check_true "results" (Script.resume script Success = Finished (Action.Failure, Action.Success))
  ) ;

  example "cancelling a script lets it clean up" (fun () ->
    let log = ref [] in
    let script = Script.create (fun () ->
      Fun.protect ~finally:(fun () -> log := "cleaned up" :: !log) (fun () ->
        Script.wait 5;
        log := "finished" :: !log
      )
    ) in
    ignore (Script.resume script Success);
    Script.cancel script;
    Script.cancel script;
    Alcotest.(check (list string)) "only cleanup ran" [ "cleaned up" ] !log
  ) ;

  example "cancelling a script that never started does nothing" (fun () ->
    Script.cancel (Script.create (fun () -> Alcotest.fail "the script ran"))
  ) ;

  example "exceptions pass through" (fun () ->
    let script = Script.create (fun () -> Script.wait 1; failwith "oops") in
    ignore (Script.resume script Success);
    Alcotest.check_raises "raised" (Failure "oops") (fun () -> ignore (Script.resume script Success))
  )
]
