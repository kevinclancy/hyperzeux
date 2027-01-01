open Property

let cases : unit Alcotest.test_case list = [
  holds "popping sorts" (list 100 (int (-20) 20)) (fun priorities ->
    let q = PriorityQueue.create () in
    List.iter (fun p -> PriorityQueue.push q p (p * 2)) priorities;
    let rec drain () : (int * int) list =
      match PriorityQueue.pop q with
      | Some e -> e :: drain ()
      | None -> []
    in
    Alcotest.(check (list (pair int int))) "sorted" (List.map (fun p -> (p, p * 2)) (List.sort compare priorities)) (drain ());
    check_true "empty afterward" (PriorityQueue.is_empty q)
  )
]
