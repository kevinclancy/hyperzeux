open Property

module Names = OrdMap.Make(struct
  type t = string
  let name (s : string) : string = s
end)

let names : string list generator =
  (** Between 1 and 8 distinct names *)
  fun rng -> List.sort_uniq compare (list ~min:1 8 string rng) |> List.rev

let cases : unit Alcotest.test_case list = [
  holds "to_list (of_list elems) = elems" names (fun elems ->
    Alcotest.(check (list string)) "same elements" elems (Names.to_list (Names.of_list elems))
  ) ;

  holds "elements can be found by name" names (fun elems ->
    let map = Names.of_list elems in
    List.iter (fun e -> Alcotest.(check (option string)) "found" (Some e) (Names.find_opt map e)) elems
  ) ;

  holds "next and prev are inverses" names (fun elems ->
    let map = Names.of_list elems in
    List.iter (fun e ->
      Alcotest.(check string) "next (prev e)" e (Names.next map (Names.prev map e));
      Alcotest.(check string) "prev (next e)" e (Names.prev map (Names.next map e))
    ) elems
  ) ;

  holds "next visits every element once" names (fun elems ->
    let map = Names.of_list elems in
    let rec visit (e : string) (n : int) : string list =
      if n = 0 then [] else e :: visit (Names.next map e) (n - 1)
    in
    List.iter (fun start ->
      let visited = visit start (List.length elems) in
      Alcotest.(check (list string)) "all visited" (List.sort compare elems) (List.sort compare visited)
    ) elems
  ) ;

  example "search ignores case and preserves order" (fun () ->
    let map = Names.of_list [ "Wall" ; "plant" ; "checkered_wall" ; "empty" ] in
    Alcotest.(check (list string)) "matches" [ "Wall" ; "checkered_wall" ] (Names.search map "WALL");
    Alcotest.(check (list string)) "no matches" [] (Names.search map "zebra")
  ) ;

  example "duplicate names are rejected" (fun () ->
    match Names.of_list [ "a" ; "b" ; "a" ] with
    | _ -> Alcotest.fail "accepted duplicate names"
    | exception Invalid_argument _ -> ()
  )
]
