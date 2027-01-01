open Property

type crowd = {
  solid : bool array ;
  agents : Position.t array ;
  (** The position of each agent, which are identified by their index *)

  targets : Position.t array ;
  (** Where each agent wants to go *)

  seed : int ;
}

let width = 6
(** The size of the square that our crowds are in. Targets can be just outside of it. *)

let crowd : crowd generator =
  fun rng ->
    let solid = Array.init (width * width) (fun _ -> int 1 10 rng <= 2) in
    let free = List.filter (fun i -> not solid.(i)) (List.init (width * width) Fun.id) in
    let agents = Array.of_list (List.filter (fun _ -> bool rng) free) in
    let agents = Array.map (fun i -> Sandbox.pos (i mod width) (i / width)) agents in
    { solid ; agents ; targets = Array.map (fun p -> Position.step p (one_of Direction.all rng)) agents ; seed = int 0 1000 rng }

let is_open (crowd : crowd) ({ cell = { x ; y } ; _ } : Position.t) : bool =
  0 <= x && x < width && 0 <= y && y < width && not crowd.solid.(y * width + x)

let occupant (crowd : crowd) (pos : Position.t) : int option =
  Array.find_index (fun other -> other = pos) crowd.agents

let resolve ?(order : int list -> int list = Fun.id) (crowd : crowd) : (int * Position.t * int Movement.outcome) list =
  let indices = order (List.init (Array.length crowd.agents) Fun.id) in
  let requests = List.map (fun agent : int Movement.request -> { agent ; target = crowd.targets.(agent) }) indices in
  Movement.resolve (Random.State.make [| crowd.seed |]) ~is_open:(is_open crowd) ~occupant:(occupant crowd) requests
  |> List.map (fun (({ agent ; target } : int Movement.request), outcome) -> (agent, target, outcome))

let cases : unit Alcotest.test_case list = [
  holds "exactly one request for each available target succeeds" ~count:500 crowd (fun crowd ->
    let outcomes = resolve crowd in
    List.iter (fun (_, target, _) ->
      let moved = List.filter (fun (_, t, outcome) -> t = target && outcome = Movement.Moved) outcomes in
      let available = is_open crowd target && occupant crowd target = None in
      Alcotest.(check int) "number of winners" (if available then 1 else 0) (List.length moved)
    ) outcomes
  ) ;

  holds "everyone who fails finds out what they ran into" ~count:500 crowd (fun crowd ->
    let outcomes = resolve crowd in
    List.iter (fun (agent, target, outcome) ->
      match (outcome : int Movement.outcome) with
      | Moved ->
        ()
      | Obstructed ->
        check_true "obstructed by scenery" (not (is_open crowd target))
      | Hit other ->
        check_true "not themselves" (other <> agent);
        check_true "the occupant or the winner" (
          match occupant crowd target with
          | Some occupant -> occupant = other
          | None -> List.exists (fun (a, t, o) -> a = other && t = target && o = Movement.Moved) outcomes
        )
    ) outcomes
  ) ;

  example "the order of requests doesn't matter" (fun () ->
    (* Three agents want to step into the same cell *)
    let crowd (seed : int) : crowd = {
      solid = Array.make (width * width) false ;
      agents = [| Sandbox.pos 1 2 ; Sandbox.pos 2 1 ; Sandbox.pos 3 2 |] ;
      targets = Array.make 3 (Sandbox.pos 2 2) ;
      seed
    } in
    let wins ?(order : (int list -> int list) option) (agent : int) : int =
      List.length (List.filter
        (fun seed -> List.mem (agent, Sandbox.pos 2 2, Movement.Moved) (resolve ?order (crowd seed)))
        (List.init 3000 Fun.id))
    in
    List.iter (fun agent ->
      check_true "a third of the time" (abs (wins agent - 1000) < 120);
      check_true "a third of the time, in reverse" (abs (wins ~order:List.rev agent - 1000) < 120)
    ) [ 0 ; 1 ; 2 ]
  )
]
