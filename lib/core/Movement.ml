type 'agent request = {
  agent : 'agent ;
  target : Position.t ;
}

type 'agent outcome =
  | Moved
  | Hit of 'agent
  | Obstructed

let resolve (rng : Random.State.t)
            ~(is_open : Position.t -> bool)
            ~(occupant : Position.t -> 'agent option)
            (requests : 'agent request list)
            : ('agent request * 'agent outcome) list =

  let contests : (Position.t, int * 'agent request) Hashtbl.t = Hashtbl.create 16 in
  (** Maps each available target to the number of candidates seen so far, and the current favorite among them *)

  let enter_contest (request : 'agent request) : unit =
    if is_open request.target && Option.is_none (occupant request.target) then
      match Hashtbl.find_opt contests request.target with
      | None ->
        Hashtbl.add contests request.target (1, request)
      | Some (count, favorite) ->
        (* The nth candidate replaces the favorite with probability 1/n, which makes all candidates equally likely *)
        let favorite = if Random.State.int rng (count + 1) = 0 then request else favorite in
        Hashtbl.replace contests request.target (count + 1, favorite)
  in
  List.iter enter_contest requests;

  let judge (request : 'agent request) : 'agent request * 'agent outcome =
    let outcome =
      match Hashtbl.find_opt contests request.target with
      | Some (_, winner) ->
        if winner == request then Moved else Hit winner.agent
      | None ->
        if not (is_open request.target) then Obstructed
        else Hit (Option.get (occupant request.target))
    in
    (request, outcome)
  in
  List.map judge requests
