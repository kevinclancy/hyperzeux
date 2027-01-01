let try_walk (me : Puppet.t) (d : Direction.t) : Action.result =
  Puppet.set_facing me d;
  Script.submit (Walk d)

let rec walk (me : Puppet.t) (d : Direction.t) : unit =
  match try_walk me d with
  | Success ->
    ()
  | Failure ->
    walk me d

let ticks_between_searches = 10
(** How long to wait before looking for a route again after failing to find one *)

let walk_to ({ board ; me } : Agent.context) (waypoint_name : string) : unit =
  let goal = board.get_waypoint waypoint_name in

  let rec follow (route : Direction.t list) : unit =
    match route with
    | [] ->
      ()
    | d :: rest ->
      begin match try_walk me d with
      | Success ->
        follow rest
      | Failure ->
        find_route ()
      end

  and find_route () : unit =
    match board.get_path (Puppet.get_pos me) goal with
    | Some route ->
      follow route
    | None ->
      Script.wait ticks_between_searches;
      find_route ()
  in
  find_route ()
