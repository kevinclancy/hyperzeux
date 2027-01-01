let assemble (board : BoardInterface.t)
             (actors : (unit AgentAcquisition.channel * string) list) : unit =
  (** Sends each actor to a waypoint. They all walk at the same time. *)
  let rec acquire_all (actors : (unit AgentAcquisition.channel * string) list)
                      (arrivals : unit Reply.t list) : unit =
    match actors with
    | [] ->
      List.iter Script.await arrivals
    | (channel, waypoint) :: rest ->
      AgentAcquisition.with_acquired board channel (fun actor ->
        let arrival =
          AgentAcquisition.send_command board actor (fun context () ->
            Walking.walk_to context waypoint
          )
        in
        acquire_all rest (arrival :: arrivals)
      )
  in
  acquire_all actors []
