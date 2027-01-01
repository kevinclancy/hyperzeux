(** Common assumptions for agent states to check using [assert_invariants] *)

let in_region (region_name : string) ({ board ; me } : Agent.context) (_ : 's) : unit =
  (** [in_region region_name] asserts that the agent is inside the region named [region_name].
      For example: [{ (Agent.State.empty "Guarding") with assert_invariants = Invariants.in_region "vault" }] *)
  if not (Region.contains (board.get_region region_name) (Puppet.get_pos me)) then
    failwith (Printf.sprintf "agent \"%s\" has strayed from region \"%s\"" (Puppet.get_name me) region_name)

let region_contains (region_name : string) (agent_names : string list) (board : BoardInterface.t) (_ : 's) : unit =
  (** [region_contains region_name agent_names] asserts that each agent in [agent_names] is inside the region
      named [region_name] *)
  let region = board.get_region region_name in
  List.iter (fun name ->
    if not (Region.contains region (PuppetExternal.get_pos (board.get_puppet name))) then
      failwith (Printf.sprintf "agent \"%s\" has strayed from region \"%s\"" name region_name)
  ) agent_names
