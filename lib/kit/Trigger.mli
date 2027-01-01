(** Region agents that run a script when somebody walks into their region *)

type filter =
  | PlayerOnly
  (** Only the player, i.e. the agent named [Player.agent_name] *)
  | PuppetNamed of string
  (** Only the agent with the given name *)
  | AnyPuppet
  (** Every agent *)

val create : ?filter:filter ->
             ?repeat:bool ->
             string ->
             (BoardInterface.t -> PuppetExternal.t -> unit) ->
             RegionAgent.region_agent_class
(** [create ?filter ?repeat name script] is a region agent class for the region named [name]. Its agents
    run [script board puppet] when [puppet] enters the region.

    ## Parameters

    * [filter] - Whose entrance triggers the script. [PlayerOnly] by default.

    * [repeat] - Can the script be triggered again after it has finished? [false] by default. Either way,
      it can't be triggered while it is running. *)
