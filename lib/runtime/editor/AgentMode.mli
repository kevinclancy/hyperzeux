(** Places agents *)

include Mode.S

val select : t -> Agent.agent_class -> unit
(** Changes the class of agent being placed *)
