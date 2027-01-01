(** An ambient agent which plays the background music controlled by [Music] *)

val ambient_agent_class : (module MusicPlayer.S) -> AmbientAgent.ambient_agent_class
(** [ambient_agent_class (module Player)] is a class named "Maestro", whose agents play music using [Player].

    A maestro always stops the song that it started, even if the game ends in the middle of it. *)
