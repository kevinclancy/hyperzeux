let eavesdrop : RegionAgent.region_agent_class =
  Trigger.create "earshot" ~repeat:true (fun board _ ->
    let say (name : string) : string list -> unit =
      Speech.say board ~speaker:(board.get_puppet name)
    in
    Speech.say board [ "You overhear a conversation." ];
    say "Ada" [ "Did you hear? The lever in the cellar" ; "has been pulled forty times." ];
    say "Bea" [ "Forty! What does it even do?" ];
    say "Ada" [ "Nothing, as far as I can tell." ];
    Speech.close board
  )
