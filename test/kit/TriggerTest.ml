open Property
open Sandbox

let count_triggers ?(filter : Trigger.filter option) ?(repeat : bool option) () : int * int =
  (** Has the player and a stranger walk back and forth across a region. Returns the number of times
      that the script was triggered by the player and the stranger, respectively. *)
  let by_player = ref 0 in
  let by_stranger = ref 0 in
  let trigger = Trigger.create ?filter ?repeat "trap" (fun _ puppet ->
    incr (if PuppetExternal.get_name puppet = "player" then by_player else by_stranger)
  ) in
  let pacer = scripted "pacer" (fun { me ; _ } ->
    for _ = 1 to 3 do
      List.iter (Walking.walk me) [ East ; East ; West ; West ]
    done
  ) in
  let bp = blueprint [ ('S', "pacer") ] [ "..." ; "S.." ] ~regions:[ ("trap", (1, 0, 1, 1)) ] in
  Blueprint.add_agent bp {
    name = Player.agent_name ; agent_class = "pacer" ; color = Color.white ; position = pos 0 0 ; speed = None
  };
  let board = start [ { bundle with agent_classes = [ pacer ] ; region_agent_classes = [ trigger ] } ] bp in
  run board 30;
  (!by_player, !by_stranger)

let cases : unit Alcotest.test_case list = [
  example "by default, only the player triggers the script, and only once" (fun () ->
    Alcotest.(check (pair int int)) "counts" (1, 0) (count_triggers ())
  ) ;

  example "a repeating trigger fires upon each entrance" (fun () ->
    Alcotest.(check (pair int int)) "counts" (6, 0) (count_triggers ~repeat:true ())
  ) ;

  example "a trigger can be restricted to a particular agent" (fun () ->
    Alcotest.(check (pair int int)) "counts" (0, 6) (count_triggers ~repeat:true ~filter:(PuppetNamed "S") ())
  ) ;

  example "a trigger can respond to anybody" (fun () ->
    let by_player, by_stranger = count_triggers ~filter:AnyPuppet () in
    Alcotest.(check int) "once in total" 1 (by_player + by_stranger)
  )
]
