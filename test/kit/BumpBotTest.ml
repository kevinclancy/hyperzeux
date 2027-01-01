open Property
open Sandbox

let cases : unit Alcotest.test_case list = [
  example "runs its script once per bump, ignoring bumps while it is busy" (fun () ->
    let bumpers = ref [] in
    let bot = BumpBot.create ~speed:6. "bot" (Still "bot.png") Color.white (fun _ other ->
      bumpers := PuppetExternal.get_name other :: !bumpers;
      Script.wait 10
    ) in
    let pest = scripted "pest" (fun _ ->
      for _ = 1 to 5 do ignore (Script.submit (Walk East)) done;
      Script.wait 20;
      ignore (Script.submit (Walk East))
    ) in
    let board = start [ { bundle with agent_classes = [ bot ; pest ] } ] (blueprint [ ('A', "pest") ; ('B', "bot") ] [ "AB" ]) in
    run board 20;
    Alcotest.(check (list string)) "once" [ "A" ] !bumpers;
    run board 30;
    Alcotest.(check (list string)) "twice" [ "A" ; "A" ] !bumpers
  )
]
