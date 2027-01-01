let show_progress (board : BoardInterface.t) (found : int) : unit =
  Hud.show board (Printf.sprintf "Fireflies: %d of %d" found (List.length fireflies))

let introduce (board : BoardInterface.t) : unit =
  Script.wait_seconds 1.;
  Fun.protect ~finally:(fun () -> Speech.close board) (fun () ->
    Speech.say board [
      "The lantern of Hollow Hill has gone out, and" ;
      "the village lies in darkness." ;
      "" ;
      "(Press Space to continue.)"
    ];
    Speech.say board [ "Perhaps the elder knows what to do." ]
  )
