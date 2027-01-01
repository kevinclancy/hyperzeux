open Property

let frames : float list generator =
  list 200 (fun rng -> Random.State.float rng Clock.max_frame)

let cases : unit Alcotest.test_case list = [
  holds "the number of ticks matches the time that has passed" frames (fun frames ->
    let clock = Clock.create () in
    let ticks = List.fold_left (fun total frame -> total + Clock.advance clock frame) 0 frames in
    let seconds = List.fold_left (+.) 0. frames in
    check_true "within one tick" (Float.abs (seconds *. Float.of_int Config.ticks_per_second -. Float.of_int ticks) <= 1. +. 1e-6)
  ) ;

  example "a long pause doesn't cause an avalanche of ticks" (fun () ->
    check_true "bounded" (Clock.advance (Clock.create ()) 60. <= 6)
  )
]
