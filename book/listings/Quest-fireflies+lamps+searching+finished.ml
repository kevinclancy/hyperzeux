let fireflies : string list = [ "Ember" ; "Flicker" ; "Glimmer" ]
(** The name of each firefly *)

let lamps : string list = [ "lamp 1" ; "lamp 2" ; "lamp 3" ; "lamp 4" ]
(** The region containing each of the village's lamps, in the order that they light up *)

let rec searching : int State.blueprint = {
  (* The data is the number of fireflies that have reached the shrine *)
  (State.empty "Searching") with
    script = (fun board found ->
      show_progress board found;
      if found = 0 then introduce board
    ) ;

    handlers = (fun found -> [
      State.on Firefly.perched (fun _ _ ->
        if found + 1 < List.length fireflies then
          Some (State.create searching (found + 1))
        else
          Some (State.create finished ())
      ) ;
      State.on Elder.ask_progress (fun board reply ->
        board.fulfil reply found;
        None
      )
    ])
}

and finished : unit State.blueprint = {
  (State.empty "Finished") with
    script = (fun board () ->
      Hud.show board "The lantern is lit!";
      conclude board
    ) ;

    handlers = (fun () -> [
      State.on Elder.ask_progress (fun board reply ->
        board.fulfil reply (List.length fireflies);
        None
      )
    ])
}
