type t = {
  board : Board.t ;
  catalog : Catalog.t ;
}

let start ?(seed : int = 1)
          ?(screen_size : Vec2.t = { x = 1600. ; y = 900. })
          (bundles : Bundle.t list)
          (blueprint : Blueprint.t) : t =
  (** Starts a game. The same seed always leads to the same game. *)
  Random.init seed;
  let catalog = Catalog.of_bundles bundles in
  match Board.create ~seed ~screen_size catalog blueprint with
  | Ok board -> { board ; catalog }
  | Error problems -> failwith (String.concat "\n" problems)

let run (pilot : t) (ticks : int) : unit =
  for _ = 1 to ticks do
    Board.step pilot.board []
  done
