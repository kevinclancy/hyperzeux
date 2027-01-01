(** Runs the game. Use this from the root of the project, so that the images can be found.

    * [dune exec examples/lantern/main.exe] plays the game.

    * [dune exec examples/lantern/main.exe -- --edit] opens it in the editor. *)

open Hyperzeux

let () =
  let title = "The Lantern of Hollow Hill" in
  let asset_directories = [ "examples/lantern/images" ] in
  let board = "examples/lantern/lantern.board" in
  match Sys.argv with
  | [| _ |] ->
    App.play ~title ~asset_directories ~board Lantern.Game.bundles
  | [| _ ; "--edit" |] ->
    App.edit ~title ~asset_directories ~board Lantern.Game.bundles
  | _ ->
    prerr_endline "usage: main [--edit]";
    exit 2
