(** Runs the demo game. Use this from the root of the project, so that the images can be found.

    * [dune exec demo/main.exe] opens the editor. Press Ctrl-P to play.

    * [dune exec demo/main.exe -- my.board] opens the editor with a different board.

    * [dune exec demo/main.exe -- --play] plays the game without the editor. *)

open Hyperzeux

let starter_board = "demo/starter.board"

let () =
  let asset_directories = [ "demo/images" ] in
  match List.tl (Array.to_list Sys.argv) with
  | [ "--play" ] ->
    App.play ~asset_directories ~board:starter_board Big_board.BigBoard.bundles
  | [] ->
    App.edit ~asset_directories ~board:starter_board Big_board.BigBoard.bundles
  | [ board ] ->
    App.edit ~asset_directories ~board Big_board.BigBoard.bundles
  | _ ->
    prerr_endline "usage: main [--play | BOARD]";
    exit 2
