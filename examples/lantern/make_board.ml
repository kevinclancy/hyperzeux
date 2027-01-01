(** Writes the game's board to a file:
    dune exec examples/lantern/make_board.exe -- examples/lantern/lantern.board *)

open Hyperzeux

let () =
  match Sys.argv with
  | [| _ ; filename |] ->
    begin match BoardFile.save (Lantern.World.create ()) filename with
    | Ok () -> Printf.printf "Saved %s\n" filename
    | Error reason -> prerr_endline reason; exit 1
    end
  | _ ->
    prerr_endline "usage: make_board FILENAME";
    exit 2
