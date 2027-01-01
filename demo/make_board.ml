(** Writes the demo's board to a file: dune exec demo/make_board.exe -- demo/starter.board *)

open Hyperzeux

let () =
  match Sys.argv with
  | [| _ ; filename |] ->
    begin match BoardFile.save (Big_board.StarterBoard.create ()) filename with
    | Ok () -> Printf.printf "Saved %s\n" filename
    | Error reason -> prerr_endline reason; exit 1
    end
  | _ ->
    prerr_endline "usage: make_board FILENAME";
    exit 2
