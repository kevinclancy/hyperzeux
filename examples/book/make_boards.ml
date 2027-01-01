(** Writes the board of every lesson to a file: dune exec examples/book/make_boards.exe *)

open Hyperzeux
open Lessons

let () =
  List.iter (fun (lesson : Contents.lesson) ->
    match BoardFile.save (lesson.board ()) (Contents.board_file lesson) with
    | Ok () -> Printf.printf "Saved %s\n" (Contents.board_file lesson)
    | Error reason -> prerr_endline reason; exit 1
  ) Contents.lessons
