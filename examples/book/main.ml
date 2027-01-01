(** Opens one of the book's lessons in the editor: dune exec examples/book/main.exe -- levers *)

open Hyperzeux
open Lessons

let () =
  let lesson = match Sys.argv with [| _ ; name |] -> Contents.find name | _ -> None in
  match lesson with
  | Some lesson ->
    App.edit lesson.bundles
      ~title:lesson.name
      ~asset_directories:[ "examples/book/images" ; "examples/lantern/images" ]
      ~board:(Contents.board_file lesson)
  | None ->
    let names = List.map (fun (lesson : Contents.lesson) -> lesson.name) Contents.lessons in
    Printf.eprintf "usage: main LESSON, where LESSON is one of: %s\n" (String.concat ", " names);
    exit 2
