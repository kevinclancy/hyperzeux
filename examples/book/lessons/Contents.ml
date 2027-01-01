(** Every lesson, along with its board and what the board is made out of *)

open Hyperzeux

type lesson = {
  name : string ;
  bundles : Bundle.t list ;
  board : unit -> Blueprint.t ;
}

let lesson (name : string) (bundle : Bundle.t) (board : unit -> Blueprint.t) : lesson =
  { name ; bundles = [ global_bundle ; bundle ] ; board }

let lessons : lesson list = [
  lesson "meadow" Meadow.bundle Meadow.board ;
  lesson "robots" Robots.bundle Robots.board ;
  lesson "grump" Grump.bundle Grump.board ;
  lesson "hopper" Hopper.bundle Hopper.board ;
  lesson "conga" Conga.bundle Conga.board ;
  lesson "levers" Levers.bundle Levers.board ;
  lesson "vault" Vault.bundle Vault.board ;
  lesson "courier" Courier.bundle Courier.board ;
  lesson "gossip" Gossip.bundle Gossip.board ;
  lesson "minimap" Minimap.bundle Minimap.board
]

let find (name : string) : lesson option =
  List.find_opt (fun lesson -> String.equal lesson.name name) lessons

let board_file (lesson : lesson) : string =
  (** Where the lesson's board is stored, relative to the root of the project *)
  Printf.sprintf "examples/book/boards/%s.board" lesson.name
