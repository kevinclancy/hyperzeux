(** The keys that agents can respond to *)

type t =
  | Left
  | Right
  | Up
  | Down
  | Space

type event =
  | Pressed of t
  | Released of t

let all : t list = [ Left ; Right ; Up ; Down ; Space ]
