(** Immutable collections of named elements which remember the order of their elements.
    The editor uses them to let the user cycle and search through the things a game provides. *)

module type NAMED = sig
  type t
  (** The type of elements stored in the map *)

  val name : t -> string
  (** The name that an element is stored under *)
end

module type S = sig
  type elem
  (** The type of elements stored in the map *)

  type t
  (** An ordered collection of elements with distinct names *)

  val of_list : elem list -> t
  (** [of_list elems] contains [elems] in the order listed.

      Raises [Invalid_argument] if two elements share a name. *)

  val to_list : t -> elem list
  (** All elements in order *)

  val find_opt : t -> string -> elem option
  (** [find_opt map name] is the element named [name], if there is one *)

  val first : t -> elem option
  (** The first element, or [None] if the map is empty *)

  val next : t -> elem -> elem
  (** [next map elem] is the element after [elem], wrapping from the last element to the first.

      Precondition: [map] contains an element with [elem]'s name *)

  val prev : t -> elem -> elem
  (** [prev map elem] is the element before [elem], wrapping from the first element to the last.

      Precondition: [map] contains an element with [elem]'s name *)

  val search : t -> string -> elem list
  (** [search map text] lists the elements whose names contain [text], ignoring case, in order *)

  (* LAW:
     to_list (of_list elems) = elems
  *)

  (* LAW:
     For every element e of map, find_opt map (name e) = Some e
  *)

  (* LAW:
     For every element e of map, next map (prev map e) = e = prev map (next map e)
  *)

  (* LAW:
     Starting at any element and applying [next] as many times as there are elements
     visits each element exactly once
  *)
end

module Make (Named : NAMED) : S with type elem = Named.t
