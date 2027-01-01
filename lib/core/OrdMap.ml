open Common

module type NAMED = sig
  type t
  val name : t -> string
end

module type S = sig
  type elem
  type t
  val of_list : elem list -> t
  val to_list : t -> elem list
  val find_opt : t -> string -> elem option
  val first : t -> elem option
  val next : t -> elem -> elem
  val prev : t -> elem -> elem
  val search : t -> string -> elem list
end

module Make (Named : NAMED) : S with type elem = Named.t = struct
  type elem = Named.t

  type t = {
    elems : elem array ;
    (** All elements in order *)

    index_of : int StringMap.t ;
    (** Maps the name of each element to its index in [elems] *)
  }

  let of_list (elems : elem list) : t =
    let add_index ((i, index_of) : int * int StringMap.t) (elem : elem) : int * int StringMap.t =
      let name = Named.name elem in
      if StringMap.mem name index_of then
        invalid_arg (Printf.sprintf "two elements are named \"%s\"" name);
      (i + 1, StringMap.add name i index_of)
    in
    let _, index_of = List.fold_left add_index (0, StringMap.empty) elems in
    { elems = Array.of_list elems ; index_of }

  let to_list (map : t) : elem list =
    Array.to_list map.elems

  let find_opt (map : t) (name : string) : elem option =
    Option.map (Array.get map.elems) (StringMap.find_opt name map.index_of)

  let first (map : t) : elem option =
    if Array.length map.elems = 0 then None else Some map.elems.(0)

  let shift (map : t) (elem : elem) (amount : int) : elem =
    let count = Array.length map.elems in
    let i = StringMap.find (Named.name elem) map.index_of in
    map.elems.((i + amount + count) mod count)

  let next (map : t) (elem : elem) : elem = shift map elem 1
  let prev (map : t) (elem : elem) : elem = shift map elem (-1)

  let contains (text : string) (s : string) : bool =
    (** Does [text] occur within [s]? *)
    let n = String.length text in
    let rec search_from (i : int) : bool =
      i + n <= String.length s && (String.sub s i n = text || search_from (i + 1))
    in
    search_from 0

  let search (map : t) (text : string) : elem list =
    let text = String.lowercase_ascii text in
    List.filter
      (fun elem -> contains text (String.lowercase_ascii (Named.name elem)))
      (to_list map)
end
