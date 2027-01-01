open Common

exception Malformed of string
(** Raised by readers upon encountering data that they can't make sense of *)

type source = {
  data : string ;

  mutable position : int ;
  (** The index of the next byte of [data] to read *)
}

type 'a t = {
  write : Buffer.t -> 'a -> unit ;
  read : source -> 'a ;
}

let encode (codec : 'a t) (v : 'a) : string =
  let buffer = Buffer.create 1024 in
  codec.write buffer v;
  Buffer.contents buffer

let decode (codec : 'a t) (data : string) : ('a, string) result =
  let source = { data ; position = 0 } in
  match codec.read source with
  | v ->
    if source.position = String.length data then Ok v else Error "there is unexpected data at the end"
  | exception Malformed reason ->
    Error reason
  | exception Invalid_argument reason ->
    Error reason

let remaining (source : source) : int =
  String.length source.data - source.position

let read_bytes (source : source) (count : int) : string =
  if count < 0 || count > remaining source then raise (Malformed "the data ends too early");
  let bytes = String.sub source.data source.position count in
  source.position <- source.position + count;
  bytes

(* Integers are stored seven bits at a time, least significant first, with the high bit of each byte saying whether more
   bytes follow. First, we move the sign into the lowest bit, so that small negative numbers are short as well. *)
let int : int t =
  let rec write (buffer : Buffer.t) (bits : int) : unit =
    if bits lsr 7 = 0 then
      Buffer.add_uint8 buffer bits
    else begin
      Buffer.add_uint8 buffer (0x80 lor (bits land 0x7F));
      write buffer (bits lsr 7)
    end
  in
  let rec read (source : source) (shift : int) (bits : int) : int =
    if shift >= Sys.int_size then raise (Malformed "an integer is too large");
    let byte = Char.code (read_bytes source 1).[0] in
    let bits = bits lor ((byte land 0x7F) lsl shift) in
    if byte land 0x80 = 0 then bits else read source (shift + 7) bits
  in
  {
    write = (fun buffer n -> write buffer ((n lsl 1) lxor (n asr (Sys.int_size - 1)))) ;
    read = (fun source ->
      let bits = read source 0 0 in
      (bits lsr 1) lxor (- (bits land 1))
    )
  }

let float : float t =
  {
    write = (fun buffer x -> Buffer.add_int64_le buffer (Int64.bits_of_float x)) ;
    read = (fun source -> Int64.float_of_bits (String.get_int64_le (read_bytes source 8) 0))
  }

let string : string t =
  {
    write = (fun buffer s -> int.write buffer (String.length s); Buffer.add_string buffer s) ;
    read = (fun source -> read_bytes source (int.read source))
  }

let pair (a : 'a t) (b : 'b t) : ('a * 'b) t =
  {
    write = (fun buffer (x, y) -> a.write buffer x; b.write buffer y) ;
    read = (fun source ->
      let x = a.read source in
      let y = b.read source in
      (x, y)
    )
  }

let list (codec : 'a t) : 'a list t =
  let rec read_items (source : source) (count : int) (items : 'a list) : 'a list =
    if count = 0 then List.rev items
    else
      let item = codec.read source in
      read_items source (count - 1) (item :: items)
  in
  {
    write = (fun buffer items -> int.write buffer (List.length items); List.iter (codec.write buffer) items) ;
    read = (fun source ->
      let count = int.read source in
      (* Every item occupies at least one byte *)
      if count < 0 || count > remaining source then raise (Malformed "a list has an impossible length");
      read_items source count []
    )
  }

let convert (to_a : 'b -> 'a) (of_a : 'a -> 'b) (codec : 'a t) : 'b t =
  {
    write = (fun buffer v -> codec.write buffer (to_a v)) ;
    read = (fun source -> of_a (codec.read source))
  }

let option (codec : 'a t) : 'a option t =
  let of_list (items : 'a list) : 'a option =
    match items with
    | [] -> None
    | [item] -> Some item
    | _ -> raise (Malformed "an optional value occurs more than once")
  in
  convert Option.to_list of_list (list codec)

let map (codec : 'a t) : 'a StringMap.t t =
  convert StringMap.to_list StringMap.of_list (list (pair string codec))

let max_runs_length = Config.max_layer_size * Config.max_layer_size
(** The length of the largest array we're willing to read. Without a limit, a few corrupt bytes
    could ask us to allocate more memory than there is. *)

let runs (codec : 'a t) : 'a array t =
  let to_runs (items : 'a array) : (int * 'a) list =
    let add_item (item : 'a) (runs : (int * 'a) list) : (int * 'a) list =
      match runs with
      | (count, item') :: rest when item = item' ->
        (count + 1, item') :: rest
      | _ ->
        (1, item) :: runs
    in
    Array.fold_right add_item items []
  in
  let of_runs (runs : (int * 'a) list) : 'a array =
    let add_length (length : int) ((count, _) : int * 'a) : int =
      if count <= 0 || count > max_runs_length - length then raise (Malformed "a run has an impossible length");
      length + count
    in
    ignore (List.fold_left add_length 0 runs);
    Array.concat (List.map (fun (count, item) -> Array.make count item) runs)
  in
  convert to_runs of_runs (list (pair int codec))
