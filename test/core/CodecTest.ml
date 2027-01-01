open Common
open Property

let round_trip (codec : 'a Codec.t) (v : 'a) : unit =
  check_true "decode (encode v) = Ok v" (Codec.decode codec (Codec.encode codec v) = Ok v)

let any_int : int generator =
  (** Integers of all magnitudes, including the extremes *)
  fun rng ->
    let shift = int 0 62 rng in
    one_of [ Int64.to_int (Random.State.bits64 rng) asr shift ; max_int ; min_int ; 0 ; -1 ] rng

let any_float : float generator =
  fun rng -> one_of [ 0. ; -0. ; infinity ; Float.pi ; Random.State.float rng 1e9 ] rng

let codec : (int * string) option list Codec.t =
  Codec.(list (option (pair int string)))

let cases : unit Alcotest.test_case list = [
  holds "ints" ~count:2000 any_int (round_trip Codec.int) ;
  holds "floats" any_float (round_trip Codec.float) ;
  holds "strings" string (round_trip Codec.string) ;

  holds "combinations" (list 10 (pair any_int string)) (fun items ->
    round_trip codec (List.concat_map (fun item -> [ Some item ; None ]) items)
  ) ;

  holds "runs" (list 50 (int 0 2)) (fun items -> round_trip Codec.(runs int) (Array.of_list items)) ;

  holds "maps" (list 10 (pair string any_int)) (fun items ->
    let m = StringMap.of_list items in
    let decoded = Result.get_ok Codec.(decode (map int) (encode (map int) m)) in
    check_true "same bindings" (StringMap.equal Int.equal m decoded)
  ) ;

  holds "small ints take up one byte" (int (-64) 63) (fun n ->
    Alcotest.(check int) "length" 1 (String.length (Codec.encode Codec.int n))
  ) ;

  example "long runs take up hardly any space" (fun () ->
    check_true "short" (String.length Codec.(encode (runs int) (Array.make 1_000_000 0)) < 10)
  ) ;

  holds "garbage is rejected without raising an exception" ~count:5000 string (fun s ->
    ignore (Codec.decode codec s);
    ignore (Codec.decode Codec.(runs string) s);
    ignore (Codec.decode Codec.(map float) s)
  )
]
