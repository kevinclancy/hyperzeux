(** Checks that laws hold by trying them on lots of random values *)

type 'a generator = Random.State.t -> 'a
(** Produces random values of type ['a] *)

let int (lo : int) (hi : int) : int generator =
  (** A number between [lo] and [hi], inclusive *)
  fun rng -> lo + Random.State.int rng (hi - lo + 1)

let bool : bool generator = Random.State.bool

let one_of (choices : 'a list) : 'a generator =
  fun rng -> List.nth choices (Random.State.int rng (List.length choices))

let list ?(min : int = 0) (max : int) (gen : 'a generator) : 'a list generator =
  (** A list with between [min] and [max] elements, inclusive *)
  fun rng -> List.init (int min max rng) (fun _ -> gen rng)

let pair (a : 'a generator) (b : 'b generator) : ('a * 'b) generator =
  fun rng -> let x = a rng in (x, b rng)

let string : string generator =
  (** A string of arbitrary bytes *)
  fun rng -> String.init (int 0 12 rng) (fun _ -> Char.chr (int 0 255 rng))

let color : Color.t generator =
  fun rng ->
    let channel () : int = int 0 255 rng in
    let r = channel () in
    let g = channel () in
    let b = channel () in
    Color.create r g b (channel ())

let holds ?(count : int = 200) (law : string) (gen : 'a generator) (check : 'a -> unit) : unit Alcotest.test_case =
  (** [holds ?count law gen check] is a test case which runs [check] on [count] random values. [law] describes what is being
      checked. The same values are used every time, so failures are reproducible. *)
  Alcotest.test_case law `Quick (fun () ->
    for seed = 1 to count do
      let value = gen (Random.State.make [| seed |]) in
      try check value with
      | e ->
        Printf.printf "violated by the value generated using seed %d\n" seed;
        raise e
    done
  )

let example (description : string) (check : unit -> unit) : unit Alcotest.test_case =
  (** A test case which checks a single example *)
  Alcotest.test_case description `Quick check

let check_true (description : string) (condition : bool) : unit =
  Alcotest.(check bool) description true condition
