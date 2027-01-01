open Property

let numbers : int Channel.t = Channel.create "numbers"

let letters : (int * int) list generator =
  (** Senders along with what they send. The contents are distinct. *)
  fun rng -> List.mapi (fun i sender -> (sender, i)) (list 20 (int 0 4) rng)

let read (post : PostOffice.t) : int list =
  List.map (fun (PostOffice.Letter (channel, msg)) : int ->
    match Channel.same channel numbers with
    | Some Type.Equal -> msg
    | None -> Alcotest.fail "wrong channel"
  ) (PostOffice.arrivals post)

let send_all (post : PostOffice.t) (letters : (int * int) list) : unit =
  List.iter (fun (sender, msg) -> PostOffice.send post ~sender numbers msg) letters

let cases : unit Alcotest.test_case list = [
  holds "letters take exactly one tick to arrive, and last for one tick" (pair letters letters) (fun (first, second) ->
    let post = PostOffice.create (Random.State.make [| 1 |]) in
    let check (expected : (int * int) list) : unit =
      Alcotest.(check (list int)) "arrivals" (List.map snd expected) (List.sort compare (read post))
    in
    send_all post first;
    check [];
    PostOffice.next_tick post;
    check first;
    send_all post second;
    check first;
    PostOffice.next_tick post;
    check second;
    PostOffice.next_tick post;
    check []
  ) ;

  holds "each sender's letters stay in order" letters (fun letters ->
    let post = PostOffice.create (Random.State.make [| 1 |]) in
    send_all post letters;
    PostOffice.next_tick post;
    let arrivals = read post in
    for sender = 0 to 4 do
      let sent = List.filter_map (fun (s, msg) -> if s = sender then Some msg else None) letters in
      Alcotest.(check (list int)) "in order" sent (List.filter (fun msg -> List.mem msg sent) arrivals)
    done
  ) ;

  example "nobody's letters are favored" (fun () ->
    let post = PostOffice.create (Random.State.make [| 1 |]) in
    send_all post [ (1, 1) ; (2, 2) ];
    PostOffice.next_tick post;
    let first = List.init 1000 (fun _ -> List.hd (read post)) in
    let wins = List.length (List.filter (Int.equal 1) first) in
    check_true "about half the time" (400 < wins && wins < 600)
  ) ;

  example "replies arrive on the next tick, and only once" (fun () ->
    let post = PostOffice.create (Random.State.make [| 1 |]) in
    let reply = Reply.create () in
    PostOffice.fulfil post reply "first";
    PostOffice.fulfil post reply "second";
    Alcotest.(check (option string)) "not yet" None (Reply.peek reply);
    PostOffice.next_tick post;
    Alcotest.(check (option string)) "arrived" (Some "first") (Reply.peek reply);
    PostOffice.fulfil post reply "third";
    PostOffice.next_tick post;
    Alcotest.(check (option string)) "unchanged" (Some "first") (Reply.peek reply)
  ) ;

  example "channels with the same name are still different" (fun () ->
    let impostor : int Channel.t = Channel.create "numbers" in
    check_true "different" (Option.is_none (Channel.same impostor numbers));
    check_true "same" (Option.is_some (Channel.same numbers numbers))
  )
]
