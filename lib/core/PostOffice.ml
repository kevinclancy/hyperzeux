module Reply = struct
  type 'a t = {
    mutable answer : 'a option
  }

  let create () : 'a t =
    { answer = None }

  let peek (reply : 'a t) : 'a option =
    reply.answer
end

type letter =
  | Letter : 'msg Channel.t * 'msg -> letter

type t = {
  rng : Random.State.t ;

  mutable outgoing : (int * letter) list ;
  (** Each letter sent during this tick paired with its sender, most recent first *)

  mutable delivered : (int * letter) list ;
  (** Each letter sent during the previous tick paired with its sender, in order *)

  mutable answers : (unit -> unit) list ;
  (** Functions which write each answer given during this tick, most recent first *)
}

let create (rng : Random.State.t) : t =
  { rng ; outgoing = [] ; delivered = [] ; answers = [] }

let send (post : t) ~(sender : int) (channel : 'msg Channel.t) (msg : 'msg) : unit =
  post.outgoing <- (sender, Letter (channel, msg)) :: post.outgoing

let fulfil (post : t) (reply : 'a Reply.t) (answer : 'a) : unit =
  let write () : unit =
    if Option.is_none reply.answer then reply.answer <- Some answer
  in
  post.answers <- write :: post.answers

let next_tick (post : t) : unit =
  let answers = List.rev post.answers in
  post.answers <- [];
  List.iter (fun write -> write ()) answers;
  post.delivered <- List.rev post.outgoing;
  post.outgoing <- []

let arrivals (post : t) : letter list =
  match post.delivered with
  | [] | [_] ->
    List.map snd post.delivered
  | letters ->
    (* Give each sender a queue of its letters, shuffle the senders, and then
       have each occurrence of a sender contribute that sender's next letter *)
    let pending : (int, letter Queue.t) Hashtbl.t = Hashtbl.create 8 in
    let add ((sender, letter) : int * letter) : unit =
      match Hashtbl.find_opt pending sender with
      | Some queue ->
        Queue.add letter queue
      | None ->
        Hashtbl.add pending sender (Queue.of_seq (Seq.return letter))
    in
    List.iter add letters;
    let senders = Array.of_list (List.map fst letters) in
    for i = Array.length senders - 1 downto 1 do
      let j = Random.State.int post.rng (i + 1) in
      let sender = senders.(i) in
      senders.(i) <- senders.(j);
      senders.(j) <- sender
    done;
    List.map (fun sender -> Queue.pop (Hashtbl.find pending sender)) (Array.to_list senders)
