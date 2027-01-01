type 'msg t = {
  name : string ;

  id : 'msg Type.Id.t ;
  (** Distinguishes this channel from all others, and witnesses the type of its messages *)

  expected_subscribers : int option ;
}

let create ?(expected_subscribers : int option) (name : string) : 'msg t =
  { name ; id = Type.Id.make () ; expected_subscribers }

let name (channel : 'msg t) : string =
  channel.name

let expected_subscribers (channel : 'msg t) : int option =
  channel.expected_subscribers

let same (a : 'a t) (b : 'b t) : ('a, 'b) Type.eq option =
  Type.Id.provably_equal a.id b.id
