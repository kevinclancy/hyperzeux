module type STATE = sig
  include StateMachine.S
  val board : context -> BoardInterface.t
end

module Make (State : STATE) = struct
  type 'data command =
    | Perform of (State.context -> 'data -> unit) * unit Reply.t
    (** [Perform (script, finished)] tells the agent to run [script] and then fulfil [finished] *)
    | Release
    (** Tells the agent to go back to what it was doing *)

  type 'data lease = 'data command Channel.t
  (* Refinement: created for one particular acquisition, and known only to the two agents involved.
     That's what makes the lease exclusive. *)

  type 'data request = {
    lease : 'data lease ;
    (** The channel that commands will be sent on if the request is granted *)

    granted : unit Reply.t ;
    (** Fulfilled once the agent has been acquired *)
  }

  type 'data channel = 'data request Channel.t

  type 'data acquired = {
    data : 'data ;
    lease : 'data lease ;

    commands : ((State.context -> 'data -> unit) * unit Reply.t) Queue.t ;
    (** The commands that the agent hasn't started yet *)
  }

  let create (name : string) : 'data channel =
    Channel.create name

  let handler ?(view : (State.context -> 'data -> State.view) option)
              ~(return_state : 'data -> State.t)
              (channel : 'data channel)
              (data : 'data) : State.handler =
    let acquired : 'data acquired State.blueprint =
      let blank = State.empty "Acquired" in
      {
        blank with
          script = (fun context { data ; commands ; _ } ->
            while true do
              Script.wait_until (fun () -> not (Queue.is_empty commands));
              let script, finished = Queue.pop commands in
              script context data;
              (State.board context).fulfil finished ()
            done
          ) ;

          handlers = (fun { data ; lease ; commands } -> [
            State.on lease (fun _ command ->
              match command with
              | Perform (script, finished) ->
                Queue.push (script, finished) commands;
                None
              | Release ->
                Some (return_state data)
            )
          ]) ;

          view = (fun context acquired ->
            match view with
            | Some view -> view context acquired.data
            | None -> blank.view context acquired
          )
      }
    in
    State.on channel (fun context { lease ; granted } ->
      (State.board context).fulfil granted ();
      Some (State.create acquired { data ; lease ; commands = Queue.create () })
    )

  let release (board : BoardInterface.t) (lease : 'data lease) : unit =
    board.send lease Release

  let acquire (board : BoardInterface.t) (channel : 'data channel) : 'data lease =
    let lease = Channel.create (Channel.name channel ^ " (acquired)") in
    let granted = Reply.create () in
    (* The agent only hears us while it is available, so we keep asking until it is *)
    let rec ask () : unit =
      if Option.is_none (Reply.peek granted) then begin
        board.send channel { lease ; granted };
        Script.wait 1;
        ask ()
      end
    in
    try ask (); lease with
    | e ->
      (* Our last request might be granted even though we're no longer around to find out *)
      release board lease;
      raise e

  let with_acquired (board : BoardInterface.t) (channel : 'data channel) (f : 'data lease -> 'a) : 'a =
    let lease = acquire board channel in
    Fun.protect ~finally:(fun () -> release board lease) (fun () -> f lease)

  let send_command (board : BoardInterface.t)
                   (lease : 'data lease)
                   (script : State.context -> 'data -> unit) : unit Reply.t =
    let finished = Reply.create () in
    board.send lease (Perform (script, finished));
    finished

  let perform_command (board : BoardInterface.t)
                      (lease : 'data lease)
                      (script : State.context -> 'data -> unit) : unit =
    Script.await (send_command board lease script)
end
