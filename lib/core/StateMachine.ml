module type KIND = sig
  type context
  type event
  type view
  val blank : view
end

module type S = sig
  type context
  type event
  type view
  type t
  type handler
  val on : 'msg Channel.t -> (context -> 'msg -> t option) -> handler

  type 's blueprint = {
    name : string ;
    script : context -> 's -> unit ;
    handlers : 's -> handler list ;
    on_event : context -> 's -> event -> t option ;
    on_key_pressed : context -> 's -> Key.t -> t option ;
    on_key_released : context -> 's -> Key.t -> t option ;
    assert_invariants : context -> 's -> unit ;
    view : context -> 's -> view ;
  }

  val empty : string -> 's blueprint
  val create : 's blueprint -> 's -> t
  val name : t -> string
  val set_state : t -> 'a

  module Runner : sig
    type state := t
    type t
    val create : context -> state -> t
    val state_name : t -> string
    val subscribes_to : t -> 'msg Channel.t -> bool
    val receive : t -> event list -> PostOffice.letter list -> Key.event list -> unit
    val resume : t -> Action.result -> Action.t option
    val view : t -> view
    val stop : t -> unit
  end
end

module Make (Kind : KIND) = struct
  type context = Kind.context
  type event = Kind.event
  type view = Kind.view

  type t =
    | State : 's blueprint * 's -> t

  and handler =
    | Handler : 'msg Channel.t * (context -> 'msg -> t option) -> handler

  and 's blueprint = {
    name : string ;
    script : context -> 's -> unit ;
    handlers : 's -> handler list ;
    on_event : context -> 's -> event -> t option ;
    on_key_pressed : context -> 's -> Key.t -> t option ;
    on_key_released : context -> 's -> Key.t -> t option ;
    assert_invariants : context -> 's -> unit ;
    view : context -> 's -> view ;
  }

  let on (channel : 'msg Channel.t) (f : context -> 'msg -> t option) : handler =
    Handler (channel, f)

  let empty (name : string) : 's blueprint =
    {
      name ;
      script = (fun _ _ -> ()) ;
      handlers = (fun _ -> []) ;
      on_event = (fun _ _ _ -> None) ;
      on_key_pressed = (fun _ _ _ -> None) ;
      on_key_released = (fun _ _ _ -> None) ;
      assert_invariants = (fun _ _ -> ()) ;
      view = (fun _ _ -> Kind.blank) ;
    }

  let create (blueprint : 's blueprint) (data : 's) : t =
    State (blueprint, data)

  let name (State (blueprint, _) : t) : string =
    blueprint.name

  exception Set_state of t

  let set_state (state : t) : 'a =
    raise (Set_state state)

  module Runner = struct
    type state = t

    type t = {
      context : context ;

      mutable state : state ;

      mutable script : state option Script.t option ;
      (** The current state's script, which produces the state to change to, if any. None once it is over. *)
    }

    let start_script (context : context) (State (blueprint, data) : state) : state option Script.t =
      Script.create (fun () ->
        try blueprint.script context data; None with
        | Set_state next ->
          Some next
      )

    let create (context : context) (state : state) : t =
      { context ; state ; script = Some (start_script context state) }

    let state_name (runner : t) : string =
      name runner.state

    let stop (runner : t) : unit =
      let script = runner.script in
      runner.script <- None;
      Option.iter Script.cancel script

    let change_state (runner : t) (next : state option) : unit =
      Option.iter (fun state ->
        stop runner;
        runner.state <- state;
        runner.script <- Some (start_script runner.context state)
      ) next

    let handlers (runner : t) : handler list =
      let State (blueprint, data) = runner.state in
      blueprint.handlers data

    let subscribes_to (runner : t) (channel : 'msg Channel.t) : bool =
      List.exists (fun (Handler (c, _)) -> Option.is_some (Channel.same c channel)) (handlers runner)

    let read_letter (runner : t) (Letter (channel, msg) : PostOffice.letter) : unit =
      let react (Handler (c, f) : handler) : state option option =
        match Channel.same c channel with
        | Some Type.Equal ->
          Some (f runner.context msg)
        | None ->
          None
      in
      Option.iter (change_state runner) (List.find_map react (handlers runner))

    let check_invariants (runner : t) : unit =
      let State (blueprint, data) = runner.state in
      blueprint.assert_invariants runner.context data

    let receive (runner : t)
                (events : event list)
                (letters : PostOffice.letter list)
                (keys : Key.event list) : unit =
      let react_to_event (event : event) : unit =
        let State (blueprint, data) = runner.state in
        change_state runner (blueprint.on_event runner.context data event)
      in
      let react_to_key (key : Key.event) : unit =
        let State (blueprint, data) = runner.state in
        let next =
          match key with
          | Pressed key -> blueprint.on_key_pressed runner.context data key
          | Released key -> blueprint.on_key_released runner.context data key
        in
        change_state runner next
      in
      List.iter react_to_event events;
      List.iter (read_letter runner) letters;
      List.iter react_to_key keys;
      check_invariants runner

    let resume (runner : t) (result : Action.result) : Action.t option =
      match runner.script with
      | None ->
        None
      | Some script ->
        begin match Script.resume script result with
        | Submitted action ->
          Some action
        | Finished next ->
          runner.script <- None;
          change_state runner next;
          None
        end

    let view (runner : t) : view =
      let State (blueprint, data) = runner.state in
      blueprint.view runner.context data
  end
end
