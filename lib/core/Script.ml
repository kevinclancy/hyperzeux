exception Cancelled

type _ Effect.t += Submit : Action.t -> Action.result Effect.t

let submit (action : Action.t) : Action.result =
  Effect.perform (Submit action)

let wait (n : int) : unit =
  for _ = 1 to n do
    ignore (submit Wait)
  done

let wait_seconds (seconds : float) : unit =
  wait (Config.ticks_of_seconds seconds)

let wait_until (condition : unit -> bool) : unit =
  while not (condition ()) do
    wait 1
  done

let rec await (reply : 'a Reply.t) : 'a =
  match Reply.peek reply with
  | Some answer ->
    answer
  | None ->
    wait 1;
    await reply

type 'a progress =
  | Submitted of Action.t
  | Finished of 'a

type 'a status =
  | Ready of (unit -> 'a)
  (** Hasn't started yet *)
  | Suspended of (Action.result, 'a progress) Effect.Deep.continuation
  (** Waiting for the outcome of its last action *)
  | Over
  (** Has finished, failed, or been cancelled. Also used while the script is actually running. *)

type 'a t = {
  mutable status : 'a status
}

let create (f : unit -> 'a) : 'a t =
  { status = Ready f }

(* We use [Effect.Deep] functions rather than the [effect] pattern syntax, because the latter
   isn't available in OCaml 5.2. This is the only module that handles effects. *)
let start (script : 'a t) (f : unit -> 'a) : 'a progress =
  Effect.Deep.match_with f () {
    retc = (fun v -> Finished v) ;
    exnc = raise ;
    effc = (fun (type b) (eff : b Effect.t) ->
      match eff with
      | Submit action ->
        Some (fun (k : (b, 'a progress) Effect.Deep.continuation) ->
          script.status <- Suspended k;
          Submitted action
        )
      | _ ->
        None
    )
  }

let resume (script : 'a t) (result : Action.result) : 'a progress =
  let status = script.status in
  script.status <- Over;
  match status with
  | Ready f ->
    start script f
  | Suspended k ->
    Effect.Deep.continue k result
  | Over ->
    invalid_arg "Script.resume: the script is over"

let max_cancel_attempts = 1000
(** How many times we let a script respond to [Cancelled] by submitting another action *)

let cancel (script : 'a t) : unit =
  let rec attempt (n : int) : unit =
    match script.status with
    | Ready _ | Over ->
      script.status <- Over
    | Suspended k ->
      if n = 0 then
        failwith "a script can't be cancelled, because it catches Script.Cancelled and then carries on";
      script.status <- Over;
      begin
        try ignore (Effect.Deep.discontinue k Cancelled) with
        | Cancelled -> ()
      end;
      attempt (n - 1)
  in
  attempt max_cancel_attempts
