type 'a t = {
  mutable heap : (int * 'a) array ;
  (** A binary min-heap occupying the first [size] slots: the children of slot i are slots 2i+1 and 2i+2,
      and no slot has a lower priority than its parent *)

  mutable size : int ;
}

let create () : 'a t =
  { heap = [||] ; size = 0 }

let is_empty (q : 'a t) : bool =
  q.size = 0

let priority (q : 'a t) (i : int) : int =
  fst q.heap.(i)

let swap (q : 'a t) (i : int) (j : int) : unit =
  let entry = q.heap.(i) in
  q.heap.(i) <- q.heap.(j);
  q.heap.(j) <- entry

let rec sift_up (q : 'a t) (i : int) : unit =
  let parent = (i - 1) / 2 in
  if i > 0 && priority q i < priority q parent then begin
    swap q i parent;
    sift_up q parent
  end

let rec sift_down (q : 'a t) (i : int) : unit =
  let lowest (i : int) (j : int) : int =
    if j < q.size && priority q j < priority q i then j else i
  in
  let least = lowest (lowest i (2 * i + 1)) (2 * i + 2) in
  if least <> i then begin
    swap q i least;
    sift_down q least
  end

let push (q : 'a t) (priority : int) (v : 'a) : unit =
  if q.size = Array.length q.heap then begin
    let heap = Array.make (max 16 (2 * q.size)) (priority, v) in
    Array.blit q.heap 0 heap 0 q.size;
    q.heap <- heap
  end;
  q.heap.(q.size) <- (priority, v);
  q.size <- q.size + 1;
  sift_up q (q.size - 1)

let pop (q : 'a t) : (int * 'a) option =
  if q.size = 0 then
    None
  else begin
    let top = q.heap.(0) in
    q.size <- q.size - 1;
    q.heap.(0) <- q.heap.(q.size);
    sift_down q 0;
    Some top
  end
