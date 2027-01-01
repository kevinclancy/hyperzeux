type t = {
  x : float array ;
  (** The x coordinate of each point *)

  a : float array ;
  b : float array ;
  c : float array ;
  d : float array ;
  (** Between points i and i+1, the value of the spline at [x.(i) +. dx] is
      [a.(i) +. b.(i) *. dx +. c.(i) *. dx^2 +. d.(i) *. dx^3] *)
}

let create (x : float array) (y : float array) : t =
  let n = Array.length x in
  if n < 2 then invalid_arg "CubicSpline.create: needs at least two points";
  if Array.length y <> n then invalid_arg "CubicSpline.create: x and y have different lengths";

  let h = Array.init (n - 1) (fun i -> x.(i + 1) -. x.(i)) in
  let slope = Array.init (n - 1) (fun i -> (y.(i + 1) -. y.(i)) /. h.(i)) in

  (* The c coefficients (half the second derivative at each point) are determined by a tridiagonal system, which we
     solve using the Thomas algorithm. At the endpoints, c is zero; that's what makes this spline "natural".
     After the forward sweep, c.(i) = rhs.(i) -. upper.(i) *. c.(i + 1). *)
  let c = Array.make n 0. in
  let upper = Array.make n 0. in
  let rhs = Array.make n 0. in
  for i = 1 to n - 2 do
    let m = 2. *. (h.(i - 1) +. h.(i)) -. h.(i - 1) *. upper.(i - 1) in
    upper.(i) <- h.(i) /. m;
    rhs.(i) <- (3. *. (slope.(i) -. slope.(i - 1)) -. h.(i - 1) *. rhs.(i - 1)) /. m
  done;
  for i = n - 2 downto 1 do
    c.(i) <- rhs.(i) -. upper.(i) *. c.(i + 1)
  done;

  {
    x ;
    a = y ;
    b = Array.init (n - 1) (fun i -> slope.(i) -. h.(i) *. (2. *. c.(i) +. c.(i + 1)) /. 3.) ;
    c ;
    d = Array.init (n - 1) (fun i -> (c.(i + 1) -. c.(i)) /. (3. *. h.(i))) ;
  }

let interval (spline : t) (x : float) : int =
  (** The index of the piece of the spline that determines its value at [x] *)
  let rec search (lo : int) (hi : int) : int =
    if hi - lo <= 1 then lo
    else
      let mid = (lo + hi) / 2 in
      if x < spline.x.(mid) then search lo mid else search mid hi
  in
  search 0 (Array.length spline.x - 1)

let eval (spline : t) (x : float) : float =
  let i = interval spline x in
  let dx = x -. spline.x.(i) in
  spline.a.(i) +. dx *. (spline.b.(i) +. dx *. (spline.c.(i) +. dx *. spline.d.(i)))
