open Property

let channels : (int * int * int * int) generator =
  fun rng -> (int 0 255 rng, int 0 255 rng, int 0 255 rng, int 0 255 rng)

let cases : unit Alcotest.test_case list = [
  holds "channels can be read back" channels (fun (r, g, b, a) ->
    let c = Color.create r g b a in
    check_true "same channels" ((Color.r c, Color.g c, Color.b c, Color.a c) = (r, g, b, a))
  ) ;

  holds "of_int (to_int c) = c" color (fun c ->
    check_true "same color" (Color.equal (Color.of_int (Color.to_int c)) c)
  ) ;

  example "channels are clamped" (fun () ->
    check_true "clamped" (Color.equal (Color.create (-5) 300 0 255) (Color.create 0 255 0 255))
  )
]
