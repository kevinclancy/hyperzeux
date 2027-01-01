let static_objects : StaticObject.t list = [
  StaticObject.create "tree" "book/tree.png" ~traversable:false ;
  StaticObject.create "water" "book/water.png" ~traversable:false ;
  StaticObject.create "sign" "book/sign.png" ~traversable:false
]

let bundle : Bundle.t =
  { (Bundle.empty "meadow") with static_objects }
