let add_to (bp : Blueprint.t) : unit =
  (** Adds everything that this module needs to a board *)
  Blueprint.add_layer bp layer
    (TileGrid.create ~width ~height:1 { object_name = "empty" ; color = Color.white });
  Blueprint.add_region bp text_region {
    description = "Where the player's progress is displayed" ;
    components = Common.StringMap.singleton "0"
      ({ layer ; left = 0 ; top = 0 ; right = width - 1 ; bottom = 0 } : Region.component)
  }
