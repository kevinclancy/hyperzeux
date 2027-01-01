(** Tests the parts of the editor that respond to input. None of this requires a window. *)

open Common
open Property

let create_session () : Session.t =
  let catalog = Catalog.of_bundles [ Hyperzeux.global_bundle ] in
  let session = Session.create (Assets.create []) catalog in
  let tiles = TileGrid.create ~width:10 ~height:5 { object_name = "empty" ; color = Color.white } in
  let blueprint = Blueprint.create () in
  Blueprint.add_layer blueprint "main" tiles;
  Session.set_blueprint session "" blueprint;
  session

let idle : Mode.pointer =
  { hovered = None ; stroke = [] }

let hover (x : int) (y : int) : Mode.pointer =
  { hovered = Some { x ; y } ; stroke = [] }

let press (key : Raylib.Key.t) : Input.t =
  { Input.nothing with pressed = (fun k -> k = key) }

let click : Input.t =
  { Input.nothing with left_pressed = true ; left_down = true }

let typing (text : string) : Input.t =
  { Input.nothing with typed = text }

let object_name (session : Session.t) (x : int) (y : int) : string =
  (TileGrid.get (Session.tiles session) { x ; y }).object_name

let text_mode : unit Alcotest.test_case list =
  let letter = AsciiFont.object_for_char in
  let row (session : Session.t) (y : int) (length : int) : string list = List.init length (fun x -> object_name session x y) in
  [
    example "writing, erasing, and starting new lines" (fun () ->
      let session = create_session () in
      let mode = TextMode.create session in
      let update (input : Input.t) (pointer : Mode.pointer) : unit = TextMode.update mode session input pointer in
      update (typing "x") (hover 1 1);
      Alcotest.(check string) "typing does nothing until a cell is chosen" "empty" (object_name session 1 1);
      update click (hover 1 1);
      update (typing "h0") idle;
      update (typing "i") idle;
      update (press Backspace) idle;
      update (press Enter) idle;
      update (typing "!") idle;
      Alcotest.(check (list string)) "first line" [ "empty" ; letter 'h' ; letter '0' ; "empty" ] (row session 1 4);
      Alcotest.(check (list string)) "second line" [ "empty" ; letter '!' ; "empty" ] (row session 2 3);
      update (press Escape) idle;
      update (typing "x") idle;
      Alcotest.(check string) "finished" "empty" (object_name session 2 2)
    ) ;

    example "writing off the edge of the layer is harmless" (fun () ->
      let session = create_session () in
      let mode = TextMode.create session in
      TextMode.update mode session click (hover 8 4);
      TextMode.update mode session (typing "abcdef") idle;
      TextMode.update mode session (press Enter) idle;
      Alcotest.(check string) "the last column" (letter 'b') (object_name session 9 4)
    )
  ]

let text_field : unit Alcotest.test_case list =
  let wrap (width : int) : string -> string list =
    TextField.wrap ~fits:(fun line -> String.length line <= width)
  in
  let check (name : string) (expected : string list) (actual : string list) : unit =
    Alcotest.(check (list string)) name expected actual
  in
  [
    example "long lines are wrapped between words" (fun () ->
      check "empty" [ "" ] (wrap 10 "");
      check "short" [ "a quiet" ] (wrap 10 "a quiet");
      check "exact" [ "the player" ] (wrap 10 "the player");
      check "long" [ "the player" ; "sleeps" ; "here" ] (wrap 10 "the player sleeps here");
      check "a space at the end of a full line" [ "the player" ; "" ] (wrap 10 "the player ")
    ) ;

    example "words that are too long are split" (fun () ->
      check "one word" [ "abcd" ; "efgh" ; "ij" ] (wrap 4 "abcdefghij");
      check "after a short word" [ "a" ; "bcde" ; "fg" ] (wrap 4 "a bcdefg");
      check "nothing fits" [ "a" ; "b" ] (wrap 0 "ab")
    ) ;

    example "wrapping loses nothing except for spaces" (fun () ->
      let rng = Random.State.make [| 1 |] in
      let without_spaces (text : string) : string = String.concat "" (String.split_on_char ' ' text) in
      for _ = 1 to 1000 do
        let text = String.init (Random.State.int rng 60) (fun _ -> if Random.State.int rng 4 = 0 then ' ' else 'x') in
        let width = 1 + Random.State.int rng 12 in
        let lines = wrap width text in
        check_true "every line fits" (List.for_all (fun line -> String.length line <= width) lines);
        Alcotest.(check string) "same letters" (without_spaces text) (without_spaces (String.concat "" lines))
      done
    )
  ]

let object_mode : unit Alcotest.test_case list = [
  example "painting and filling" (fun () ->
    let session = create_session () in
    let mode = ObjectMode.create session in
    let stroke = Stroke.between { x = 4 ; y = 0 } { x = 4 ; y = 4 } in
    ObjectMode.update mode session click { hovered = None ; stroke };
    Alcotest.(check string) "painted" "wall" (object_name session 4 2);
    ObjectMode.select mode (Option.get (Catalog.StaticObjects.find_opt session.catalog.static_objects "plant_1"));
    ObjectMode.update mode session (press F) (hover 0 0);
    Alcotest.(check string) "filled" "plant_1" (object_name session 3 4);
    Alcotest.(check string) "stopped at the wall" "empty" (object_name session 5 0)
  ) ;

  example "the keys for previous and next are opposites" (fun () ->
    let session = create_session () in
    let mode = ObjectMode.create session in
    let painted () : string =
      ObjectMode.update mode session click { hovered = None ; stroke = [ { x = 0 ; y = 0 } ] };
      object_name session 0 0
    in
    let original = painted () in
    ObjectMode.update mode session (press Period) idle;
    check_true "different" (painted () <> original);
    ObjectMode.update mode session (press Comma) idle;
    Alcotest.(check string) "back to the original" original (painted ())
  )
]

let other_modes : unit Alcotest.test_case list = [
  example "agents can't be placed in walls or on top of each other, and can be removed" (fun () ->
    let session = create_session () in
    let mode = AgentMode.create session in
    let add_agent (x : int) (y : int) : bool =
      (** Clicks on a cell. Returns whether the editor asked for a name. *)
      session.dialog <- None;
      AgentMode.update mode session click (hover x y);
      Option.is_some session.dialog
    in
    check_true "an empty cell" (add_agent 2 2);
    TileGrid.set (Session.tiles session) { x = 1 ; y = 1 } { object_name = "wall" ; color = Color.white };
    check_true "a wall" (not (add_agent 1 1));
    Blueprint.add_agent session.blueprint {
      name = "bob" ; agent_class = "player" ; color = Color.white ; position = Session.position session { x = 2 ; y = 2 } ; speed = None
    };
    check_true "an occupied cell" (not (add_agent 2 2));
    AgentMode.update mode session (press Delete) (hover 2 2);
    check_true "removed" (StringMap.is_empty (Blueprint.agents session.blueprint))
  ) ;

  example "a component can be drawn starting from any corner" (fun () ->
    let session = create_session () in
    let mode = RegionMode.create session in
    Blueprint.add_region session.blueprint "vault" Region.empty;
    RegionMode.add_component mode "vault" Region.empty;
    RegionMode.update mode session click (hover 5 3);
    RegionMode.update mode session click (hover 2 4);
    let region = StringMap.find "vault" (Blueprint.regions session.blueprint) in
    check_true "normalized" (StringMap.to_list region.components = [
      ("0", ({ layer = "main" ; left = 2 ; top = 3 ; right = 5 ; bottom = 4 } : Region.component))
    ])
  ) ;

  example "path nodes are added at the end, or after the selected node" (fun () ->
    let session = create_session () in
    let mode = PathMode.create session in
    Blueprint.add_path session.blueprint "tour" Path.empty;
    mode.selected_path <- Some "tour";
    List.iter (fun x -> PathMode.update mode session click (hover x 0)) [ 1 ; 2 ; 3 ];
    mode.selected_node <- Some 0;
    List.iter (fun x -> PathMode.update mode session click (hover x 0)) [ 7 ; 8 ];
    let path = StringMap.find "tour" (Blueprint.paths session.blueprint) in
    Alcotest.(check (list int)) "nodes" [ 1 ; 7 ; 8 ; 2 ; 3 ] (List.map (fun (cell : Cell.t) -> cell.x) path.nodes)
  ) ;

  example "unsaved changes are noticed" (fun () ->
    let session = create_session () in
    check_true "initially unmodified" (not (Session.is_modified session));
    TileGrid.set (Session.tiles session) { x = 0 ; y = 0 } { object_name = "wall" ; color = Color.white };
    check_true "modified" (Session.is_modified session)
  ) ;

  example "every image in the global bundle is built in" (fun () ->
    let images = List.map fst Hyperzeux_assets.Embedded.files in
    let check (name : string) : unit = check_true name (List.mem name images) in
    List.iter (fun (o : StaticObject.t) -> check o.texture_name; check o.editor_texture_name) Hyperzeux.GlobalBundle.static_objects;
    List.iter (fun d -> check (Sprite.texture_name Hyperzeux.Player.agent_class.sprite d)) Direction.all;
    check AsciiFont.standard.image
  )
]

let () =
  Alcotest.run "hyperzeux.runtime" [
    ("TextMode", text_mode) ;
    ("TextField", text_field) ;
    ("ObjectMode", object_mode) ;
    ("other modes", other_modes)
  ]
