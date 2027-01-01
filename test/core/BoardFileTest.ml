open Common
open Property

let encode_legacy (bp : Blueprint.t) : string =
  (** Encodes [bp] the way that the original version of Hyperzeux did *)
  let buffer = Buffer.create 1000 in
  let int (n : int) : unit = Buffer.add_int32_be buffer (Int32.of_int n) in
  let string (s : string) : unit = int (String.length s); Buffer.add_string buffer s in
  let color (c : Color.t) : unit = List.iter int [ Color.r c ; Color.g c ; Color.b c ; Color.a c ] in
  let map : 'a. 'a StringMap.t -> (string -> 'a -> unit) -> unit = fun m f ->
    int (StringMap.cardinal m);
    StringMap.iter f m
  in
  map (Blueprint.layers bp) (fun name tiles ->
    string name;
    int (TileGrid.width tiles);
    int (TileGrid.height tiles);
    for x = 0 to TileGrid.width tiles - 1 do
      for y = 0 to TileGrid.height tiles - 1 do
        let tile = TileGrid.get tiles { x ; y } in
        string tile.object_name;
        color tile.color
      done
    done
  );
  map (Blueprint.agents bp) (fun name agent ->
    string agent.agent_class;
    string name;
    int agent.position.cell.x;
    int agent.position.cell.y;
    string agent.position.layer;
    string name;
    color agent.color
  );
  map (Blueprint.ambient_agents bp) (fun name agent -> string agent.agent_class; string name);
  map (Blueprint.waypoints bp) (fun name waypoint ->
    string name;
    string waypoint.position.layer;
    int waypoint.position.cell.x;
    int waypoint.position.cell.y;
    string waypoint.description
  );
  map (Blueprint.regions bp) (fun name region ->
    string name;
    string region.description;
    map region.components (fun name c -> string name; string c.layer; List.iter int [ c.top ; c.left ; c.bottom ; c.right ])
  );
  map (Blueprint.paths bp) (fun name path ->
    string name;
    string path.description;
    int (List.length path.nodes);
    List.iter (fun (cell : Cell.t) -> int cell.x; int cell.y) path.nodes
  );
  Buffer.contents buffer

let without_speeds (bp : Blueprint.t) : Blueprint.t =
  (** The old format didn't store the speed of each agent *)
  StringMap.iter (fun _ (agent : Blueprint.agent) -> Blueprint.add_agent bp { agent with speed = None }) (Blueprint.agents bp);
  bp

let decode (data : string) : Blueprint.t =
  match BoardFile.decode data with
  | Ok bp -> bp
  | Error reason -> Alcotest.fail reason

let corrupt (data : string) : string generator =
  (** Either cuts [data] off early or changes a few of its bytes *)
  fun rng ->
    let bytes = Bytes.of_string data in
    if bool rng then Bytes.sub_string bytes 0 (int 0 (Bytes.length bytes - 1) rng)
    else begin
      for _ = 1 to int 1 5 rng do
        Bytes.set bytes (int 0 (Bytes.length bytes - 1) rng) (Char.chr (int 0 255 rng))
      done;
      Bytes.to_string bytes
    end

let cases : unit Alcotest.test_case list = [
  holds "decode (encode bp) has the same contents as bp" BlueprintTest.blueprint (fun bp ->
    check_true "same" (BlueprintTest.contents (decode (BoardFile.encode bp)) = BlueprintTest.contents bp)
  ) ;

  holds "old board files are understood" BlueprintTest.blueprint (fun bp ->
    let bp = without_speeds bp in
    check_true "same" (BlueprintTest.contents (decode (encode_legacy bp)) = BlueprintTest.contents bp)
  ) ;

  holds "damaged files never raise an exception" ~count:3000
    (fun rng ->
      let bp = BlueprintTest.blueprint rng in
      corrupt (if bool rng then BoardFile.encode bp else encode_legacy bp) rng)
    (fun data ->
      match BoardFile.decode data with
      | Ok bp -> BlueprintTest.check_consistent bp
      | Error _ -> ()
    ) ;

  example "files from the future are rejected" (fun () ->
    check_true "error" (Result.is_error (BoardFile.decode "HZXB\255"))
  ) ;

  example "a large, mostly empty board is small" (fun () ->
    let bp = Blueprint.create () in
    let tiles = TileGrid.create ~width:1000 ~height:1000 { object_name = "empty" ; color = Color.white } in
    LineStyle.draw (LineStyle.create "line" ~piece_name:Fun.id) tiles { x = 5 ; y = 5 } Color.red;
    Blueprint.add_layer bp "main" tiles;
    check_true "under 100 bytes" (String.length (BoardFile.encode bp) < 100);
    check_true "25 MB in the old format" (String.length (encode_legacy bp) > 24_000_000)
  ) ;

  example "saving and loading" (fun () ->
    let filename = Filename.temp_file "hyperzeux" ".board" in
    Fun.protect ~finally:(fun () -> Sys.remove filename) (fun () ->
      let bp = Sandbox.blueprint [ ('A', "villager") ] [ "#A." ] in
      check_true "saved" (BoardFile.save bp filename = Ok ());
      check_true "same" (BlueprintTest.contents (Result.get_ok (BoardFile.load filename)) = BlueprintTest.contents bp)
    );
    check_true "missing files are reported" (Result.is_error (BoardFile.load filename));
    check_true "unwritable files are reported" (Result.is_error (BoardFile.save (Blueprint.create ()) "/nonexistent/board"))
  )
]
