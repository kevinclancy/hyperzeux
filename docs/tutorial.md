# Tutorial

We're going to make a village containing a talkative villager and a sleepy guard. The finished code is in
[`examples/village/main.ml`](../examples/village/main.ml). To see it run, use `dune exec examples/village/main.exe`.

## 1. An empty world

Create a project with this `dune` file:

```lisp
(executable
 (name main)
 (libraries hyperzeux))
```

and this `main.ml`:

```ocaml
open Hyperzeux

let village : Bundle.t =
  Bundle.empty "village"

let () =
  let board = "village.board" in
  if not (Sys.file_exists board) then
    Result.get_ok (BoardFile.save (GlobalBundle.starter_board ()) board);
  App.edit ~board [ global_bundle ; village ]
```

A *bundle* is a collection of content. `global_bundle` provides the player, the cameras, and some scenery. Ours is empty for now.

A *board* is a level. Boards are stored in files and edited using the editor. The starter board contains the player, along with a
second layer named `speech_box`, which is displayed on top of the world whenever somebody speaks.

Run the program. Press **Ctrl-P** to play and walk around using the arrow keys, and then press **Escape** to return to the
editor. Try **Ctrl-6** to draw some walls with the mouse. **Alt-S** saves, and **F1** lists all of the controls.

## 2. Somebody to talk to

```ocaml
let villager : Agent.agent_class =
  BumpBot.create "villager" (Still "village/villager.png") Color.yellow (fun context _ ->
    Speech.say_as context [ "Hello, stranger!" ; "Please don't wake the guard." ];
    Speech.close context.board
  )

let village : Bundle.t =
  { (Bundle.empty "village") with agent_classes = [ villager ] }
```

`BumpBot.create` makes a class of agents that run a script whenever somebody bumps into them. Here, the script displays two lines
of text, waits until the user presses space, and closes the speech box.

The image goes in `images/village/villager.png`. It should be 8 pixels wide and 14 pixels tall, and it will be tinted by the
agent's color, so draw it in white. (Until you've drawn it, the villager will be a magenta rectangle.)

Restart the program, press **Ctrl-2** for agent mode, choose the villager using the `<` and `>` keys, and click on the board to
place one. Then play, and walk into them.

## 3. Writing a script

`Speech.say_as` takes many ticks to finish, since it waits for the user. Scripts can do this because they are *coroutines*: a
script runs until it calls something like `Script.wait`, and continues from there on a later tick. You can use loops,
recursion, and helper functions as in any other code. For example, this paces back and forth forever:

```ocaml
while true do
  List.iter (Walking.walk me) [ East ; East ; West ; West ]
done
```

Just make sure that every loop eventually waits or walks. A loop that does neither freezes the game.

## 4. An agent with states

The guard is asleep until an alarm sounds. At each moment, an agent is in one *state*, which determines the script it runs
and the things it responds to. States are described by *blueprints*. `State.empty` is a blueprint that does nothing, so we only
need to mention the parts that matter:

```ocaml
let alarm : unit Channel.t = Channel.create "alarm"

let rec sleeping : unit Agent.State.blueprint = {
  (Agent.State.empty "Sleeping") with
    handlers = (fun () -> [
      Agent.State.on alarm (fun _ () -> Some (Agent.State.create marching ()))
    ])
}

and marching : unit Agent.State.blueprint = {
  (Agent.State.empty "Marching") with
    script = (fun { me ; _ } () ->
      Puppet.set_color me Color.red;
      for _ = 1 to 3 do
        List.iter (Walking.walk me) [ East ; East ; West ; West ]
      done;
      Puppet.set_color me Color.white;
      Agent.State.set_state (Agent.State.create sleeping ())
    )
}

let guard : Agent.agent_class = {
  name = "guard" ;
  sprite = Still "village/villager.png" ;
  color = Color.white ;
  speed = 0.5 ;
  initial_state = (fun () -> Agent.State.create sleeping ())
}
```

- A *channel* carries messages between agents. While the guard is asleep, it listens to `alarm`.
- Event handlers return the state to change to, or `None` to stay in the current one. Scripts use `set_state` instead.
- `me` is the guard's own *puppet*, which is its body on the board.
- The `()`s are the state's private data, which neither of these states needs. A state that had to remember a number
  would have type `int Agent.State.blueprint`.

## 5. Sounding the alarm

A *region* is a named area of the board. A region agent watches what happens inside of the region that shares its name:

```ocaml
let garden : RegionAgent.region_agent_class =
  Trigger.create "garden" ~repeat:true (fun board _ ->
    board.send alarm ()
  )

let village : Bundle.t = {
  (Bundle.empty "village") with
    agent_classes = [ villager ; guard ] ;
    region_agent_classes = [ garden ]
}
```

In the editor, place a guard, press **Ctrl-3**, and create a region named `garden`. With the region selected, press *New
component* and click two opposite corners of a rectangle. Now play, and walk into the garden.

## Where to go from here

- Read [How a tick works](ticks.md).
- See how [`demo/Hotspot.ml`](../demo/Hotspot.ml) *acquires* an agent and a camera in order to direct a cutscene.
- When your game is finished, replace `App.edit` with `App.play ~board`.
