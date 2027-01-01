# Hyperzeux

Hyperzeux is an OCaml library for making grid-based games in the spirit of [MegaZeux](https://www.digitalmzx.com/).
You write agents as ordinary OCaml scripts, and arrange them on boards using a built-in level editor.

```ocaml
open Hyperzeux

let villager : Agent.agent_class =
  BumpBot.create "villager" (Still "villager.png") Color.yellow (fun context _ ->
    Speech.say_as context [ "Hello!" ];
    Speech.close context.board
  )

let my_game : Bundle.t =
  { (Bundle.empty "my_game") with agent_classes = [ villager ] }

let () = App.edit [ global_bundle ; my_game ]
```

## Trying it out

You need OCaml 5.2 or later. From the root of this project:

```sh
opam install . --deps-only --with-test
dune exec demo/main.exe              # opens the demo in the editor; Ctrl-P plays it, F1 lists the controls
dune exec demo/main.exe -- --play    # plays the demo without the editor
dune exec examples/lantern/main.exe  # a small, complete game
dune test
```

## Learning it

[*Making Games with Hyperzeux*](book/making-games-with-hyperzeux.pdf) is a book that starts with a single villager and ends
with a complete game, including tests that play it. Its example programs are in [`examples`](examples). If you'd rather read
something shorter:

1. [Tutorial](docs/tutorial.md): build a small village from scratch.
2. [How a tick works](docs/ticks.md): when movement and messages take effect, and why. It's short, and it explains
   nearly everything that might surprise you.
3. [The editor](docs/editor.md): every mode and key.
4. [`demo/Hotspot.ml`](demo/Hotspot.ml): a cutscene that directs an agent, the camera, the speech box, and the music from
   one script.
5. [`lib/hyperzeux.ml`](lib/hyperzeux.ml): the table of contents of the library. Each module's interface documents what it
   does and which laws it obeys.

## Using it in your own project

Run `opam pin add hyperzeux .` from this directory, and then add `hyperzeux` to the `libraries` field of your dune file. The
images used by `global_bundle` are compiled into the library, so there are no files to copy.

## How the code is organized

Each library only depends on the ones above it.

| Directory | Library | Contents |
| --- | --- | --- |
| [`lib/core`](lib/core) | `hyperzeux.core` | The simulation: boards, agents, scripts, messages, movement, and board files. Doesn't depend on raylib. |
| [`lib/kit`](lib/kit) | `hyperzeux.kit` | Reusable agents and scripts: the player, cameras, speech, music, triggers, and acquisition. Doesn't depend on raylib either. |
| [`lib/assets`](lib/assets) | `hyperzeux.assets` | The built-in images |
| [`lib/runtime`](lib/runtime) | `hyperzeux.runtime` | Everything that touches the screen, speakers, mouse, or keyboard, including the editor |
| [`lib`](lib) | `hyperzeux` | Gathers the modules that game authors need |

The other directories contain programs that use the library:

| Directory | Contents |
| --- | --- |
| [`demo`](demo) | A small world with a cutscene |
| [`examples/book`](examples/book) | The book's lessons, each of which is a playable board |
| [`examples/lantern`](examples/lantern) | The game that the book builds in Part IV |
| [`examples/sketch`](examples/sketch) | Turns pictures made out of characters into boards |
| [`examples/pilot`](examples/pilot) | Plays games without a window, for tests |
| [`book`](book) | The book's LaTeX source. `make -C book` builds it, and the [Makefile](book/Makefile) describes the rest. |

To find your way around `lib/core`, start with [`Board`](lib/core/Board.mli), which is where a tick happens. It's built out
of [`Movement`](lib/core/Movement.mli) (who gets to move), [`PostOffice`](lib/core/PostOffice.mli) (when messages arrive),
[`Script`](lib/core/Script.mli) (coroutines), and [`StateMachine`](lib/core/StateMachine.mli) (what an agent is).

Signatures state laws in comments beginning with `LAW`, and the tests are organized around them: the laws of
`lib/core/Movement.mli` are checked by `test/core/MovementTest.ml`, and so on. Since the simulation doesn't need a window,
whole games can be tested this way. [`test/demo/test_demo.ml`](test/demo/test_demo.ml) plays through the demo's cutscene.

## Coming from the original

See [Differences from the original](docs/differences.md). Boards saved by the latest version of the original can be opened directly.
