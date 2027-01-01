# Differences from the original

This is a rewrite of the original Hyperzeux. The features are the same, except where noted.

## Design

- **Everything on a tick happens simultaneously.** The original processed agents one at a time, so the outcome of a collision, and
  whether a message was noticed on the same tick, depended on the order of their names. See [How a tick works](ticks.md).
- **No global state.** Classes, textures, and message queues used to live in mutable global maps. Now a game is a list of immutable
  bundles, and everything that changes belongs to a particular board.
- **The engine is a library.** It's split into a simulation, which can be tested without a window, and a runtime that displays it.
- **Channels are only addresses.** Messages in transit belong to the board's `PostOffice`.
- **One `StateMachine` functor** replaces the separate implementations for agents, ambient agents, region agents, and cameras, all of which can
  now run scripts, handle messages, and change states in the same way.

## Bugs fixed

Simulation:

- When a second agent subscribed to a channel, the first stopped receiving messages.
- Agents of the same class shared one initial state, which also carried over from one play session to the next.
- Walking off the edge of the board crashed the game.
- Releasing the down arrow was reported to cameras and ambient agents as releasing the space bar.
- Region agents weren't told when somebody left, and never received messages.
- Only one key was handled per frame.
- `walk_to` got stuck if something blocked its path.
- Regions ignored which layer a position was on.
- Agents moved slightly slower than their speed, because leftover time was discarded.
- Scripts were never cleaned up after changing states.

Editor:

- `,` went to the next object rather than the previous one.
- Pressing `F` in agent mode crashed.
- The *Delete* and *Resize* buttons for layers, and *Delete* for ambient agents, did nothing.
- The speed slider had no effect, and neither did choosing a line style.
- `0` couldn't be typed in text mode.
- Placing an agent inside of a wall, or the same ambient agent twice, crashed.
- Connecting to an existing line changed its color.
- Filling leaked between walls that touch diagonally.
- Dragging the mouse quickly left gaps.
- There was no way to stop playing without quitting.
- Layers with different dimensions than the default weren't handled correctly.
- Files that couldn't be read crashed the editor.

## Efficiency

- Board files are hundreds of times smaller. See [Board files](board-format.md). Saving is atomic, so a crash can't destroy an existing file.
- Only the cells that have changed are redrawn, and only the parts of a layer that are on the screen take up video memory.
- All of the characters of a font share one texture.
- Pathfinding uses a binary heap rather than a sorted list.

## Behavior that changed on purpose

- Filling spreads in four directions rather than eight.
- The camera stays inside of the layer while panning.
- The speech box is centered, and scaled to fit the window.
- The window can be resized, and is made smaller if it doesn't fit on the monitor.
- Agents can be removed in the editor, and the editor warns you before discarding unsaved changes.

## Left out

- The `states` and `props` fields of agent classes, which nothing used. The invariants that they described can be checked using
  `assert_invariants` and the `Invariants` module.
- The `speed` of region agents, which had no effect.
- Boards saved by early versions of the original, before its file format was extended with the layer of each agent, can't be opened.
- The music played by the demo, `music/Mono.mp3`, was never part of the repository. The demo is silent unless you add it.
