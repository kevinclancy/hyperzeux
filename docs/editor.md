# The editor

Press **F1** in the editor to see a summary of this page.

## Everywhere

| Control | Action |
| --- | --- |
| Alt-O, Alt-S | Open or save a board. Filenames are relative to the directory that the program was started in. |
| Ctrl-P | Play the board. Escape returns to the editor. |
| Mouse wheel | Zoom |
| Hold the right mouse button | Pan |
| Ctrl-O, Ctrl-A | Search for a static object or a class of agent |

On a Mac, Alt is the Option key. The numbers at the bottom left are the coordinates of the cell under the mouse, followed by its
distance from the opposite corner of the layer.

If a script raises an exception while you're playing, the game stops, and the editor displays the exception.

## Modes

**Ctrl-1: Static objects.** Hold the left mouse button to draw. `,` and `.` select the previous and next object. `F` fills the
area under the mouse, which ends wherever the object or its color changes.

**Ctrl-2: Agents.** Click to place an agent, and give it a unique name. The player's agent should be named `player`, so that
cameras and triggers can find it. `,` and `.` select the previous and next class. Delete removes the agent under the mouse.

**Ctrl-3: Regions.** A region is made out of rectangular components. To add one, press *New component* and click two opposite corners. If
the game has a region agent class with the same name as the region, an agent of that class will watch over it.

**Ctrl-4: Ambient agents.** Adds agents that have no body, such as the `Maestro`, which plays music.

**Ctrl-5: Text.** Click a cell and type. Enter starts a new line, Backspace erases, and Escape finishes.

**Ctrl-6: Lines.** Hold the left mouse button to draw walls that connect to each other.

**Ctrl-7: Layers.** Selects, creates, deletes, and resizes layers. All other modes affect the selected layer. Resizing a layer keeps
its top-left corner in place, and removes whatever no longer fits.

**Ctrl-8: Waypoints.** Click to add a waypoint. Right-click one to select it, which lets you describe or delete it.

**Ctrl-9: Paths.** Create or select a path, and then click to add nodes. If a node is selected, new ones are inserted after it. The
curve shows the route that `WorldCamera.pan_along_path` will take.

## Layers with special meanings

- `main` is displayed by `WorldCamera`.
- `speech_box` is displayed by `SpeechCamera` while somebody is speaking. It needs two regions, each with one component:
  `speech_box` for the text, and `speech_name_tag` for the name of the speaker.

`GlobalBundle.starter_board` creates a board that has both.
