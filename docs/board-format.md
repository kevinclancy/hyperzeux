# Board files

Most of a typical board is empty space and straight walls. Rather than listing every cell, a board file lists the distinct tiles of each layer
once, followed by runs of identical cells. The demo board from the original version shrinks from 435,314 bytes to 614.

The format is defined by [`BoardFile.ml`](../lib/core/BoardFile.ml), using the combinators in [`Codec.mli`](../lib/core/Codec.mli).

## Building blocks

| Type | Representation |
| --- | --- |
| `int` | The sign is moved into the lowest bit (0, -1, 1, -2, ... become 0, 1, 2, 3, ...). The result is stored 7 bits at a time, least significant first. The high bit of each byte says whether another follows. |
| `float` | 8 bytes: an IEEE 754 double, little endian |
| `string` | The length as an `int`, followed by the bytes |
| `list` of `t` | The length as an `int`, followed by the elements |
| `option` of `t` | A list with at most one element |
| `map` of `t` | A list of pairs of a `string` and a `t` |
| `runs` of `t` | A list of pairs of an `int` and a `t`, where `(n, x)` stands for `n` consecutive copies of `x` |
| `color` | The `int` 0xRRGGBBAA |
| `cell` | Column and row, as `int`s |
| `position` | The name of the layer as a `string`, followed by a `cell` |

## The file

1. The four characters `HZXB`
2. The version of the format, as a single byte, which is currently 1
3. `map` of layers, each of which consists of
   - its width (`int`)
   - its palette: a `list` of tiles, each of which is the name of a static object (`string`) and a `color`
   - its cells, row by row: `runs` of `int`s, which are indices into the palette
4. `list` of agents: name, class (`string`s), `color`, `position`, speed (`option` of `float`)
5. `list` of ambient agents: name, class (`string`s)
6. `list` of waypoints: name (`string`), `position`, description (`string`)
7. `map` of regions: description (`string`), `map` of components. Each component is a layer name (`string`) followed
   by its top, left, bottom, and right edges (`int`s).
8. `map` of paths: description (`string`), `list` of `cell`s

There is nothing after the last path.

## Compatibility

A file that doesn't start with `HZXB` is assumed to come from the original version of Hyperzeux, and is read by
[`LegacyBoardFile.ml`](../lib/core/LegacyBoardFile.ml). Saving the board converts it to the new format.

To change the format, increase `version` in `BoardFile.ml`, and keep the code for reading previous versions.
