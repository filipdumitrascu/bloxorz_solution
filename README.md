# bloxorz_solution

A solver for the puzzle game **Bloxorz** in **Prolog**: a 1x1x2 block is rolled across a board
until it stands upright on the target square.

## How it works

- **State:** a pair of the board (tiles, fragile tiles, switches, target) and the block's position,
  built incrementally with `set_tile`, `set_fragile`, `set_target` and friends.
- **Moves:** `move/3` rolls the block in one of four directions; the block can be standing,
  lying horizontally or lying vertically, and every move is checked against the board
  (no falling off the edge, no standing on fragile tiles).
- **Switches:** `o`-switches are triggered by any contact with the block, `x`-switches only by the
  block standing upright; both toggle bridges of tiles on the board.
- **Search:** `solve/2` is a depth-first search with **backtracking**, keeping a list of visited
  block positions so the search never loops.

## Levels

Levels are drawn as ASCII maps in `levels.pl`: `+` normal tile, `^` fragile tile (the block cannot
stand on it), `$` target hole, `B` / `b` the block, `o` / `x` switches, `.` / `-` inactive and active bridges.

Running the solver needs SWI-Prolog and a separate loader file, `files.pl` (loaded by `blox.pl`,
not included in this repository).
