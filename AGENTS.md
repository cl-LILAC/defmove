# Working on DEFMOVE

- Work in a git worktree on a branch from `main`. Push `main` after merging.
- `defmove/core` has no dependencies, uses integer arithmetic only and is
  deterministic. The same fighters, seed and inputs must always give the same fight.
- The simulation runs at 120 ticks a second, whatever the display does. Drawing
  and sound read the fight and never change it.
- Judge parry and input windows in milliseconds. A 60 Hz frame is two ticks.
- Gear returns a new move and leaves the original alone. Apply it when equipped.
  The fight loop should not allocate.
- Do not write a renderer here. 3D code is to be shared with DEFMECH through GLisp.
  `src/sketch.lisp` draws flat boxes until then, and should stay small.
- Rivals act only by pressing buttons, and see the fight late. Never let one read
  the player's buttons or do something the player could not.
- After changing a number in `src/roster.lisp`, `src/loot.lisp` or `src/road.lisp`, run
  `./check`. It plays rivals and whole runs with a player with human reactions, and with
  players who repeat one move.
- Loot is chosen with the fight's own buttons, inside the simulation, so runs replay.
- A piece of loot says exactly what it changes, in under 90 characters.
- The player's last run is in `~/.local/share/defmove/last-run.lisp`. `load-run` plays
  it back, and says whether the rules have changed since.
- `./defmove` runs the game in its own SBCL process. `./play-live` loads it into the
  running desktop, where it shares the main thread and heap. Never load it there with
  ASDF. New files also go in the list in `play-live`.
- Run `./check` before merging, with `--desktop` after touching the window and `--live`
  after touching `play-live` or how the window opens.
