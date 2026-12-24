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
- Run `./check` before merging.
