# DEFMOVE

A fighting game that is also a dungeon crawler. Part of
[LILAC](https://github.com/cl-LILAC).

You walk right. Someone is in the way. Beat them one on one, keep walking, and
fight the boss at the end. What you find along the way changes how your moves
work, so by the end of a run you have built your own fighter.

**This is an early start.** You can play a grey-box duel: flat boxes, one sword and
three kinds of rival, for as long as you last. There is no loot, sound or 3D yet. The
fighting has to be fun before anything else is added.

## Play

```sh
./play-live
```

This opens the game inside the Generix desktop you are already using. Run it again
after changing the code and the window reopens with the new version. `./defmove` runs
it in a window of its own. The first time, it copies pinned versions of Generix, GLisp
and cl-side2 from `~/Repos/cl-lilac` into `build/` and compiles them.

| | Keys | Controller |
|---|---|---|
| Move, jump, crouch | A D W S or arrows. Tap twice to dash | Stick or pad |
| Light | J or Z | Left button |
| Heavy | K or X | Top button |
| Special | L or C, with a direction | Bottom button |
| Guard | Space or V | Right button or shoulders |
| Throw | Guard and light | |
| Pause and controls | Escape | Start |

- Guard standing for overheads and crouching for low blows. Tap it just before a blow
  lands to parry.
- Toward your rival, special is a lunge. Away is a retreating cut, down is a rising cut
  that beats jumps, and alone it is a slow overhead.
- Light leads into heavy, and heavy into a special. A quarter-circle makes the lunge or
  the retreating cut a tenth stronger.
- Rivals notice when you repeat yourself.

**B** shows what can hit and be hit. **T** slows time. **R** plays the run back, where
you can step through it and press Enter to play on from any moment. **1**, **2** and **3**
choose a rival, and **0** brings them all.

## A move

```lisp
(defmove slash
  :startup 14 :active 6 :recovery 26
  :damage 60 :reach 900
  :hitstun 40 :blockstun 26
  :cancels (rising-cut))
```

Times are ticks. There are 120 in a second. Lengths are millimetres.

## A piece of gear

Gear takes a move and gives back a changed one.

```lisp
(defgear heavy-pommel (move)
  "Hits stagger for longer, but every swing takes longer to finish."
  (alter move :hitstun (+ 8) :recovery (+ 6)))
```

## Design

- **It has to feel like a fighting game.** Movement is on one line, with no depth.
  Spacing and timing decide fights.
- **Four buttons:** light, heavy, special and guard. A direction with special picks
  the special move. Quarter-circles are optional and earn a small bonus.
- **120 ticks a second.** Parry and input windows are set in real time, about as
  generous as in a 60 Hz game.
- **Low-poly 3D** in the style of the PlayStation and early PlayStation 2, on GLisp,
  with code shared with [DEFMECH](https://github.com/cl-LILAC/defmech).

Ideas to test: gear changes moves more than numbers, bosses drop their moves,
health carries over between fights, and the way back closes behind you.

## Inside

| System | |
|---|---|
| `defmove/core` | Moves, gear, the fight, rivals and replays. No dependencies, integers only |
| `defmove/sketch` | The flat picture, in plain Lisp |
| `defmove/generix` | The window and controllers |

A run is a seed and the buttons held on each tick, so it replays exactly.

`./check` tests the rules and plays rivals against simple automatic players. It needs
SBCL and nothing else. `./check --desktop` also drives the window in a headless
compositor. `./check --live` rehearses `./play-live` on a throwaway headless copy of the
installed desktop. `sbcl --script tools/shots.lisp` saves stills of a fight.
