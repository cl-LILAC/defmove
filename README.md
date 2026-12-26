# DEFMOVE

A fighting game that is also a dungeon crawler. Part of
[LILAC](https://github.com/cl-LILAC).

You rob graves. Walk right through three tombs, cut down whatever gets up, and beat
the warden at the end of each. What you find along the way changes how your moves
work, so by the end of a run you have built your own fighter.

**This is an early start.** You can play a whole run, drawn in flat boxes. There is no
sound or 3D yet. The fighting has to be fun first.

![3D visual study for the Reliquary tomb (concept render, not yet in-engine)](concepts/reliquary.png)
*Visual direction study from `concepts/` — low-poly 3D tombs and wardens planned for GLisp.*

![Flat-box combat still showing active hitbox, hurtboxes, and a downed mourner](docs/screenshots/sketch-bout.png)
*Current playable `defmove/sketch` renderer with hitboxes (`B`) enabled.*

## Play

```sh
./play-live
```

This opens the game inside the Generix desktop you are already using. Run it again
after changing the code and the window reopens with the new version. `./defmove` runs
it in a window of its own. The first time, it copies pinned versions of Generix, GLisp
and cl-side2 from sibling LILAC checkouts (override with `DEFMOVE_SOURCES`) into
`build/` and compiles them.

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
practise against one rival, and **0** starts the tombs.

## The tombs

Each tomb has seven rooms: crowds, two guardians who fight you alone, and a warden.

- **Mourners** are slow and come in numbers. **Hounds** run under high cuts, so hit them
  low. **Squires** keep you at spear's length. **Pallbearers** shrug off light blows.
- A crowd takes turns to attack. Your cuts go through everyone they reach.
- After a room, choose one of the things you find, or leave them all and recover a fifth
  of your health. Move left and right to choose, light to take, guard to rest.
- You find weapons with their own moves, clothes, charms, and moves stolen from the
  enemies who use them. Enemies tend to drop what suits them. You can wear one of each
  kind of clothing and any number of charms.
- Pause to see what you are carrying and what each special now does.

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

Gear changes moves more than numbers, enemies drop their moves, health carries over
between rooms, and the way back closes behind you.

## Inside

| System | |
|---|---|
| `defmove/core` | Moves, loot, the fight, enemies, tombs and replays. No dependencies, integers only |
| `defmove/sketch` | The flat picture, in plain Lisp |
| `defmove/generix` | The window and controllers |

A run is a seed and the buttons held on each tick, loot choices included, so it replays
exactly.

`./check` tests the rules and plays rivals against simple automatic players. It needs
SBCL and nothing else. `./check --desktop` also drives the window in a headless
compositor. `./check --live` rehearses `./play-live` on a throwaway headless copy of the
installed desktop. `sbcl --script tools/shots.lisp` saves stills of a fight.
