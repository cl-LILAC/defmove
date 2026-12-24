# DEFMOVE

A fighting game that is also a dungeon crawler. Part of
[LILAC](https://github.com/cl-LILAC).

You walk left. Someone is in the way. Beat them one on one, keep walking, and
fight the boss at the end. What you find along the way changes how your moves
work, so by the end of a run you have built your own fighter.

**This is an early start.** Moves and gear can be defined and tested. There is
nothing to play yet. The first playable will be a plain duel: colored boxes, one
sword, three kinds of enemy and no loot. It has to be fun before anything else
is added.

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

## Check

```sh
./check
```

It needs SBCL and nothing else.
