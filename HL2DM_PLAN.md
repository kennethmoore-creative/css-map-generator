# Half-Life 2: Deathmatch maps: high-level plan

How to build Half-Life 2: Deathmatch (HL2DM) maps of real places with the
generator that makes our Counter-Strike: Source (CS:S) maps. Nothing here is
built yet.

## In short

- **Most of the work carries over.** Both games use the same map format and the
  same kind of compilers. Real-place data, hills, buildings, play checks and the
  way we work all stay.
- **Three things are new:** different textures and props, free-for-all play
  instead of two teams with an objective, and objects that move.
- **The game is ready.** HL2DM and its map compilers are already installed on
  Ken's computer.
- **Bots are built in.** The game's files include commands to add them, and
  settings for how they look for props and use the gravity gun.

On looks: the engine is a close relative of the CS:S one, not a newer
generation. HL2DM looks different mainly because of its art: rusty docks,
Combine metal, labs, canals and rail yards. Places that suit that art will look
best.

## What stays and what changes

| Part | CS:S now | HL2DM |
| --- | --- | --- |
| Real-place data, heights, footprints | `R/geo.R` | Same |
| Shapes, ground, buildings, interiors | R code and YAML | Same, with new materials |
| Compilers | CS:S versions | HL2DM versions |
| Install folder | `cstrike/maps` | `hl2mp/maps` |
| Map name | `de_`, `cs_` | `dm_` |
| Starting points | 16 per team, in two places | 15-30, spread over the map |
| Objective | Bomb sites, hostages | None: weapons, health and armour to fight over |
| Weapons | Bought | Lying on the map, and they come back |
| Props | Mostly fixed | Many can be thrown, smashed or blown up |
| Ladders | Simple climbable surface | HL2's own ladder type |
| Player size and movement | Known and tested | Different, so measure first |
| Balance check | Run times to the sites | Spread of weapons, safe starts, no dead ends |

**Textures and props.** About a quarter to two thirds of the textures in each of
our maps also exist in HL2DM, but only 26 of our 97 props do. Each material needs
a chosen HL2 equivalent. The leafy trees are CS:S only and HL2's own are nearly
bare, so avoid a park as the first map.

## What the game's own maps contain

Counted from the eight maps installed with HL2DM. These are a guide, not targets.

| | Range | Typical |
| --- | --- | --- |
| Longest side of the area with starting points | 33-121 m | 60-95 m |
| Starting points | 10-33 | 17-24 |
| Weapons, including grenades | 6-48 | 10-20 |
| Physics objects | 69-252 | 120-150 |

They are compact. Some of our maps have open views of more than 100 m, which
would suit the crossbow and little else. Expect smaller places, or a tighter
squeeze.

## Pipeline

1. **Choose the place.** Ken sends a marked-up map, photos and what makes it
   recognisable, as now.
2. **Fetch and trace.** Download free map and height data once, then keep it in
   the repo.
3. **Lay it out.** Keep the real skeleton and invent in the gaps. Aim for loops
   rather than lanes, several levels, and at least two ways out of every space.
4. **Place the fight.** Put the strongest weapons (rocket launcher, crossbow,
   energy-ball ammo) in exposed or awkward spots. Scatter health and ammo along
   the loops.
5. **Add physics.** See below.
6. **Check.** Run the automatic checks before compiling.
7. **Compile and install** with one command, as now.
8. **Ken plays it** with bots or family, then sends notes or a marked-up image.

### Physics worth using

- **Ammunition for the gravity gun:** barrels, crates, saw blades and radiators
  near every fight. They should reappear after being used.
- **Movable cover:** things players can push or stack to block a door or reach a
  ledge.
- **Chain reactions:** explosive barrels placed where they tempt people.
- **One set piece per map** that belongs to the place, such as a swinging crane
  load at a dock or a boom gate at a rail yard.

Physics costs speed, especially online, so start near the typical count above.
Keep loose objects away from starting points, where they can trap players.

### New automatic checks

- Every starting point is clear of objects and of other starting points.
- Every weapon, health pack and ledge can be reached, using HL2DM's movement.
- No starting point is in plain view of a strong weapon's usual spot.
- No part of the map is far from a weapon or has only one way out.
- Every moving prop is allowed to move; the game removes those that aren't.

## Stages

**Stage 1: a small test arena.** One plain `dm_` map that proves the pipeline.

- Add a `game:` setting to the config. The CS:S maps must still build exactly as
  they do now.
- Measure running, jumping, crouching and ladders, and feed them into the checks.
- Done when Ken can load it, pick up weapons, throw a barrel, climb a ladder and
  fight bots.

**Stage 2: the first real place.** Small, and suited to HL2's art: a dock,
workshop, station, factory or canal. Plain physics only.

- Done when Ken recognises it and a match with bots is fun.

**Stage 3: make it special.** Add the set piece, tune weapons and physics from
play, and improve the lighting.

**Later, perhaps:** an HL2DM version of Wyndham Harbour. It has the best-suited
setting of our current maps, but it would need to be made smaller.

## How we work together

What has worked so far stays the same:

- Ken directs and plays; Claude does all the building. No mapping tools for Ken.
- Feedback is plain language or a marked-up picture.
- Map changes go in the YAML config; code changes only for new abilities.
- Only free data and what comes with the game.
- Claude says what was invented, and what has not been tested in the game.
- No invisible walls, and no private addresses in this public repo.

Keep it in this repo, so improvements to shared code help both games.

## Still to find out

- **How well the bots play on a new map.** They need a walking map, and none come
  with the game's own maps. Stage 1 tests whether ours can be generated simply.
- **Automatic bot matches.** The installed game has no server program. A separate
  free one may allow them, as the CS:S one once did.
- **Exact movement numbers.** The CS:S step, jump and crouch heights must not be
  assumed.
- **How much physics is comfortable** on Ken's home network.

## To start

Ken picks a place for Stage 2, or asks for suggestions. Stage 1 needs no
decisions and can begin straight away.
