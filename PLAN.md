# CS:S map generator: revised plan

**Goal:** turn a real place into a playable Counter-Strike: Source map. Ken
directs and playtests; Claude does all the building. Cost: $0.

This replaces the ChatGPT plan in [README.md](README.md).

## The short version

- **The riskiest part already works.** ChatGPT's main worry was whether R could
  generate valid Source geometry. On 29 Dec 2026 a test script wrote a small
  sealed map (floor, sky, spawns, one angled building) and it compiled with
  CS:S's own tools in about 3 seconds. Stage 1 has since been built, and bots
  play on the map.
- **Nothing needs installing for Stage 1.** Hammer, the compilers and R are
  already on this machine.
- **The real challenge is gameplay, not code.** Real streets make poor CS maps:
  too big, too open, and with sightlines that are too long. Most of the
  creative effort belongs in Stage 3.

## Review of the ChatGPT plan

### Keep

| Idea | Why |
| --- | --- |
| Prove a playable map before touching geodata | Right order; it isolates problems |
| R generates the map as code | Maps are plain text; every change is repeatable |
| Flat ground, flat roofs, solid buildings first | Avoids the slowest parts of Source mapping |
| Stock CS:S textures and props only | Free, and nothing extra to ship with the map |
| GeoPackage with separate layers | Good fit for moving fences, buildings and links |
| One command to build, compile and install | This is what makes fast iteration possible |

### Change

| ChatGPT said | Problem | Instead |
| --- | --- | --- |
| Use "fictionalised" geometry | You asked for real places | Use real footprints and streets, then edit for gameplay |
| You edit the map in QGIS | It's a tool to learn, and you don't want that | You mark up a top-down picture or describe the change; Claude edits the data. QGIS stays optional |
| Hammer is a core tool | You shouldn't need to open it | Command-line compilers only; Hammer is for rare debugging |
| `{targets}` from day one | Overkill when a build takes seconds | One `build.R` script; add `{targets}` only if builds get slow |
| Scale is barely mentioned | It decides whether the map is any good | Set a size budget before choosing a location (Stage 2) |
| Gameplay is "ongoing refinement" | A replica isn't automatically fun | Gameplay gets its own stage, with tests |

### Missing entirely

- **Bots.** They let you playtest alone, but need a navigation file, which the
  game can generate for each new map.
- **Game rules.** Buy zones, bomb sites and enough spawn points. Without them
  it's a place to walk around, not a CS map.
- **Leaks.** Any gap to the outside "void" breaks visibility and lighting. The
  generator must always wrap the map in a sealed shell.
- **Convex shapes.** Source only accepts convex solids, so an L-shaped house
  must be split into pieces automatically.
- **Performance.** Open outdoor areas force the engine to draw everything at
  once. Layout has to block long views.

---

## Stage 1: Zero to a playable test map

**Outcome:** you are running around a simple map, shooting bots.

**Claude builds**

1. A small R library that writes boxes, angled buildings and game entities.
2. A test arena of roughly 50 × 50 m: sealed shell, a few buildings, cover,
   daylight, stock textures.
3. The minimum game rules: 16 spawns per team, buy zones, two bomb sites.
4. `build.R`, which generates, compiles, checks for leaks and errors, and
   copies the map into `cstrike/maps`.
5. A top-down preview image, so layouts can be reviewed without the game.

**You do:** launch CS:S, load the map, add bots, and report what you see.

**Done when**

- [x] The map loads in the game engine
- [x] Textures and lighting look right on screen
- [ ] Vehicles are no longer see-through (glass added; Ken to check)
- [x] Both teams spawn, and the bomb can be planted and explodes
- [x] Buying and defusing work
- [x] Bots move around and fight
- [x] One command rebuilds and reinstalls it

## Stage 2: Bring in a real place

**Outcome:** you recognise the location when you walk around it.

### Choose the area by size first

Real places are much bigger than they feel in a game. These distances between
team spawns were measured from the stock maps on this machine, at 1 unit =
1 inch:

| Map | Straight line between spawns |
| --- | --- |
| cs_assault | 60 m |
| de_dust2 | 83 m |
| cs_italy | 104 m |
| de_dust | 131 m |
| de_nuke (longest) | 150 m |

The median across all 18 stock maps is about 100 m. So the target is **one or
two blocks, not a neighbourhood**: about 150 × 150 m of playable space after
editing.

The best candidates have buildings close together, alleys or cut-throughs, a
recognisable landmark and several routes between two ends. A main street,
school, campus or shopping strip usually beats a suburb of detached houses.

### Pipeline

1. **Download** buildings, roads, paths and fences from OpenStreetMap.
2. **Clean up:** convert to metres, rotate so the main street lines up with the
   map grid, simplify outlines, split into convex pieces.
3. **Store** the result as editable layers in one GeoPackage. The original
   download is never modified.
4. **Apply edits** from a readable config file.
5. **Generate, compile, install** using the Stage 1 tools.

### Your four editing requirements

| You want to | How it works |
| --- | --- |
| **A.** Shrink some areas | Shorten streets and gaps; keep doors, walls and buildings at human scale |
| **B.** Link two separate places | Treat each as a module, place them side by side, and join them with an alley, tunnel or gate |
| **C.** Add floor plans | Give Claude a sketch or photo of one; it becomes walls and doorways. One or two key buildings only |
| **D.** Add or remove fences | Each fence is one entry: type, height, on or off |

**You do:** pick the place, supply a few photos, and mark up the preview image.

**Done when**

- [ ] You recognise the place without being told
- [ ] Each of the four edit types has been used once, without editing by hand
- [ ] It still passes every Stage 1 check

**Main risks**

- **Patchy data.** OpenStreetMap often lacks building heights and fences. We
  fill gaps with sensible defaults, then correct them from your photos.
- **Attribution.** If you share the map, credit OpenStreetMap contributors.
- **Privacy.** Leave out private interiors and house numbers
  in any public version.

### Progress: Wyndham Park (`de_wyndhampark`)

First version built 29 Dec 2026 at 70% scale; Ken liked it. The second version
(same day, about 70 × 212 m) adds real hills, the east footbridge with stairs,
and a T spawn beyond the bridge. The third, after Ken played the second, opens
the map up to visible edges (98 × 232 m) and adds thickets, a usable south path
and a multi-level playground. The fourth, `cs_wyndhampark`, is a hostage rescue
map with the teams swapped and new playgrounds at the CT end. Ken found the CTs
won too often, so the fifth is a bomb map again, `de_wyndhampark`, with new
sites and spawns. Settings are in `config/wyndham_park.yaml`; the hostage version
is kept in `config/wyndham_park_hostage.yaml`.

- [x] Real lawn, paths, playground outline, woods and fence from OpenStreetMap
- [x] Both teams can walk to both bomb sites; site B is on top of the hedge under
      the bridge, with jump-up steps and a gap in the bridge railing above it
- [x] A fence closes the way behind the north maintenance building
- [ ] Looks right and runs smoothly in the game (Ken to check)
- [ ] Bots reach both sites, plant and defuse without getting stuck (Ken to check)

- [x] Hills from surveyed heights: high north path, low lawn and T spawn
- [x] Bridge that can be walked over and under
- [x] No invisible barriers: fences at the edge, a concrete wall ends the bridge
- [x] Dense thickets with three clearings, and a clear path along the south
- [x] Hill steps with a railed ramp, more trees, a tall hedge under the bridge to
      block snipers' view of the rescue zone, and a ladder at the bridge end
- [x] Two thickets closing the south verge, and a second maintenance building in the
  south-west corner
- [x] Two public toilet blocks and a maintenance building between the north paths
- [x] Play forts with crawl spaces, upper decks, a ladder and slides; every level
      and crawl space checked as reachable

The sixth version (30 Dec 2026) is a balance pass. In the fifth, Ts reached both sites
well before the CTs (A: 13 against 21 seconds, B: 15 against 32), and nothing drew
anyone to the west playground.

- [x] Site A moved into the west playground; site B unchanged
- [x] CTs start midway between the sites and arrive about 2 to 3 seconds before the Ts
- [x] Leafy bank below the CT start, so neither team sees the other's start
- [x] More cover on the Ts' ways to both sites
- [ ] Ken has played it and is happy with the balance

Still true: the long north footpath and the lawn allow very long views.

### Progress: Pacific Werribee (`de_pacificwerribee`)

The inside of the shopping centre, redrawn from its public floor plan and shrunk
to 150 × 100 m. Built 30 Dec 2026. Settings are in `config/pacific_werribee.yaml`.

- [x] Main corridors kept: west, north, south, Coles, middle, bank and cinema malls,
      both food courts, centre court, urban diner and cinema foyer
- [x] Big W, Coles, Kmart and Myer can be entered; every small shop is a sealed front
- [x] Rebel Sport, a salon and Uniqlo added at Ken's request (their real places), each
      with several ways in; a skybridge joins Rebel's upper floor to the salon's
- [x] Bomb site A in Kmart, B in Myer; CTs arrive 6 seconds (A) and 10 seconds (B)
      before the Ts
- [x] Stands across the long corridors; longest view about 100 m
- [ ] Looks right and runs smoothly in the game (Ken to check)
- [ ] Bots reach both sites and don't get stuck on shelves or kiosks (Ken to check)

Ken played it and called it balanced, with great gameplay. Then came these requests:

- [x] Main corridors about 8 m wide instead of 5 to 6, with ceilings a third higher
- [x] Big W closed: two short hallways now end in its shopfront
- [x] Two more skybridges: Salon to Uniqlo and Coles to Kmart
- [x] A colour for each big store
- [ ] Ken has played the reworked version

### Progress: Wyndham Harbour (`de_wyndhamharbour`)

Werribee South's marina, squeezed to 118 x 164 m. Built 30 Dec 2026. Settings
are in `config/wyndham_harbour.yaml`.

- [x] Pier with its U-shaped drive, car park, mini golf and waterfront restaurant
- [x] Bomb site A at the roundabout, B on the pier
- [x] CTs start on the northern beach, Ts by the fuel dock
- [x] A bridge joins the breakwaters: a second way to the pier
- [x] Two or more streets through the houses for each team
- [x] Pier has one row of parking and a clear lane each way
- [x] Handrails along the marina and a ladder to the apartment roof (Ken's requests)
- [x] Ken has played it: "excellent"
- [x] Waist-high parapets with breakable glass panels on the sniper roofs, taller blocks on the breakwaters, and the cafe open again
- [x] Big vehicles and yachts block ground-level views across the marina; two house roofs to climb (Ken's marked-up plan)

### Progress: Tanjung Mas (`cs_tanjungmas`)

A Jakarta housing estate, with the feel of `cs_militia`: CTs storm a house where
Ts hold hostages. Built 30 Dec 2026. Settings are in `config/tanjung_mas.yaml`.

- [x] Estate gate and palm-lined avenue, with the CTs starting outside
- [x] Two-storey house with roof terrace and gardens, about as big as militia's
- [x] Main stairs north to a corner landing, then west
- [x] Ways in by street, back street, mall service road, tower walkway (jump down), fire escape and tunnel
- [x] One sniper's window in a mall tower, with a limited view of the house
- [x] Ken has looked round it and sent changes
- [x] See-through strips closed underground and round the stairs; house furnished more fully
- [x] Real doors, small windows, overlook, three carports, covered seating and a north courtyard, from Ken's labels
- [x] Hostages no longer sent through windows or over railings (checked by a test)
- [x] Ken played it and called it an amazing job, with three small notes
- [x] Gap in the roof parapet (hostages can leave that way), lower sniper windows, study hostages out of sight
- [ ] Ken has played that last round

### Progress: cruise ship (`cs_cruiseship`)

Invented, from Ken's labelled cutaway: CTs storm a docked cruise ship where Ts
hold hostages. Built 2 Jan 2027, unplayed. Settings are in
`config/cruise_ship.yaml`.

### Progress: ferry (`de_ferry`)

Invented, from Ken's labelled cutaway: a car ferry on the open sea. Ts climb
aboard from inflatable boats; CTs land by helicopter. Bomb site A is among the
cargo, B in the engine room. Settings are in `config/ferry.yaml`.

- [x] Compiles, and every deck can be reached round the cargo
- [x] Both teams reach each site at about the same time, on paper
- [x] Bots climb aboard, plant and win rounds for both sides (hidden server)
- [ ] Ken plays it with bots

## Stage 3: Make it fun to play

**Outcome:** a map you would choose to play, not just show people.

**Rule for this stage:** when realism and gameplay conflict, gameplay wins,
except at the landmarks that make the place recognisable.

Work in this order, because each step can undo the ones after it:

1. **Routes.** Aim for three lanes between the spawns, with connections between
   them. Open or block real gaps to get there.
2. **Timing.** Players run at about 6 m per second. Adjust spawns so both teams
   reach the main fight at similar times, with defenders reaching bomb sites
   first.
3. **Sightlines.** Break up long streets with vehicles, walls and corners. Keep
   one or two long views for snipers.
4. **Cover and bomb sites.** Each site needs at least two ways in, and cover
   that doesn't favour one side completely.
5. **Interiors and height.** Add the one or two enterable buildings, plus a few
   balconies or low roofs.
6. **Looks.** Better textures, trees, props, signs and full-quality lighting.
   Last, because it's wasted if the layout changes.

Claude can check some of this before you play, by calculating route lengths,
arrival times and longest sightlines from the map data. Bots catch stuck spots
and broken routes. Only human players can judge balance and fun.

**Each round:** you play, you give two or three complaints in plain language
("mid is too open"), Claude changes the map and rebuilds.

**Done when**

- [ ] A full bot match runs with no stuck players or exploits
- [ ] Neither team wins overwhelmingly after swapping sides
- [ ] Frame rate is steady everywhere
- [ ] You've played it with friends and want another round

---

## Setup status

Checked on this machine, 29 Dec 2026.

| Item | Status | Needed for |
| --- | --- | --- |
| CS:S, Hammer and compilers | Installed | Stage 1 |
| R 4.5.2 with `sf` (map geometry) | Installed | Stages 1 and 2 |
| QGIS | Not found; optional | Not required |

## Project layout

Start small and add folders only when needed.

```text
build.R      one command: generate, compile, install
botmap.py    teaches bots the map, ladders included
playtest.py  automatic bot matches
R/           geometry, entity and geodata functions
config/      map settings and edits
data/        original downloads and editable layers (Stage 2)
output/      generated maps and previews (not in Git)
```

## Next steps

1. **Ken:** play the rebalanced `de_wyndhampark`.
2. **Ken:** play `de_ferry`, then the latest `cs_tanjungmas`, `de_wyndhamharbour` and `de_pacificwerribee`.
