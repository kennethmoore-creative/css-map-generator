# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Status

Stage 1 of `PLAN.md` is built: `de_testarena` compiles, loads in the real engine, and bots fight and plant on it (checked 2026-12-29 on a dedicated server). Ken confirmed textures, lighting, buying and defusing in the game client. Stage 2's first real place, `de_wyndhampark`, was played and liked by Ken as a flat first version; Ken then played the version with hills and the bridge and asked for the third: no invisible barriers, thickets, a usable south path and multi-level play forts. Then came `cs_wyndhampark` (hostage rescue, three new playgrounds at the east end), which Ken played with bots: CTs won far too often, by killing all the Ts. The current version is a bomb map again, `de_wyndhampark`, with new sites and spawns. On 2026-12-30, at Ken's request, it was rebalanced: site A moved into the west playground (where nothing ever happened), the CTs start midway between the sites, and cover was added. Ken played it and found the CTs shot everyone at once from the hill, so the hedges were raised and the gap by the T start closed; that version is unplayed. The hostage version is kept in `config/wyndham_park_hostage.yaml`, but Ken had it archived out of the game's map list (to `output/archive/`, 2026-12-31): don't install it again. The second real place is indoors: `de_pacificwerribee`, a shopping centre, built 2026-12-30. Ken played it and called it balanced, with great gameplay. The third is `de_wyndhamharbour`, Werribee South's marina, built 2026-12-30; Ken played it and called it excellent; since then the pier has a real driving lane, the marina has handrails and the apartments have a roof ladder. The fourth is `cs_tanjungmas`, a Jakarta estate in the spirit of `cs_militia`, first drafted 2026-12-30; Ken has played it through several rounds of changes and called it an amazing job; the last small round (gap in the roof parapet, lower sniper windows, study hostages out of sight, all 2026-12-31) is unplayed. The fifth is `cs_cruiseship`, an invented cruise ship drawn from Ken's labelled cutaway, built 2027-01-02; Ken played it and called it awesome. The sixth is `de_ferry`, an invented car ferry on the open sea, also from a cutaway Ken supplied, built 2027-01-02; Ken tried the first version and the corrected one is unplayed. A plan for Half-Life 2: Deathmatch maps (`HL2DM_PLAN.md`) is on hold at Ken's request.

`README.md` is Ken's original prompt plus ChatGPT's plan, which `PLAN.md` supersedes. Don't follow it where they differ.

## Commands

Run from the repo root. `Rscript` is not on PATH.

```bash
R="/c/Program Files/R/R-4.5.2/bin/Rscript.exe"
"$R" build.R                    # generate, check, compile, install (config/test_arena.yaml)
"$R" build.R config/x.yaml --final --no-install   # other config, full lighting, don't install
"$R" build.R config/wyndham_park.yaml   # the park; --final takes about 5-6 minutes (lighting)
"$R" -e 'testthat::test_file("tests/test-map.R")'
"$R" -e 'testthat::test_file("tests/test-park.R")'    # run the test files in parallel
"$R" -e 'testthat::test_file("tests/test-hostage.R")'
"$R" -e 'testthat::test_file("tests/test-mall.R")'
"$R" -e 'testthat::test_file("tests/test-harbour.R")'
"$R" -e 'testthat::test_file("tests/test-jakarta.R")'
"$R" -e 'testthat::test_file("tests/test-cruise.R")'
"$R" -e 'testthat::test_file("tests/test-ferry.R")'
"$R" -e 'testthat::test_file("tests/test-map.R", desc = "every face points outwards")'  # one test
python botmap.py de_ferry       # bot navigation with ladders; run after every build (add --no-analyse for a quick check)
python playtest.py de_ferry     # 4 parallel 45 s bot matches; exits non-zero if bots never fight
```

## Project constraints

- Generates Counter-Strike: Source maps of real places from R. Everything must be free.
- Ken directs and playtests, and doesn't intend to learn mapping tools. Don't hand over Hammer or QGIS steps; take plain-language or marked-up-image feedback and make the edits in data or config.
- Use real building footprints and streets, not "fictionalised" geometry. In Stage 3, gameplay beats realism except at recognisable landmarks.
- Stock CS:S textures and props only.

## Designing a new place

What worked on the first two maps, according to Ken. This is a way of working, not a template: **each map should look and play differently**, so let the place suggest its layout, and don't carry over features, numbers or routes because an earlier map had them.

- **Ken's direction comes first.** Follow what they draw and say closely, including which real things go where. Their rules for one map (size, what can be entered) belong to that map only.
- **Find what makes the place recognisable, then look for a source that captures it.** For the park it was the shape of the ground: adding surveyed heights transformed it. For the shopping centre it was the corridor plan and the real store names and positions. Somewhere else it may be a skyline, a street pattern, a material or a single landmark. Look for free outside data before inventing.
- **Keep the real skeleton and invent in the gaps.** Main routes and landmarks stay true. Creative licence goes where the source is silent: interiors, the backs of buildings, blank blocks, links between places.
- **Invent things that belong there.** Additions went down well when they suited the place and also changed how it plays (a stockroom door, a bridge between shops, play forts with crawl spaces). Ask what this place would plausibly have, instead of reusing those.
- **Offer choices of movement.** Ken enjoys extra ways through, unexpected entrances and exits, and changes of level. How many, and of what kind, should vary: a tight map or one with a single contested route can be just as good.
- **Measure balance, then trust play.** Run times and long views catch obvious problems, but there is no target figure to copy. Uneven is fine if it is deliberate; tell Ken when it is.
- **Say what was invented**, so Ken can keep, change or drop it.

Before starting a map, ask: what would someone who knows this place notice first? What can happen here that couldn't on the earlier maps?

## Architecture

`config/*.yaml` (layout in Source units) -> `R/layout.R` (footprints, layout checks, VMF text, using primitives in `R/vmf.R`) -> `R/compile.R` (stock-asset check, `vbsp`/`vvis`/`vrad`, install) with `R/preview.R` drawing a top-down PNG. Everything generated goes in `output/` (not in Git), including a log per compiler.

A config with a `geo:` section is a real place. `read_layout()` hands it to `R/park.R`, which uses `R/geo.R` (download, layers, geometry) and returns the same structure as an arena config, plus `surfaces`, `width`/`depth` and `margin`. Before compiling, `R/routes.R` checks walking routes, run times and long views, and `R/climb.R` simulates stepping, crouching and climbing to confirm every playground `goal` can be reached.

A config with an `areas:` section is an indoor floor plan, read by `R/mall.R`: walkable areas are cut out of one solid building (where two overlap, the first listed wins), and shopfronts fill the free walls of `mall` areas automatically. Fittings (shelves, checkouts, kiosks, signs, the Myer upper floor) are drawn in `R/mall_fittings.R` and placed by `fittings:`.

A config with a `land:` section is a coastal map, read by `R/coast.R`: named land shapes (the first listed wins) become the ground, everything else is sea. Shores, house rows and boats are generated from lines; designs are in `R/coast_fittings.R`, falling back to `R/mall_fittings.R`.

The Jakarta map is also a `land:` config, without sea. `underground:` areas (car park, tunnels, stairs) are built by `R/dig.R`, all at one depth. `R/levels.R` is the walking check for maps with several storeys, `R/sight.R` tests what can be seen from a point in 3D, and the houses, gate, towers and walls are in `R/estate_fittings.R`.

A config with `storeys:` (also a `land:` one) is a ship: `R/ship_fittings.R` draws it, `level_routes()` times the routes and `output/<map>_decks.png` shows every deck. Coordinates in the YAML and the ship code are the ship's own: x from the bow (west) to the stern, heights above the quay.

A config with `water:` and no `land:` is open sea: `land_level` is only the height everything is measured from. `water: horizon: true` continues the sea to the horizon with a 1/16-scale copy, and `dry:` keeps the water out of rooms below the waterline. The ferry is drawn in `R/ferry_fittings.R`, reusing parts of `R/ship_fittings.R`.

- Ferry, Ken's brief: a bomb map. CTs start inside a helicopter on the upper deck, which is otherwise plain; lounge and shops on the top indoor level; an upper car deck overlooking a wider lower one, with cars, vans, trucks and containers; engine room and generators at the bottom. Ts start in inflatable boats by the bow and can only get aboard by ladders. Site A is among the cargo, site B in the engine room, about equally far for both teams. Both teams can use the lounge to get behind the other. `test-ferry.R` checks all of this, with the vehicles as obstacles.
- Moving cargo changes the run times a lot: one badly placed container cost the CTs five seconds to site A.
- Ken wants the ferry's car ramp to run straight onto an open lower deck (nothing in the lane at its foot), a ladder to the engine room at each end of it, and a black or charcoal helicopter.
- The game refuses a start position where a standing player's box even touches something solid, and says the team is full when none is left. Ken couldn't join the Ts on the ferry because of this; `blocked_starts()` now fails the build.
- Cruise ship, Ken's brief: four decks indoors (theatre, casino and restaurant at the bottom; standard cabins; first class; lounge and restaurant at the top), an open deck with the helipad at the very front, then bridge, pool, funnel and sports deck, a low winch deck in the bow, and an oversized atrium in the middle. No engine room. Little of the port.
- The east warehouse's roof is a sniper's place, asked for by Ken's family: a jump down from the back of the crane that must not hurt (so 710 high), or a long ladder from the quay. It may see the open deck, but no start, hostage or rescue zone (`test-cruise.R` checks); the tall back wall is there for that. The net goes down to the sea bed.
- CTs start on a platform half-way up, out of sight of the ship, and choose between the ramp down to the lobby and the crane to the sports deck. The bend in the boarding ramp is there on purpose: a straight one put them in the lobby as soon as the Ts.
- Timing Ken asked for (`test-cruise.R` checks): nobody meets in the first seconds; Ts are under the bridge a little before the CTs land on the sports deck, but not yet at the pool; Ts reach the hostages well ahead, so they can guard them instead of racing. Ken is happy with hostages towards the front.
- The bridge house has two doors on the open deck, to the helipad and to the pool. Ken wants the teams to be able to fight along that deck, several ways on and off the ship, and walkways along its sides.
- Only the hull, decks and warehouses are world brushes; rooms are detail. With rooms as world brushes, `vvis` didn't finish in five minutes.
- Two visible faces in one plane flicker and look half transparent. Ken found it at every floor of the stairwells, where the floor's edge was flush with the wall. End floors inside walls, not flush with them; `flicker()` finds such spots and `test-cruise.R` checks.
- Ken wants one unbroken ladder up the crane, with the landings beside it.
- Low walls to shoot over (platform, bow) carry a slim rail at 72, or hostages hop them. Keep anything 20-60 high (mooring posts, spools, planters) away from them, or it becomes a step.

- Jakarta: Ken's brief is the feel of `cs_militia` with the estate's look. Keep the main stairs as Ken asked: north, corner landing, then west. **Never write real addresses, house coordinates or the names of the streets round the house in this public repo.**
- The house has about 650 square metres of floor, near the militia house without its garage (695, measured from its BSP). Keep it near that.
- On 2026-12-31 Ken corrected the property from life: at the top of the main stairs the left side is an overlook with a railing, open to the study below, and the room is the next left. Carports stand south-west and east of the house and on their own in the north courtyard, with covered seating north-west and trees taller than the carport beside it. The land north of the house was stretched 260 units for this. Two unglazed sniper windows upstairs look into the courtyard.
- Hostages follow the game's walking map, which climbs about 64 and drops 200. Ken's own `.nav` file showed it leading them through windows and over railings, where they stuck. So windows are at most 40 high, railings top out at 72 with gaps to shoot through (`estate_rail()`), and open stair sides have banisters. `test-jakarta.R` walks every route with those limits and fails on any hop. Keep this for any `cs_` map.
- `k$door()` places a real door (47 x 108, `prop_door_rotating`), and it stays open once opened. Every outside doorway of the house and the service building has one; the garden gates stand open.
- Ken doesn't want a bridge between the mall and the houses. The walkway along the tower stops at the mall wall and players jump down to the street. Ken's replacement for the bridge is the fire escape below the sniper's window: climb out, go down, jump the street to the neighbour's flat roof, then a ladder to the house's roof terrace. `levels.R` doesn't model running jumps, so `test-jakarta.R` checks the gap instead.
- In `dig.R`, tunnel walls must never overlap: the compiler drops both faces where they share a plane, leaving a see-through slit (`test-jakarta.R` checks). The ground beside a way down has the same problem, so it is cut 4 units wider than the opening.
- Ken likes the upstairs hostages being led out over the roof: up the terrace stairs, through the gap in the west parapet, down onto the neighbour's roof and off its street side. Keep the rail between the terrace and the tiled south roof, and the roof a plain pyramid: Ken tried it open (the Ts saw too much of the CTs' way in) and with a wall along the ridge (2027-01-02), and had both undone. For that, things on the neighbour's roof are taller than 64 and its south edge is railed, or hostages would climb the tank or walk along garden walls. `test-jakarta.R` checks the way.
- The study hostages stand behind a tall divider in its south-west corner, out of sight of the windows, side by side so a player can use both from one spot (Ken found single file awkward). The sniper windows upstairs run from 30 to 72 above the floor: Ken wants the top at head height, and the sill low so people close to the back of the house can be shot.
- The neighbour's roof leads only to the house's roof terrace: Ken had the upstairs door there removed because it led straight to the hostages. The mall's east wall has one gate, the northern one.
- Ken had the tunnel into the house removed; the only tunnel comes up in the service building behind the back gate. Don't add it back.
- Leafy props are much wider than their `radius` (`tree_small` reaches 200, `bushgreenbig` 88) and grow through walls into rooms. Keep them that far from buildings people can enter.
- The sniper's room in the Prime Tower is meant to be limited: most of the roof terrace and a little of upstairs, but no hostages, ground floor or CT start. `test-jakarta.R` checks this.
- Many small stock props (mugs, pictures, lamps, boxes) are refused as `prop_static`; the build stops and names them. Add them to `standing_models` in `R/layout.R`.
- In R, `f$up` also matches `upper`: read optional settings with `f[["up"]]`. That once lifted the harbour cafe off the ground.
- `parapet:` on an `apartments` fitting runs a wall round its roof in the building's own colour (46 high, which Ken calls perfect: hides a ducking player, a standing one shoots over). `open` leaves gaps (ladders, the way onto the next roof), `glass` fills a gap with breakable glass under a slim top rail (steel rails got in the way of crouched snipers); line them up with the windows. It replaced loose stone blocks, which Ken found awkward: cover should look like part of the building.
- `railings:` draws low handrails just inside a quay, opening by itself at each gangway and at the ends of the bridge. Boats need a clear channel between the breakwaters and under the bridge, so the sides facing it are `quay` walls: `rocks` banks reach 155 out and block it (`test-harbour.R` checks). Ken saw bots fall in and get stuck without them. `ladders` on an `apartments` fitting leads to its roof. Ken is happy for the lookout roof to be strong, but it must not see the T start, which is why the Ts start behind the tall boat shed (`test-harbour.R` checks). Keep the way for cars clear from Quay Boulevard through the plaza and along the pier (also checked). The restaurant and its dining areas stand on a `terrace` 1.5 m up, as they do in real life; things on it take `up: 60` (fittings) or `z: 60` (props). The ground behind it stays at that height right to the rocks (`raise` and `lawn` on a shore), with no rail: Ken says diners can walk straight to the sea, so don't fence it. Keep its tables small, with room to run past.
- To stop sniping across the marina at ground level, Ken had large vehicles parked lengthways at the plaza end of the pier and big yachts (`type: boat`, `coast_yacht()`) put on the outer side of the third jetty. Don't swap them for small ones. Ken also asked for a ladder up a house (`ladders` on a house row) and a car to jump from onto another house's roof; neither roof sees the T start.
- A ladder's climbable part must stick out further than its rails, rungs and anything beside it, or players can't touch it. Ken found one that only looked right; `blocked_ladders()` now fails the build.
- `barriers:` draws rows of low blocks inside a shoreline. Ken wants them along the marina side of both breakwaters (58 high) and nothing across the path there. `fence: 50` on a house row makes its side fences jumpable.
- Harbour outlines were traced by hand from `data/raw/wyndham_harbour_osm.json` into the config and squeezed (streets about a quarter of real length, houses and boats full size). `frame: pier` measures along and across the pier.
- Harbour shores have the land on the left of the direction of travel. The sea is kept deep so bots don't try to walk through it; the beach and the boat ramp are the ways out.
- `cfg$walkable` tells the route check where the sea is. Jetties, gangways and the bridge count as walkable decks.
- Ken's rules for the shopping centre: 150 x 100 m, keep all main corridors, small shops are fronts nobody can enter, big stores (Big W, Coles, Kmart, Myer, Rebel, Salon, Uniqlo) can be entered.
- The mall was reworked on 2026-12-30 at Ken's request: corridors about 8 m wide and 9 m high, Big W reduced to closed fronts at the end of its two hallways, and three skybridges (Rebel to Salon to Uniqlo, and Coles to Kmart). Each big store has its own `brand` colour round the walls; keep them different. Ken hasn't played this version yet.
- `bridge` fitting = skybridge: it needs a passage area at each end, whose lower part it fills in. `mezzanine` takes `style: mirror` to put the escalator at the other end, `flat` for none, and `open: [from, to]` for a gap in the railing where another floor joins on.
- Fittings hang on walls with angle 0 facing south, 90 east, 180 north, 270 west.
- Shop corners are rounded to whole units, so on slanted walls a shop's `opening` reaches 3 units into the mall. Without that, a sliver of wall hides the whole front (`test-mall.R` checks).
- Indoor lighting is far more sensitive than outdoors: brightness is set per kind of area, with `bright` on an area to override. `cs_office` was the reference.
- `data/raw/` is the untouched OpenStreetMap reply. `data/*.gpkg` is built from it once and never overwritten, so hand edits survive; delete it to rebuild.
- In park configs, `at` is in real park metres (screenshot up = +y) and is scaled; sizes are in Source units and are not.
- Compass on the park map: +y is east (bridge, bomb site B), -y west (playground, bomb site A), -x north (high path, CT spawn), +x south (T spawn). Ken uses real compass directions.
- Hills come from a surveyed height grid (`data/raw/*_heights.tif`). `cfg$ground(xy)` gives ground height in units; everything placed on the map must use it. Every ground triangle is its own sloped brush (`ground_piece()`).
- Changing `radius_m` needs `data/raw/*` and the `.gpkg` deleted so they are fetched again.
- Play structures are drawn in `R/playground.R` with `kit()` in local units; `config` only places them (`playground:`). Give every new level or crawl space a `k$goal()` so `climb_report()` checks it. They stand on level pads (`play_pads`) cut into the hill.
- Park buildings (toilets, maintenance) are drawn in `R/buildings.R` with the same kit and placed by `park_buildings:`. The kit also has `k$prop()`, `k$decal()` and `k$light()`. Give every room two ways out.
- The shopping centre's tightest engine limit is vertexes (86% of 65,536). Adding much more shelf stock or lettering could hit it.
- `cfg$ground()` is the survey; `cfg$surface()` is the ground as built (flat triangles). On steep banks they differ by up to a metre, so anything standing on the finished ground (props, stairs, rails) must use `surface`, or it floats.
- `steps`, `rails`, `hedges`, `gum_trees`, `check_spots` and `bridge: hole` hold Ken's marked-up requests. To read a marked-up plan, align it with `output/<map>.png` and compare pixels rather than judging by eye. Hedge planting stops short of its outline; use `also_at` to add mounds that close gaps at a fence or path.
- Ken doesn't want invisible barriers. Limit play with things you can see: edge fence, thickets (`thicket:`, solid leafy mounds), concrete wall at the bridge end. `tests/test-park.R` fails on `toolsplayerclip`.
- The path along the south edge is a deliberate covered route for the Ts; keep it clear.
- `cs_` maps have `hostages:` and `rescue:` instead of `bomb_sites:`; the game picks its rules from those entities, and the name prefix must match. Hostages are also climb-check goals. `route_report()` adds a `rescue` row (the walk back).
- Park `play_pads` must not overlap at full strength (centre distance less than both radii), or the ground drops to zero there.
- Park balance: CTs reach both sites 1.5-4 seconds before the Ts, and leafy banks keep the starts out of each other's sight (`test-park.R` checks). The CTs' hill is 5 m above the Ts, so the thicket is about 190 high with no gap in front of the T start: Ken saw everyone shot within seconds when it was lower. Don't reopen that trail. Ken doesn't want the oval, main paths or major features changed.
- A raised bomb site comes with its structure: `k$site()` in the kit makes the plant zone, and `trim_under()` clears hedge mounds beneath it. Site B is the `hedge_top` design. `k$jump()` marks blocks that must be jumped onto (up to 40), so `climb_report()` allows for it.
- `fence: extensions`, `bridge: rail_gap` and `signs` hold other marked-up requests.
- `extra_playgrounds`, `extra_tracks` and `remove_paths` hold Ken's drawn changes to the real layout, in park metres. A pad's `level_at` borrows the height of another spot; use it (and `blend`) when a terrace on a slope makes the ground too steep.
- Ground is one jigsaw with shared corners (`jigsaw()`). Don't stack thin ground layers: the covered ground goes black and leaves dark lines along edges. `merge_corners()` removes needle-thin slivers, which make `vbsp` fail with "bounds out of range" / "HashVec".
- Never use `on`/`off`/`yes`/`no` as YAML keys; they parse as booleans. So do bare `n` and `y`, which once cost the harbour its north doors: write `"n"`. Use `enabled`. `check_keys()` rejects unknown settings.
- Trees: only the `de_inferno` ones are green and leafy. HL2 `props_foliage` trees are nearly bare and `cs_militia` ones are orange.
- Changes to shared code must leave the `de_testarena` VMF unchanged unless intended.
- Map changes belong in the YAML, not in R code.
- Map building is R; everything to do with the server and bots is Python (standard library only). The server opens its own console window, so it must be started without one (hidden), which Python can do and `processx` can't.
- `{targets}` is deliberately deferred until builds get slow.

## Game and engine behaviour

- CS:S path is in `css_dir()` and `playtest.py`; override both with the `CSS_DIR` environment variable.
- The compilers can exit 0 on a bad map, so `log_problems()` scans their logs. Extend that pattern when a new failure slips through.
- Bot navigation (`.nav`) describes one layout, so it must be remade whenever the BSP changes: `python botmap.py <map>`. The game's own version never includes ladders (bots then never climb) and explores only from the first Terrorist start (on the ferry, one boat). `botmap.py` runs the game's generator from several spots, joins the results and writes in the ladders; `navmesh.py` reads and writes the file. `install_map()` copies the result if it is newer than the BSP and otherwise deletes the old one.
- If Ken's game has already made a `.nav` for the same BSP, `botmap.py` starts from it, which saves the long sight-line analysis.
- Bots step off a ladder forwards or sideways, never backwards: put the gap in a hatch's rail on the ladder's own side. Four bots jam on one ladder, so the ferry's side doors have two each.
- Bots can't swim; they sink and hold up the round. `water: drown:` makes deep water deadly, and the ferry's boats have a rail on the seaward side.
- A Steam update removed `srcds_win64.exe` on 2026-12-29. `srcds.cs` replaces it: a small launcher for the `dedicated.dll` the game still ships. `botserver.py` compiles it and runs a hidden local server from `output/server`, which links to the game's files and keeps its own maps and logs, so it can run while Ken plays. That folder contains links into the game: never delete it recursively. Scripts in its `cstrike/custom/*/scripts/vscripts` can report where bots are (`script` over RCON), and `host_timescale 5` speeds matches up.
- Generating navigation resets `bot_quota` to 0, and empty servers hibernate, so bot settings are sent over RCON after startup.
- `logaddress_add` (UDP logs) received nothing here, so each server logs to its own folder, which is removed afterwards.
- Stock vehicle bodies are hollow and need a separate glass model; `vehicle_glass` in `R/layout.R` adds it. Add an entry when using a new vehicle.

## VMF geometry rules

- Scale: 1 unit = 1 inch (39.37 units per metre).
- Brushes must be convex, so split concave footprints. Snap vertices to integers.
- Each brush side's `plane` is three points in clockwise order viewed from outside the solid.
- Buildings can all be extruded prisms: with a counter-clockwise footprint, the top uses points 3,2,1, the bottom 1,2,3, and each wall edge i→j uses (i,bottom) (i,top) (j,top). This compiled correctly for boxes and a rotated hexagon.
- Solid world brushes must fully seal the map (`TOOLS/TOOLSSKYBOX` for walls and ceiling outdoors). Treat any leak reported by `vbsp` as a build failure.
- Compiling cleanly doesn't prove a map works; run `playtest.py` too.
- `vbsp` silently deleted the visible top of about 2% of jigsaw ground pieces (they look like pits). Maps with `surfaces` are compiled with `-nocsg -notjunc`, and `missing_ground()` reads the BSP and fails the build if any top is missing. Without CSG, faces overlapping in one plane flicker, so offset them by half a unit.
- Compiler planes are the tightest limit on the park (about 90% of 65,536). Adding many more ground pieces or play parts could hit it.
- Only buildings are world brushes. Screens and crates are `func_detail`, so they don't block visibility calculations.
