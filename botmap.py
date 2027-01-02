"""Build a map's bot navigation (.nav), ladders included, and install it beside the map.

    python botmap.py de_ferry [--no-install]

The game does this itself on first load, but badly for these maps: it never records ladders, so bots
don't climb, and it explores from the first Terrorist start only, so places cut off from there are
missing altogether. This runs the game's own generator from several spots, joins the results, then adds
the ladders. The first run includes the game's own analysis (hiding places, what can be seen from
where), which takes minutes; the rest only fill gaps, so they skip it.
"""
import argparse
import re
import shutil
import struct
import sys
import time

import botserver
from botserver import CSS, ROOT, Server
from navmesh import DOWN, EAST, NORTH, SOUTH, UP, WEST, Nav

FACING = {NORTH: (0, -1), EAST: (1, 0), SOUTH: (0, 1), WEST: (-1, 0)}
SOLID = 0x1 | 0x2 | 0x8 | 0x10000 | 0x4000  # what stops a player
LADDER = 0x20000000


class Bsp:
    """Solid brushes, ladders and people's start positions from a compiled map."""

    def __init__(self, path):
        b = self.raw = path.read_bytes()
        lump = lambda i: struct.unpack_from("<ii", b, 8 + 16 * i)
        def rows(i, fmt):
            at, n = lump(i)
            return list(struct.iter_unpack(fmt, b[at:at + n]))
        at, n = lump(0)
        self.text = b[at:at + n].split(b"\0")[0].decode("latin1")
        planes, sides = rows(1, "<4fi"), rows(19, "<Hhhh")
        models = rows(14, "<9f3i")
        ents = [dict(re.findall(r'"([^"]*)" "([^"]*)"', e)) for e in re.findall(r"\{(.*?)\}", self.text, re.S)]
        self.starts = [(e["classname"], tuple(map(float, e["origin"].split()))) for e in ents if e.get("classname", "").startswith("info_player_")]
        self.zones = []
        for e in ents:
            if e.get("classname") in ("func_bomb_target", "func_hostage_rescue") and e.get("model", "")[:1] == "*":
                m = models[int(e["model"][1:])]
                self.zones.append((m[:3], m[3:6]))  # opposite corners; on a hill they start far below the ground
        self.held = [tuple(map(float, e["origin"].split())) for e in ents if e.get("classname") == "hostage_entity"]
        water = [b for b in rows(18, "<3i") if b[2] & 0x20]
        self.sea = max((q[3] for f, n, _ in water for s in sides[f:f + n] for q in [planes[s[0]]] if q[2] == 1), default=-1e9)
        triggers = self._trigger_info(rows, b, lump)
        self.brushes, self.ladders = [], []
        for first, count, contents in rows(18, "<3i"):
            s = sides[first:first + count]
            if any(x[1] >= 0 and x[1] in triggers for x in s) and not contents & LADDER:
                continue
            p = [planes[x[0]] for x in s]
            box = [max((-q[3] for q in p if q[i] == -1), default=None) for i in range(3)], [min((q[3] for q in p if q[i] == 1), default=None) for i in range(3)]
            if None in box[0] + box[1]:
                continue
            if contents & LADDER:
                self.ladders.append((*box[0], *box[1]))
            elif contents & SOLID:
                self.brushes.append((box[0], box[1], p))

    @staticmethod
    def _trigger_info(rows, b, lump):
        names, table = lump(43)[0], [x[0] for x in rows(44, "<i")]
        data = [x[3] for x in rows(2, "<3f5i")]
        name = lambda i: b[names + table[data[i]]:][:64].split(b"\0")[0].lower()
        return {i for i, x in enumerate(rows(6, "<16fii")) if b"trigger" in name(x[17])}

    def solid(self, x, y, z, half=0, high=0):
        """Is a box standing on this point inside anything?"""
        for lo, hi, planes in self.brushes:
            if x + half <= lo[0] or x - half >= hi[0] or y + half <= lo[1] or y - half >= hi[1] or z + high <= lo[2] or z >= hi[2]:
                continue
            if all(p[0] * x + p[1] * y + p[2] * (z + high / 2) - p[3] < abs(p[0]) * half + abs(p[1]) * half + abs(p[2]) * high / 2 for p in planes):
                return True
        return False

    def floor(self, x, y, z, below=24):
        """Height of the ground just under a point, or None."""
        for d in range(0, below + 1, 2):
            if self.solid(x, y, z - d, 1, 1):
                return z - d + 1
        return None

    def with_start(self, spot, path):
        """A copy whose first Terrorist start is somewhere else: the generator begins there."""
        m = re.search(r'\{[^{}]*"info_player_terrorist"[^{}]*\}', self.text)
        new = re.sub(r'"origin" "[^"]*"', '"origin" "%.0f %.0f %.0f"' % spot, m[0])
        text = (self.text[:m.start()] + new + self.text[m.end():]).encode("latin1") + b"\0"
        b = bytearray(self.raw)
        b += b"\0" * (-len(b) % 4)
        struct.pack_into("<ii", b, 8, len(b), len(text))
        path.write_bytes(bytes(b) + text)


def joined(boxes):
    """Ladder pieces stacked one on another are one ladder to a climber."""
    boxes = sorted(boxes)
    out = []
    for b in sorted(boxes, key=lambda b: b[2]):
        for o in out:
            if all(abs(o[i] - b[i]) < 3 for i in (0, 1, 3, 4)) and b[2] <= o[5] + 4:
                o[5] = max(o[5], b[5])
                break
        else:
            out.append(list(b))
    return out


def describe(bsp, box):
    """Which way a ladder faces, and where people stand at each end."""
    x0, y0, z0, x1, y1, z1 = box
    cx, cy = (x0 + x1) / 2, (y0 + y1) / 2
    thin_x = x1 - x0 < y1 - y0
    best = None
    for d in ((EAST, WEST) if thin_x else (NORTH, SOUTH)):
        nx, ny = FACING[d]
        out = (x1 - x0 if thin_x else y1 - y0) / 2
        # The open side has room for a body most of the way up
        room = sum(not bsp.solid(cx + nx * (out + 18), cy + ny * (out + 18), z0 + (z1 - z0) * t / 8, 15, 20) for t in range(1, 8))
        # and you step off it over the other side, on to a floor
        floor = lambda k: any(bsp.floor(cx + k * nx * (out + e), cy + k * ny * (out + e), z1 + 20, 40) is not None for e in (20, 32))
        room += 8 * (floor(-1) and not floor(1))
        if best is None or room > best[0]:
            best = (room, d, nx, ny, out)
    _, d, nx, ny, out = best
    face = (cx + nx * out, cy + ny * out)
    return dict(box=box, dir=d, n=(nx, ny), face=face, width=(y1 - y0 if thin_x else x1 - x0), z0=z0, z1=z1,
                foot=(face[0] + nx * 20, face[1] + ny * 20, z0 + 8))


def generate(name, bsp, spots, port, full=False):
    """Run the game's generator once for each spot, two servers at a time. Returns navigation files."""
    maps, done = ROOT / "cstrike/maps", []
    for i in range(0, len(spots), 2):
        batch = []
        try:
            for j, spot in enumerate(spots[i:i + 2]):
                tmp = f"{name}_{i + j}_{int(time.time()) % 10000}"
                bsp.with_start(spot, maps / f"{tmp}.bsp")
                s = Server(tmp, port + j)
                batch.append((s, maps / f"{tmp}.nav", maps / f"{tmp}.bsp"))
                s.connect()
                s.start_match(1, "sv_cheats 1", f"nav_quicksave {int(not full)}", "nav_generate")
            end = time.time() + (3600 if full else 540)
            for s, nav, _ in batch:
                while not nav.exists():
                    # Save as soon as the ground is known, before the slow part
                    if not full and "Computing mesh visibility" in s.console.read_text(errors="replace"):
                        s.command("nav_save")
                    if time.time() > end or s.proc.poll() is not None:
                        raise RuntimeError(f"the game did not generate navigation from {spots[i]}")
                    time.sleep(0.5)
                time.sleep(1)
                done.append(Nav(nav))
        finally:
            for s, nav, copy in batch:
                s.stop()
                s.collect_log()
                nav.unlink(missing_ok=True)
                copy.unlink(missing_ok=True)
    return done


def at(nav, x, y, z, reach=0, up=30, down=40):
    """The area at a point (or nearest, within reach)."""
    best = None
    for a in nav.areas.values():
        x0, y0, _, x1, y1, _ = a["box"][:6]
        dx, dy = max(x0 - x, 0, x - x1), max(y0 - y, 0, y - y1)
        if dx > reach or dy > reach:
            continue
        h = nav.height(a, x, y)
        if z - down <= h <= z + up:
            score = (dx * dx + dy * dy) ** 0.5 + abs(h - z) * 0.5
            if best is None or score < best[0]:
                best = (score, a)
    return best and best[1]


def merge(base, extra):
    """Add the areas of another run that the first one lacks, linked up where they meet."""
    same, new = {}, []
    for a in extra.areas.values():
        x0, y0, z0, x1, y1, z1 = a["box"][:6]
        cx, cy = (x0 + x1) / 2, (y0 + y1) / 2
        there = at(base, cx, cy, extra.height(a, cx, cy), 0, 20, 20)
        if there:
            same[a["id"]] = there["id"]
        else:
            new.append(a)
    top = max(base.areas, default=0)
    for i, a in enumerate(new, 1):
        same[a["id"]] = top + i
    for a in new:
        a["links"] = [sorted({same[t] for t in l} - {same[a["id"]]}) for l in a["links"]]
    for a in extra.areas.values():  # ways from known ground on to the new
        if a in new:
            continue
        for d, l in enumerate(a["links"]):
            for t in l:
                if same[t] > top and same[t] not in base.areas[same[a["id"]]]["links"][d]:
                    base.areas[same[a["id"]]]["links"][d].append(same[t])
    for a in new:
        a["id"] = same[a["id"]]
        base.areas[a["id"]] = a
    return len(new)


def landings(bsp, l):
    """Places to step off at the top: ahead, to each side, or behind (out of a hatch)."""
    (nx, ny), (fx, fy), z = l["n"], l["face"], l["z1"]
    sx, sy = -ny, nx
    out = {}
    for key, ways in (("forward", [(-nx, -ny, d) for d in (28, 40, 56)]), ("left", [(sx, sy, d) for d in (36, 48)]),
                      ("right", [(-sx, -sy, d) for d in (36, 48)]), ("behind", [(nx, ny, d) for d in (48, 64, 84)])):
        for dx, dy, d in ways:
            x, y = fx + dx * d, fy + dy * d
            f = bsp.floor(x, y, z + 20, 60)
            clear = not any(bsp.solid(fx + dx * e, fy + dy * e, z + 20, 8, 40) for e in range(8, d, 8))  # no rail in the way
            if clear and f is not None and not bsp.solid(x, y, f + 1, 14, 60):
                out[key] = (x, y, f)
                break
    if "forward" in out:
        out.pop("behind", None)  # bots can't step off backwards, and get muddled if given both
    return out


def add_ladder(nav, l, tops):
    """Write one ladder. Returns what it joins, or None if an end has no ground the bots know."""
    foot = at(nav, *l["foot"], 40)
    ends = {k: at(nav, *p, 30) for k, p in tops.items()}
    ends = {k: a for k, a in ends.items() if a and a is not foot}
    if not foot or not ends:
        return None
    i = len(nav.ladders) + 1
    nx, ny = l["n"]
    # Left and right are a climber's, who looks at the wall
    nav.ladders.append(dict(id=i, width=l["width"], top=(*l["face"], l["z1"]), bottom=(*l["face"], l["z0"]), length=l["z1"] - l["z0"], dir=l["dir"],
                            foot=foot["id"], **{k: ends[k]["id"] if k in ends else 0 for k in ("forward", "left", "right", "behind")}))
    foot["ladders"][UP].append(i)
    for a in {a["id"]: a for a in ends.values()}.values():
        a["ladders"][DOWN].append(i)
    return foot, ends


def reachable(nav, start):
    """Areas a bot can get to from one area, by foot, drop or ladder."""
    seen, todo = {start}, [start]
    ladders = {l["id"]: l for l in nav.ladders}
    while todo:
        a = nav.areas[todo.pop()]
        ways = [t for l in a["links"] for t in l]
        ways += [ladders[i][k] for i in a["ladders"][UP] for k in ("forward", "left", "right")]
        ways += [ladders[i]["foot"] for i in a["ladders"][DOWN]]
        for t in ways:
            if t in nav.areas and t not in seen:
                seen.add(t)
                todo.append(t)
    return seen


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("map")
    ap.add_argument("--no-install", action="store_true")
    ap.add_argument("--no-analyse", action="store_true", help="quicker, for checking ladders only: bots won't know hiding places")
    ap.add_argument("--fresh", action="store_true", help="ignore a file the game has already made")
    ap.add_argument("--port", type=int, default=27300, help="change it to do two maps at once")
    a = ap.parse_args()
    path = botserver.REPO / "output" / f"{a.map}.bsp"
    botserver.prepare()
    bsp = Bsp(path)
    ladders = [describe(bsp, b) for b in joined(bsp.ladders)]
    tops = [landings(bsp, l) for l in ladders]
    print(f"{len(bsp.starts)} starts, {len(ladders)} ladders")

    # Everywhere that must be covered; begin with people's starts, then whatever is still missing
    want = [("T start" if "counter" not in c else "CT start", p) for c, p in bsp.starts]
    want += [("hostage", p) for p in bsp.held]
    for i, (l, t) in enumerate(zip(ladders, tops)):
        want += [(f"foot of ladder {i}", l["foot"])] + [(f"top of ladder {i}, {k}", p) for k, p in t.items()]
    first = [next(p for c, p in bsp.starts if "counter" in c)]
    nav, tried = None, []
    made = CSS / "cstrike/maps" / f"{a.map}.nav"  # the game's own, if it has loaded this very map: saves the long analysis
    if made.exists() and not a.fresh:
        old = Nav(made)
        if old.bsp_size == path.stat().st_size and old.analysed and not old.ladders and len(old.areas) > 200:
            nav = old
            print(f"Starting from the game's own file: {len(nav.areas)} areas")
    for _ in range(8):
        if nav is None:
            spots = first
        else:
            spots = []
            for what, p in want:
                if not at(nav, *p, 30, 40, 80) and all(abs(p[0] - q[0]) + abs(p[1] - q[1]) + abs(p[2] - q[2]) > 150 for q in spots) and p not in tried:
                    spots.append(p)
            spots = sorted(spots, key=lambda p: -p[2])[:2]  # high places first: they lead down to others
        if not spots:
            break
        tried += spots
        print("Exploring from", "; ".join("%.0f, %.0f, %.0f" % p for p in spots), flush=True)
        for n in generate(a.map, bsp, [(p[0], p[1], p[2] + 12) for p in spots], a.port, nav is None and not a.no_analyse):
            added = len(n.areas) if nav is None else merge(nav, n)
            nav = nav or n
            print(f"  {added} areas more, {len(nav.areas)} in all", flush=True)

    bad = []
    for i, (l, t) in enumerate(zip(ladders, tops)):
        joins = add_ladder(nav, l, t)
        where = "ladder at %.0f, %.0f from %.0f to %.0f" % (*l["face"], l["z0"], l["z1"])
        print(" ", where, "- joined to", ", ".join(joins[1]) if joins else "NOTHING")
        if not joins and l["z0"] > bsp.sea - 20:  # ladders out of the sea are for swimmers; bots don't swim
            bad.append(where)
    goals = [[q] if (q := at(nav, *p, 60, 60, 80)) else [] for p in bsp.held]  # any one of these areas will do
    for lo, hi in bsp.zones:
        middle = ((lo[0] + hi[0]) / 2, (lo[1] + hi[1]) / 2)
        inside = [q for q in nav.areas.values() if q["box"][0] < hi[0] and q["box"][3] > lo[0] and q["box"][1] < hi[1] and q["box"][4] > lo[1]
                  and lo[2] - 20 < nav.height(q, *middle) < hi[2]]
        goals.append(inside)
        if not inside:
            bad.append("no bot ground at the objective at %.0f, %.0f" % middle)
    for what, p in want[:len(bsp.starts) + len(bsp.held)]:
        if not at(nav, *p, 40, 40, 80):
            bad.append("no bot ground at the %s at %.0f, %.0f, %.0f" % (what, *p))
    for c, p in bsp.starts:
        s = at(nav, *p, 40, 40, 80)
        if s:
            r = reachable(nav, s["id"])
            for g in goals:
                if g and not any(q["id"] in r for q in g):
                    bad.append("%s at %.0f, %.0f can't reach the objective at %.0f, %.0f" % (c, *p[:2], *g[0]["box"][:2]))
    print("\n".join(["Problems:"] + sorted(set(bad))) if bad else "Every start reaches every objective, and every ladder is joined")
    out = path.with_suffix(".nav")
    nav.save(out, path.stat().st_size)
    if not a.no_install:
        game = CSS / "cstrike/maps"
        if (game / path.name).read_bytes() != path.read_bytes():
            sys.exit(f"{path.name} in the game is another version; run build.R first")
        shutil.copy2(out, game / out.name)
        print("Installed", out.name)


if __name__ == "__main__":
    main()
