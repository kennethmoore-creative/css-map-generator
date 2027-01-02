"""Run bot-only matches on hidden, local-only CS:S servers and summarise them.

    python playtest.py [map] [--seconds 45] [--servers 4] [--bots 10]

Standard library only. The map must already be installed by build.R, with navigation from botmap.py.
"""
import argparse
import re
import shutil
import sys
import time
from pathlib import Path

import botserver
from botserver import CSS, ROOT, Server


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("map", nargs="?", default="de_testarena")
    ap.add_argument("--seconds", type=float, default=45)
    ap.add_argument("--servers", type=int, default=4)
    ap.add_argument("--bots", type=int, default=10)
    a = ap.parse_args()

    bsp = CSS / "cstrike/maps" / f"{a.map}.bsp"
    if not bsp.exists():
        sys.exit(f"{a.map} is not installed; run build.R first")
    nav = bsp.with_suffix(".nav")
    if not nav.exists():
        sys.exit(f"bots have no navigation; run: python botmap.py {a.map}")
    botserver.prepare()
    for f in (bsp, nav):
        shutil.copy2(f, ROOT / "cstrike/maps")

    servers = []
    try:
        for i in range(a.servers):
            servers.append(Server(a.map, 27116 + i))
        for s in servers:
            s.connect()
            s.start_match(a.bots)
        time.sleep(a.seconds)
        alive = sum(s.proc.poll() is None for s in servers)
    finally:
        for s in servers:
            s.stop()
            s.collect_log()

    out = Path(__file__).parent / "output"
    out.mkdir(exist_ok=True)
    lines = [f"[{s.port}] {x}" for s in servers for x in s.lines]
    (out / f"{a.map}_playtest.log").write_text("\n".join(lines) + "\n", encoding="utf8")

    def n(pattern):
        return sum(bool(re.search(pattern, x)) for x in lines)
    kills = n('" killed "')
    print(f"Servers still running at the end: {alive} of {len(servers)}")
    for label, value in (
            ("Bots joined", n("entered the game")), ("Kills", kills),
            ("Bomb plants", n("Planted_The_Bomb")), ("Bomb defuses", n("Defused_The_Bomb")),
            ("Bombs exploded", n('triggered "Target_Bombed"')),
            ("T round wins", n('Team "TERRORIST" triggered "(Target_Bombed|Terrorists_Win)"')),
            ("CT round wins", n('Team "CT" triggered "(CTs_Win|Bomb_Defused|Target_Saved)"'))):
        print(f"{label:22}{value}")
    if alive < len(servers) or not kills:
        sys.exit("FAILED: a server died or the bots never fought")


if __name__ == "__main__":
    main()
