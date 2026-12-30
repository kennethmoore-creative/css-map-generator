"""Run bot-only matches on hidden, local-only CS:S servers and summarise them.

    python playtest.py [map] [--seconds 45] [--servers 4] [--bots 10]

Standard library only. The map must already be installed by build.R.
"""
import argparse
import os
import re
import secrets
import shutil
import socket
import struct
import subprocess
import sys
import time
from pathlib import Path

CSS = Path(os.environ.get(
    "CSS_DIR", "C:/Program Files (x86)/Steam/steamapps/common/Counter-Strike Source"))


class Server:
    def __init__(self, map_name, port):
        self.port, self.password, self.lines = port, secrets.token_hex(8), []
        # A private log folder per server, removed again by collect_log()
        self.log_dir = f"playtest_{secrets.token_hex(6)}"
        args = ["-console", "-game", "cstrike", "-insecure", "-nomaster",
                "-ip", "127.0.0.1", "-port", port, "+sv_lan", 1, "+maxplayers", 20,
                "+rcon_password", self.password, "+sv_logsdir", self.log_dir,
                "+sv_logflush", 1, "+map", map_name]
        self.proc = subprocess.Popen(
            [str(CSS / "srcds_win64.exe"), *map(str, args)], cwd=CSS,
            creationflags=subprocess.CREATE_NO_WINDOW)
        self.rcon_socket = None

    def connect(self, timeout=30):
        end = time.time() + timeout
        while time.time() < end:
            if self.proc.poll() is not None:
                raise RuntimeError(f"server on port {self.port} quit during startup")
            try:
                self.rcon_socket = socket.create_connection(("127.0.0.1", self.port), 5)
                break
            except OSError:
                time.sleep(0.5)
        else:
            raise RuntimeError(f"server on port {self.port} never accepted commands")
        self._send(3, self.password)
        while True:
            request, kind, _ = self._receive()
            if kind == 2:
                if request == -1:
                    raise RuntimeError("server rejected the command password")
                return

    def _send(self, kind, text):
        body = struct.pack("<ii", 1, kind) + text.encode() + b"\0\0"
        self.rcon_socket.sendall(struct.pack("<i", len(body)) + body)

    def _receive(self):
        def exactly(n):
            data = b""
            while len(data) < n:
                part = self.rcon_socket.recv(n - len(data))
                if not part:
                    raise RuntimeError("server closed the command connection")
                data += part
            return data
        body = exactly(struct.unpack("<i", exactly(4))[0])
        return (*struct.unpack_from("<ii", body), body[8:-2].decode(errors="replace"))

    def command(self, text):
        self._send(2, text)
        return self._receive()[2]

    def collect_log(self):
        folder = CSS / "cstrike" / self.log_dir
        for f in sorted(folder.glob("*.log")):
            self.lines += f.read_text(errors="replace").splitlines()
        shutil.rmtree(folder, ignore_errors=True)

    def start_match(self, bots):
        for c in ("log on", "tf_allow_server_hibernation 0", "sv_hibernate_when_empty 0",
                  "mp_freezetime 0", "mp_autoteambalance 0",
                  "bot_join_after_player 0", f"bot_quota {bots}"):
            self.command(c)

    def stop(self):
        if self.proc.poll() is None:
            self.proc.kill()
            self.proc.wait()


def generate_navigation(map_name, nav):
    """The first bot to join a map without navigation makes the game build it."""
    server = Server(map_name, 27115)
    try:
        server.connect()
        server.start_match(2)
        end = time.time() + 60
        while not nav.exists():
            if time.time() > end:
                raise RuntimeError("the game did not generate bot navigation")
            time.sleep(0.5)
        time.sleep(1)
    finally:
        server.stop()
        server.collect_log()
    print("Generated bot navigation")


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
    if not (CSS / "srcds_win64.exe").exists():
        sys.exit("srcds_win64.exe is missing: this CS:S install has no dedicated server "
                 "(a Steam update removed it on 2026-12-29), so bot matches can't run")
    if not bsp.with_suffix(".nav").exists():
        generate_navigation(a.map, bsp.with_suffix(".nav"))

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
