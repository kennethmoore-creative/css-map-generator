"""A hidden, local-only CS:S server that can't touch the installed game.

It runs from output/server: the big read-only game files are linked, and everything a server
writes (maps, logs, settings) is its own copy. Standard library only, Windows only.
"""
import os
import re
import secrets
import shutil
import socket
import struct
import subprocess
import time
from pathlib import Path

import _winapi
import ctypes
from ctypes import wintypes

CSS = Path(os.environ.get(
    "CSS_DIR", "C:/Program Files (x86)/Steam/steamapps/common/Counter-Strike Source"))
REPO = Path(__file__).resolve().parent
ROOT = REPO / "output" / "server"
COMPILER = Path(os.environ.get("WINDIR", "C:/Windows")) / "Microsoft.NET/Framework64/v4.0.30319/csc.exe"


def prepare():
    """Make the server folder, once. Delete its links with rmdir, never with a recursive delete."""
    mod = ROOT / "cstrike"
    (mod / "maps").mkdir(parents=True, exist_ok=True)
    link = lambda a, b: b.exists() or _winapi.CreateJunction(str(a), str(b))
    for d in ("bin", "hl2", "platform"):
        link(CSS / d, ROOT / d)
    for a in (CSS / "cstrike").iterdir():
        b = mod / a.name
        if a.is_dir():
            if a.name in ("bin", "resource", "scripts", "materials", "models", "sound"):
                link(a, b)
            elif a.name == "cfg" and not b.exists():
                shutil.copytree(a, b)
        elif a.suffix == ".vpk" and not (b.exists() and b.samefile(a)):
            b.unlink(missing_ok=True)
            os.link(a, b)
        elif a.suffix in (".txt", ".inf") and not b.exists():
            shutil.copy2(a, b)
    shutil.copy2(CSS / "steam_appid.txt", ROOT)
    exe = ROOT / "srcds_win64.exe"
    if not exe.exists():
        subprocess.run([str(COMPILER), "-nologo", "-target:winexe", "-platform:x64", f"-out:{exe}", str(REPO / "srcds.cs")], check=True)


def _die_with_us():
    """A Windows job that ends its servers if this program is stopped, so none are left behind."""
    k = ctypes.WinDLL("kernel32")
    k.CreateJobObjectW.restype = wintypes.HANDLE
    k.SetInformationJobObject.argtypes = [wintypes.HANDLE, ctypes.c_int, ctypes.c_void_p, wintypes.DWORD]
    k.AssignProcessToJobObject.argtypes = [wintypes.HANDLE, wintypes.HANDLE]
    job = k.CreateJobObjectW(None, None)
    limits = bytearray(144)  # JOBOBJECT_EXTENDED_LIMIT_INFORMATION, with only "kill on close" set
    struct.pack_into("<I", limits, 16, 0x2000)
    k.SetInformationJobObject(job, 9, (ctypes.c_char * 144).from_buffer(limits), 144)
    return lambda proc: k.AssignProcessToJobObject(job, wintypes.HANDLE(int(proc._handle)))


_adopt = _die_with_us()


class Server:
    def __init__(self, map_name, port):
        self.port, self.password, self.lines = port, secrets.token_hex(8), []
        self.log_dir = f"log_{secrets.token_hex(6)}"
        self.console = ROOT / "cstrike" / f"console_{port}.log"  # what the server says, for finding faults
        self.console.unlink(missing_ok=True)
        args = ["-console", "-condebug", "+con_logfile", self.console.name, "-game", "cstrike", "-insecure", "-nomaster",
                "-ip", "127.0.0.1", "-port", port, "+sv_lan", 1, "+maxplayers", 33,
                "+rcon_password", self.password, "+sv_logsdir", self.log_dir,
                "+sv_logflush", 1, "+map", map_name]
        hidden = subprocess.STARTUPINFO()  # it opens its own console window; keep that out of sight
        hidden.dwFlags, hidden.wShowWindow = subprocess.STARTF_USESHOWWINDOW, subprocess.SW_HIDE
        self.proc = subprocess.Popen([str(ROOT / "srcds_win64.exe"), *map(str, args)], cwd=ROOT, startupinfo=hidden,
                                     creationflags=subprocess.BELOW_NORMAL_PRIORITY_CLASS)
        _adopt(self.proc)
        self.rcon_socket = None

    def connect(self, timeout=60):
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
        self.rcon_socket.settimeout(timeout)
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
        folder = ROOT / "cstrike" / self.log_dir
        for f in sorted(folder.glob("*.log")):
            self.lines += f.read_text(errors="replace").splitlines()
        shutil.rmtree(folder, ignore_errors=True)

    def start_match(self, bots, *extra):
        for c in ("log on", "tf_allow_server_hibernation 0", "sv_hibernate_when_empty 0",
                  "mp_freezetime 0", "mp_autoteambalance 0", *extra,
                  "bot_join_after_player 0", f"bot_quota {bots}"):
            self.command(c)

    def stop(self):
        if self.proc.poll() is None:
            self.proc.kill()
            self.proc.wait()
