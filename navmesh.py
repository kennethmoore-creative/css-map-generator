"""Read and write the game's bot navigation files (.nav, version 16), and add what the game leaves out.

    python navmesh.py <file.nav>     print a summary

Standard library only.
"""
import struct
import sys

UP, DOWN = 0, 1                  # lists of ladders an area holds
NORTH, EAST, SOUTH, WEST = range(4)   # the game's directions: -y, +x, +y, -x


class Nav:
    """Areas and ladders are decoded; everything else is kept as it was, byte for byte."""

    def __init__(self, path):
        d = self.d = open(path, "rb").read()
        self.p = 0
        magic, self.version = self.u("2I")
        assert magic == 0xFEEDFACE and self.version >= 7, "not a navigation file this understands"
        self.sub = self.u("I") if self.version >= 10 else 0
        self.bsp_size = self.u("I")
        self.analysed = self.u("B") if self.version >= 14 else 1
        for _ in range(self.u("H")):
            self.skip(self.u("H"))
        if self.version > 11:
            self.skip(1)
        self.head = d[:self.p]
        self.areas = {}
        for _ in range(self.u("I")):
            a = self.area()
            self.areas[a["id"]] = a
        self.ladders = []
        for _ in range(self.u("I")):
            v = self.u("If3f3ffI5I")
            self.ladders.append(dict(id=v[0], width=v[1], top=v[2:5], bottom=v[5:8], length=v[8], dir=v[9],
                                     forward=v[10], left=v[11], right=v[12], behind=v[13], foot=v[14]))
        self.tail = d[self.p:]

    def u(self, fmt):
        r = struct.unpack_from("<" + fmt, self.d, self.p)
        self.p += struct.calcsize("<" + fmt)
        return r if len(r) > 1 else r[0]

    def skip(self, n):
        self.p += n

    def ids(self):
        n = self.u("I")
        r = struct.unpack_from("<%dI" % n, self.d, self.p)
        self.p += 4 * n
        return list(r)

    def area(self):
        a = dict(id=self.u("I"), flags=self.u("I" if self.version >= 13 else "H" if self.version >= 9 else "B"), box=self.u("8f"))  # nw xyz, se xyz, ne z, sw z
        a["links"] = [self.ids() for _ in range(4)]
        start = self.p
        self.skip(17 * self.u("B"))           # hiding spots
        if self.version < 15:
            self.skip(14 * self.u("B"))
        for _ in range(self.u("I")):          # encounter paths
            self.skip(10)
            self.skip(5 * self.u("B"))
        a["place"] = self.u("H")
        a["middle"] = self.d[start:self.p]
        a["ladders"] = [self.ids(), self.ids()]
        start = self.p
        self.skip((8 if self.version >= 8 else 0) + (16 if self.version >= 11 else 0))  # when each team can arrive, light at the corners
        if self.version >= 16:
            self.skip(5 * self.u("I") + 4)    # areas seen from here
        if self.sub >= 1:                     # Counter-Strike's own: ways a team approaches
            self.skip(14 * self.u("B"))
        a["end"] = self.d[start:self.p]
        return a

    def save(self, path, bsp_size=None):
        assert self.version == 16
        ids = lambda v: struct.pack("<I%dI" % len(v), len(v), *v)
        out = [bytearray(self.head), struct.pack("<I", len(self.areas))]
        if bsp_size:
            struct.pack_into("<I", out[0], 12, bsp_size)
        for a in self.areas.values():
            out += [struct.pack("<II8f", a["id"], a["flags"], *a["box"]), *map(ids, a["links"]), a["middle"], *map(ids, a["ladders"]), a["end"]]
        out.append(struct.pack("<I", len(self.ladders)))
        for l in self.ladders:
            out.append(struct.pack("<If3f3ffI5I", l["id"], l["width"], *l["top"], *l["bottom"], l["length"], l["dir"],
                                   l["forward"], l["left"], l["right"], l["behind"], l["foot"]))
        out.append(self.tail)
        with open(path, "wb") as f:
            f.write(b"".join(out))

    def height(self, a, x, y):
        x0, y0, z0, x1, y1, z1, ne, sw = a["box"]
        u = min(max((x - x0) / (x1 - x0 or 1), 0), 1)
        v = min(max((y - y0) / (y1 - y0 or 1), 0), 1)
        return (z0 * (1 - u) + ne * u) * (1 - v) + (sw * (1 - u) + z1 * u) * v


if __name__ == "__main__":
    n = Nav(sys.argv[1])
    print(len(n.areas), "areas,", len(n.ladders), "ladders, analysed", n.analysed, "map size", n.bsp_size, "left over", len(n.tail))
