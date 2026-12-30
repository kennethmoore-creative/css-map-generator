# Park buildings, drawn with the same kit as the play structures (R/playground.R).
# They stand between the two north paths: x is across the gap, y along the paths.
# Every room has two ways out, so nobody is trapped.

# Public toilets: ladies and gents back to back, 144 x 340. Each has an end door
# and a side door (on opposite sides), two cubicles and sinks. A gap under the
# eaves lets light in.
draw_toilets <- function(k) {
  m <- k$m
  wall <- function(...) k$box(..., m$brick)
  k$box(-72, -170, 72, 170, 0, 6, m$brick, m$tile)
  k$box(-64, -4, 64, 4, 6, 88, m$tile)
  for (s in c(-1, 1)) { # s = -1 is the same room turned half way round
    b <- function(f, x0, y0, x1, y1, ...) {
      x <- sort(s * c(x0, x1)); y <- sort(s * c(y0, y1))
      f(x[1], y[1], x[2], y[2], ...)
    }
    b(wall, -72, 0, -64, 170, 6, 88)
    b(wall, 64, 0, 72, 12, 6, 88); b(wall, 64, 64, 72, 170, 6, 88)   # side door
    b(wall, -64, 162, 4, 170, 6, 88); b(wall, 56, 162, 64, 170, 6, 88) # end door
    for (y in c(66, 114)) b(k$box, -64, y, -10, y + 4, 14, 78, m$cubicle)
    for (y in c(94, 90 + 52)) k$prop("models/props/cs_militia/toilet.mdl", s * -46, s * y, 6, if (s > 0) 0 else 180, 14)
    for (y in c(20, 46)) k$prop("models/props_c17/furnituresink001a.mdl", s * -52, s * y, 38, if (s > 0) 0 else 180, 14)
    b(k$box, -71, 1, -65, 7, 88, 100, m$beam); b(k$box, 65, 1, 71, 7, 88, 100, m$beam)
    b(k$box, -71, 163, -65, 169, 88, 100, m$beam); b(k$box, 65, 163, 71, 169, 88, 100, m$beam)
    k$decal("decals/offrestrooms", s * 72, s * 88, 66)
    k$decal("decals/offrestrooms", s * -30, s * 170, 66)
  }
  k$box(-84, -182, 84, 182, 100, 108, m$green_roof)
  k$goal("ladies", 28, 40, 6); k$goal("gents", -28, -40, 6)
  k$goal("ladies cubicle", -20, 92, 6); k$goal("gents cubicle", 20, -92, 6)
}

# Maintenance building, 200 x 350: a plumbing room and an electrical room with a
# doorway between them, an outside door each, and a window over each path.
draw_maintenance <- function(k) {
  m <- k$m
  wall <- function(...) k$box(..., m$wall)
  k$box(-100, -175, 100, 175, 0, 6, m$wall, m$site)
  wall(-92, 167, 92, 175, 6, 136); wall(-92, -175, 92, -167, 6, 136)
  for (s in c(-1, 1)) {
    b <- function(x0, y0, x1, y1, z0, z1) {
      x <- sort(s * c(x0, x1)); y <- sort(s * c(y0, y1))
      wall(x[1], y[1], x[2], y[2], z0, z1)
    }
    b(-100, 0, -92, 100, 6, 136); b(-100, 160, -92, 175, 6, 136); b(-100, 100, -92, 160, 92, 136) # door
    b(92, 0, 100, 22, 6, 136); b(92, 86, 100, 175, 6, 136)                                       # window
    b(92, 22, 100, 86, 6, 48); b(92, 22, 100, 86, 90, 136)
  }
  wall(-92, -4, -10, 4, 6, 136); wall(50, -4, 92, 4, 6, 136); wall(-10, -4, 50, 4, 92, 136)
  k$box(-112, -187, 112, 187, 136, 144, m$slide)
  k$box(-60, -177, 60, -175, 6, 110, m$roller, fit = TRUE)
  for (y in c(-84, 84)) { k$box(-24, y - 5, 24, y + 5, 131, 135, m$cubicle); k$light(0, y, 116) }
  # Plumbing
  k$prop("models/props_c17/furnitureboiler001a.mdl", 72, 142, 51, 180, 24)
  k$prop("models/props_c17/furnitureboiler001a.mdl", 72, 108, 51, 180, 24)
  k$prop("models/props_pipes/interiorpipecluster01a.mdl", -14, 160, 72, 0, 20)
  k$prop("models/props_c17/furniturepipecluster001a.mdl", -58, 30, 70, 0, 34)
  # Electrical
  k$prop("models/props/de_prodigy/transformer.mdl", -66, -98, 6, 0, 50)
  k$prop("models/props_lab/powerbox01a.mdl", 72, -40, 60, 180, 16)
  k$prop("models/props_lab/powerbox02a.mdl", -50, -12, 66, 270, 8)
  k$prop("models/props_lab/powerbox02b.mdl", -72, -12, 66, 270, 8)
  k$goal("plumbing room", 10, 70, 6); k$goal("electrical room", 20, -70, 6)
}
