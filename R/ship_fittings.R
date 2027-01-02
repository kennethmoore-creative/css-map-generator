# A cruise ship alongside a quay, drawn with the kit in R/playground.R. Local x runs from the
# bow (-1900) to the stern (1560), y from the quay side (-440) to the sea side (440). Heights
# are above the quay. Every deck is reached by stairs, and anything beside a drop has a rail
# 72 high: lower ones get climbed by the hostages (see estate_rail).

ship <- list(hall = 64, cabins = 240, suites = 392, lounge = 544, top = 704, bridge = 856, # floors
             fore = -1040, aft = 1560, side = 440,
             core_fore = c(-470, -246), core_aft = c(1000, 1224), # the two enclosed staircases
             void = c(-140, -220, 340, 220),                      # the open middle of the atrium
             ladder = -820)                                       # where the side ladders reach the open deck

ship_liner <- function(k, f) {
  ship_hull(k, f)
  ship_slabs(k)
  ship_core(k, ship$core_fore)
  ship_core(k, ship$core_aft)
  ship_atrium(k)
  ship_hall(k)
  ship_cabins(k)
  ship_suites(k)
  ship_lounge(k)
  ship_top(k)
  ship_bridge(k)
  ship_outside(k)
}

# --- Tools -----------------------------------------------------------------------------------

# A floor 12 thick with its top at z, cut round the holes (each x0, y0, x1, y1)
ship_floor <- function(k, x0, y0, x1, y1, z, mat, holes = list(), under = k$m$ceiling, thick = 12, draw = k$mass) {
  xs <- sort(unique(pmin(x1, pmax(x0, c(x0, x1, unlist(lapply(holes, `[`, c(1, 3))))))))
  for (i in seq_len(length(xs) - 1)) {
    here <- Filter(function(h) h[1] <= xs[i] && h[3] >= xs[i + 1], holes)
    y <- y0
    for (h in c(here[order(vapply(here, `[`, 0, 2))], list(c(0, y1, 0, y1)))) {
      if (h[2] > y) draw(xs[i], y, xs[i + 1], h[2], z - thick, z, under, mat, deck = TRUE)
      y <- h[4]
    }
  }
}

# A four-cornered upright from p to q, t thick, on the left of the way from p to q
ship_strip <- function(p, q, t) {
  d <- (q - p) / sqrt(sum((q - p)^2)); n <- c(-d[2], d[1]) * t
  xy <- rbind(p, q, q + n, p + n)
  if (sum(xy[, 1] * xy[c(2:4, 1), 2] - xy[c(2:4, 1), 1] * xy[, 2]) < 0) xy <- xy[4:1, ]
  unname(xy)
}

# A wall with one long band of glass, in panes about 100 wide between white posts
ship_glazed <- function(k, p, q, z0, z1, sill, head, mat = k$m$white) {
  len <- sqrt(sum((q - p)^2)); d <- (q - p) / len; n <- max(1, round(len / 100))
  k$panel(ship_strip(p, q, 8), z0, sill, mat); k$panel(ship_strip(p, q, 8), head, z1, mat)
  s <- c(-d[2], d[1]) * 3
  for (i in seq_len(n)) k$glass(ship_strip(p + d * (len * (i - 1) / n + 3) + s, p + d * (len * i / n - 3) + s, 2), sill, head)
  for (i in 0:n) { a <- min(max(len * i / n - 3, 0), len - 6); k$panel(ship_strip(p + d * a, p + d * (a + 6), 8), sill, head, mat) }
}

# Open steps from a to b (positions along an axis) between two sides, with banisters
ship_flight <- function(k, axis, a, b, side0, side1, z0, z1, n, rails = c(TRUE, TRUE), filled = FALSE) {
  m <- k$m
  for (i in seq_len(n)) {
    e <- sort(a + (b - a) * c(i - 1, i) / n); z <- z0 + (z1 - z0) * i / (n + 1); low <- if (filled) z0 else max(z0, z - 26)
    if (axis == "x") k$box(e[1], side0, e[2], side1, low, z, m$white, m$stair) else k$box(side0, e[1], side1, e[2], low, z, m$white, m$stair)
  }
  for (s in which(rails)) {
    at <- c(side0 + 2, side1 - 2)[s]
    for (h in c(24, 48, 75)) {
      if (axis == "x") k$slope(c(a, at), c(b, at), 3, z0 + 8 + h, z1 + h, 3, m$brass) else k$slope(c(at, a), c(at, b), 3, z0 + 8 + h, z1 + h, 3, m$brass)
    }
  }
}

ship_lamp <- function(k, x, y, z, bright = 110, r = 14) { k$box(x - r, y - r, x + r, y + r, z - 3, z, k$m$glow); k$light(x, y, z - 18, bright) }
ship_prop <- function(k, model, x, y, z, turn = 0, r = 20, solid = 6) k$prop(paste0("models/", model, ".mdl"), x, y, z, turn, r, solid = solid)
ship_gap <- function(at, width, z, high = 108) list(at, width, z, z + high)

# --- Hull --------------------------------------------------------------------------------------

ship_hull <- function(k, f) {
  m <- k$m; s <- ship; low <- -250; line <- -36 # red below, white above
  k$mass(s$fore, -s$side, s$aft, s$side, low, line, m$red)
  k$mass(-484, -s$side, s$aft, s$side, line, s$hall - 12, m$hull)
  # Round the theatre, whose floor steps down towards the stage
  for (y in c(-1, 1)) k$mass(s$fore, min(y * 432, y * s$side), -484, max(y * 432, y * s$side), line, s$hall - 12, m$hull)
  k$mass(s$fore, -432, -484, 432, line, -12, m$dark)
  # Bow: outlines at the mooring deck and at the keel, each x and half the width there
  at <- c(s$fore, -1300, -1520, -1700, -1830, -1900); wide <- c(440, 410, 320, 195, 72, 8)
  foot <- c(s$fore, -1300, -1520, -1700, -1760, -1790); thin <- c(440, 360, 225, 90, 40, 8)
  mix <- (line - low) / (s$cabins - low); mid <- round(foot + (at - foot) * mix); half <- round(thin + (wide - thin) * mix)
  for (i in 1:5) {
    quad <- function(x, w) rbind(c(x[i + 1], -w[i + 1]), c(x[i], -w[i]), c(x[i], w[i]), c(x[i + 1], w[i + 1]))
    k$loft(quad(foot, thin), quad(mid, half), low, line, m$red)
    if (i > 2) k$loft(quad(mid, half), quad(at, wide), line, s$cabins, m$hull, m$steel, deck = TRUE)
    else for (y in c(-1, 1)) { # hollow: the bosun's store, between flaring sides
      inner <- c(360, 330, 230)[i + 0:1]
      side <- function(x, w) { q <- rbind(c(x[i + 1], y * inner[2]), c(x[i], y * inner[1]), c(x[i], y * w[i]), c(x[i + 1], y * w[i + 1])); if (y < 0) q[4:1, ] else q }
      k$loft(side(mid, half), side(at, wide), line, s$cabins, m$hull, m$steel, deck = TRUE)
    }
    for (y in c(-1, 1)) { # bulwark, as high as a ducking player, with a slim rail above
      p <- c(at[i], y * wide[i]); q <- c(at[i + 1], y * wide[i + 1])
      if (i == 1) p <- p + (q - p) * 72 / 260 # open where the side walkway starts
      k$panel(if (y > 0) ship_strip(p, q, 10) else ship_strip(q, p, 10), s$cabins, s$cabins + 50, m$hull)
      k$panel(if (y > 0) ship_strip(p, q, 10) else ship_strip(q, p, 10), s$cabins + 69, s$cabins + 72, m$white) # or hostages climb from here onto the walkway's rail
    }
  }
  k$panel(ngon_xy(c(-1800, 0), 40, 8), low + 60, -80, m$red) # the bulb, just under water
  # Sides of the entertainment deck: one way in, from the gangway
  for (r in list(c(s$fore, 40), c(160, s$aft))) k$mass(r[1], -s$side, r[2], -432, s$hall - 12, s$cabins - 12, m$hull)
  k$mass(40, -s$side, 160, -432, s$hall + 120, s$cabins - 12, m$hull)
  k$mass(s$fore, 432, s$aft, s$side, s$hall - 12, s$cabins - 12, m$hull)
  estate_wall(k, "y", s$fore + 4, -432, 432, -12, s$cabins - 12, m$dark, list(ship_gap(390, 60, s$hall))); k$mass(s$aft - 8, -432, s$aft, 432, s$hall, s$cabins - 12, m$hull)
  k$mass(40, -474, 160, -432, s$hall - 8, s$hall, m$steel, deck = TRUE)
  k$box(34, -446, 40, s$side * -1, s$hall, s$hall + 124, m$brass); k$box(160, -446, 166, -s$side, s$hall, s$hall + 124, m$brass); k$box(34, -446, 166, -s$side, s$hall + 120, s$hall + 126, m$brass)
  for (x in c(seq(-980, -60, 92), seq(260, 1490, 92))) for (y in c(-1, 1)) { # portholes that don't open
    if (y < 0 && x > -900 && x < -180) next # the name goes here
    k$box(x - 15, if (y < 0) -442 else 440, x + 15, if (y < 0) -440 else 442, 128, 158, m$window)
  }
  draw_letters(k, f$text, -540, -440, 112, 66, m$navy)
  for (y in c(-1, 1)) k$box(s$fore, if (y < 0) -442 else 440, s$aft, if (y < 0) -440 else 442, 196, 212, m$navy) # stripe
  # Stern: a small open deck over a raked counter
  k$loft(rect_xy(c(s$aft, -250, s$aft + 12, 250)), rect_xy(c(s$aft, -330, s$aft + 130, 330)), 0, s$cabins, m$hull, m$deck, deck = TRUE)
  estate_rail(k, s$aft + 64, 327, s$aft + 130, 330, s$cabins, m$white) # the other corners lead to the walkways and the crew stairs
  estate_rail(k, s$aft + 127, -330, s$aft + 130, 330, s$cabins, m$white)
  # Tender boats in their davits, under the side walkways
  for (y in c(-476, 476)) for (x in if (y < 0) c(520, 760, 1000) else c(-760, -420, 480, 760, 1040)) ship_tender(k, x, y, 142)
  ship_store(k)
  ship_mooring_deck(k)
}

ship_tender <- function(k, x, y, z) {
  m <- k$m
  k$loft(rect_xy(c(x - 62, y - 10, x + 62, y + 10)), rect_xy(c(x - 84, y - 26, x + 84, y + 26)), z, z + 34, m$orange)
  k$loft(rect_xy(c(x - 76, y - 25, x + 76, y + 25)), rect_xy(c(x - 56, y - 14, x + 56, y + 14)), z + 34, z + 62, m$white)
  for (a in c(x - 60, x + 60)) k$box(a - 3, min(y, sign(y) * 440), a + 3, max(y, sign(y) * 440), z + 62, z + 70, m$white)
}

# Under the winch deck: where the Ts start. One way out is backstage in the theatre, the other
# a stair to a hatch in the bow deck
ship_store <- function(k) {
  m <- k$m; z <- ship$hall; top <- ship$cabins; p <- function(...) ship_prop(k, ...)
  hatch <- c(-1360, -43, -1120, 43)
  wedge <- function(x0, x1, a, b, lo, hi, mat, over) for (y in c(-1, 1)) {
    q <- rbind(c(x0, y * 220), c(x1, y * 220), c(x1, y * b), c(x0, y * a)); k$loft(if (y < 0) q[4:1, ] else q, if (y < 0) q[4:1, ] else q, lo, hi, mat, over, deck = TRUE)
  }
  k$box(-1520, -220, -1040, 220, -36, z, m$dark, m$steel, deck = TRUE)
  ship_floor(k, -1520, -220, -1040, 220, top, m$steel, list(hatch), under = m$dark, draw = k$box)
  wedge(-1520, -1300, 230, 330, -36, z, m$dark, m$steel); wedge(-1300, -1040, 330, 360, -36, z, m$dark, m$steel)
  wedge(-1520, -1300, 230, 330, top - 12, top, m$dark, m$steel); wedge(-1300, -1040, 330, 360, top - 12, top, m$dark, m$steel)
  ship_flight(k, "x", -1120, -1360, -43, 43, z, top, 10) # up towards the bow: a longer way round for the Ts
  # Hatch cover: a low house open at the bow side
  for (y in c(-51, 43)) k$box(-1360, y, -1112, y + 8, top, top + 104, m$white)
  k$box(-1120, -43, -1112, 43, top, top + 104, m$white); k$box(-1366, -58, -1104, 58, top + 104, top + 112, m$white)
  for (x in c(-1400, -1120)) for (y in c(-130, 130)) ship_lamp(k, x, y, top - 12, 80, 10)
  for (y in c(-1, 1)) { p("props/cs_office/shelves_metal", -1150, y * 322, z, if (y < 0) 90 else 270, 30); p("props/de_nuke/crate_small", -1070, y * 120, z, 10 * y, 34) }
  p("props/de_prodigy/spool", -1075, -290, z, 0, 30); p("props/de_train/barrel", -1210, 250, z, 0, 14); p("props/de_train/barrel", -1180, -250, z, 0, 14)
  k$goal("bosun's store", -1200, 160, z)
}

# The low deck in the bow: winches, chains, bollards and the foremast
ship_mooring_deck <- function(k) {
  m <- k$m; z <- ship$cabins
  p <- function(...) ship_prop(k, ...)
  for (y in c(-1, 1)) {
    p("props_industrial/winch_deck", -1230, y * 190, z, 0, 46); p("props_industrial/winch_stern", -1400, y * 250, z, 90, 44)
    # Anchor windlass: two drums on a bed, its chain running to the hull
    k$box(-1570, min(y * 50, y * 150), -1480, max(y * 50, y * 150), z, z + 10, m$steel)
    k$panel(ngon_xy(c(-1525, y * 100), 30, 10), z + 10, z + 44, m$green); k$panel(ngon_xy(c(-1525, y * 100), 38, 10), z + 44, z + 50, m$steel)
    k$box(-1690, y * 100 - 6, -1556, y * 100 + 6, z, z + 9, m$dark)
    for (x in c(-1340, -1640)) for (d in c(-16, 16)) k$panel(ngon_xy(c(x + d, y * (if (x < -1600) 140 else 300)), 9, 8), z, z + 30, m$dark)
    p("props/de_prodigy/spool", -1110, y * 310, z, 0, 30)
  }
  p("props/de_train/pallet_barrels", -1320, 130, z, 20, 34)
  k$box(-1650, -14, -1622, 14, z, z + 190, m$white); k$box(-1644, -70, -1628, 70, z + 150, z + 158, m$white) # foremast
  k$light(-1180, 0, z + 110, 60)
  k$goal("mooring deck", -1560, 0, z)
}

# --- Floors, staircases and the atrium -----------------------------------------------------------

ship_slabs <- function(k) {
  m <- k$m; s <- ship; v <- s$void
  core <- function(c) c(c[1] - 4, -96, c[2] - 60, 96) # edges end inside the stairwell walls: flush with them, they flicker
  cores <- list(core(s$core_fore), core(s$core_aft))
  crew <- c(-984, -424, -740, -336) # stairs from the crew mess down to the theatre passage
  edge <- 446 # a white lip outside the walls
  k$mass(-484, -432, s$aft - 8, 432, s$hall - 12, s$hall, m$hull, m$marble, deck = TRUE)
  ship_floor(k, s$fore, -edge, s$aft, edge, s$cabins, m$carpet, c(cores, list(v, crew)))
  ship_floor(k, s$fore, -edge, s$aft, edge, s$suites, m$carpet_red, c(cores, list(v)))
  ship_floor(k, s$fore, -edge, s$aft, edge, s$lounge, m$wood, c(cores, list(v)))
  ship_floor(k, s$fore, -edge, s$aft, edge, s$top, m$deck, c(cores, list(c(-60, -150, 260, 150))))
  # The rounded front, further out on each deck; the helipad is on top
  nose <- function(x, w, z, mat) k$loft(rbind(c(x, -w), c(s$fore, -edge), c(s$fore, edge), c(x, w)), rbind(c(x, -w), c(s$fore, -edge), c(s$fore, edge), c(x, w)), z - 12, z, m$white, mat, deck = TRUE)
  nose(-1130, 340, s$suites, m$carpet_red); nose(-1180, 300, s$lounge, m$wood); nose(-1230, 290, s$top, m$deck)
}

# An enclosed staircase from the lobby to the open deck, with a way out at the end and both
# sides of every landing
ship_core <- function(k, x, floors = c(ship$hall, ship$cabins, ship$suites, ship$lounge, ship$top)) {
  m <- k$m; n_floors <- length(floors); roof <- floors[n_floors] + 140
  land <- x[2] - 60 # landings are at the aft end, half-way ones at the other
  for (i in seq_len(n_floors)) {
    z <- floors[i]; top <- if (i < n_floors) floors[i + 1] - 12 else roof - 6
    up <- if (i < n_floors) floors[i + 1] else roof
    k$box(x[1] - 8, -96, x[1], 96, z - (i > 1) * 12, top, m$panel)
    for (y in c(-1, 1)) {
      a <- min(y * 92, y * 100); b <- max(y * 92, y * 100)
      k$box(x[1], a, land + 4, b, z - (i > 1) * 12, top, m$panel); k$box(x[2] - 4, a, x[2] + 8, b, z, top, m$panel)
      k$box(land + 4, a, x[2] - 4, b, z + 108, top, m$panel)
    }
    k$box(x[2], -92, x[2] + 8, -30, z, top, m$panel); k$box(x[2], 30, x[2] + 8, 92, z, top, m$panel); k$box(x[2], -30, x[2] + 8, 30, z + 108, top, m$panel)
    ship_lamp(k, x[2] - 30, 0, top, 75, 10)
    if (i == n_floors) break
    half <- (z + up) / 2; n <- ceiling((half - z) / 16) - 1
    k$box(x[1] + 60, -8, land, 8, z - (i > 1) * 12, if (i < n_floors - 1) up - 12 else up, m$panel) # wall between the flights
    k$box(x[1], -92, x[1] + 60, 92, half - 10, half, m$white, m$stair)
    ship_flight(k, "x", land, x[1] + 60, -92, -8, z, half, n, c(FALSE, FALSE))
    ship_flight(k, "x", x[1] + 60, land, 8, 92, half, up, n, c(FALSE, FALSE))
    k$light(x[1] + 30, 0, half + 90, 45)
  }
  k$box(x[1] - 8, -100, x[2] + 8, 100, roof - 6, roof, m$white)
  estate_rail(k, land - 3, -92, land, -8, floors[n_floors], m$white)
}

ship_atrium <- function(k) {
  m <- k$m; s <- ship; v <- s$void
  p <- function(...) ship_prop(k, ...)
  # Columns the full height of the ship
  for (x in c(v[1] - 14, 100, v[3] + 14)) for (y in c(-236, 236)) k$box(x - 10, y - 10, x + 10, y + 10, s$hall, s$top - 12, m$brass)
  # Stairs criss-cross the open middle. Each ends on a gallery, two of them by way of a footbridge
  ship_flight(k, "x", 120, v[1], -140, 140, s$hall, s$cabins, 10) # as wide as the gap between the others: step off one, turn and go down
  ship_flight(k, "x", v[1], 76, 140, 212, s$cabins, s$suites, 9)
  k$box(76, 140, v[3], 212, s$suites - 10, s$suites, m$white, m$carpet_red)
  ship_flight(k, "x", v[3], 124, -212, -140, s$suites, s$lounge, 9)
  k$box(v[1], -212, 124, -140, s$lounge - 10, s$lounge, m$white, m$wood)
  for (y in c(140, 209)) estate_rail(k, 76, y, v[3], y + 3, s$suites, m$brass)
  for (y in c(-212, -143)) estate_rail(k, v[1], y, 124, y + 3, s$lounge, m$brass)
  # Gallery rails, open where the stairs arrive
  ends <- list(list(s$cabins, list(c(-220, -140)), list(c(-220, 220))),
               list(s$suites, list(c(-220, 220)), list(c(-220, -212), c(-140, 140))),
               list(s$lounge, list(c(-140, 220)), list(c(-220, 220))))
  for (e in ends) {
    for (y in c(-220, 217)) estate_rail(k, v[1], y, v[3], y + 3, e[[1]], m$brass)
    for (r in e[[2]]) estate_rail(k, v[1] - 3, r[1], v[1], r[2], e[[1]], m$brass)
    for (r in e[[3]]) if (diff(r) > 20) estate_rail(k, v[3], r[1], v[3] + 3, r[2], e[[1]], m$brass)
  }
  # Glass lift shaft; the lift stands at the first cabin deck
  for (x in c(244, 326)) for (y in c(-43, 39)) k$box(x, y, x + 6, y + 6, s$hall, s$top - 12, m$brass)
  for (z in c(s$hall, s$cabins, s$suites, s$lounge)) {
    top <- if (z == s$lounge) s$top - 14 else c(s$cabins, s$suites, s$lounge)[match(z, c(s$hall, s$cabins, s$suites))] - 12
    for (y in c(-41, 39)) k$pane(250, y, 326, y + 2, z + 4, top); k$pane(246, -37, 248, 39, z + 4, top); k$pane(328, -37, 330, 39, z + 4, top)
    k$box(243, -44, 333, 46, top, top + 12, m$brass)
  }
  k$box(250, -37, 326, 39, s$hall, s$hall + 4, m$marble); k$box(254, -34, 322, 36, s$cabins + 2, s$cabins + 104, m$brass)
  # Skylight: close-set white bars over breakable glass, so nobody can fall through
  z <- s$top
  k$box(-72, -162, 272, -150, z, z + 26, m$white); k$box(-72, 150, 272, 162, z, z + 26, m$white)
  k$box(-72, -150, -60, 150, z, z + 26, m$white); k$box(260, -150, 272, 150, z, z + 26, m$white)
  for (x in seq(-60, 260, 40)[2:8]) k$box(x - 6, -150, x + 6, 150, z + 18, z + 26, m$white)
  for (y in c(-50, 50)) k$box(-60, y - 5, 260, y + 5, z + 8, z + 17.5, m$white)
  for (x in c(-60, 100)) for (y in c(-150, -45, 55)) k$pane(x, y, x + 160, y + 95, z + 4, z + 7)
  # Lobby: compass in the floor, chandelier, planters, sofas and the reception
  for (i in 1:2) k$panel(ngon_xy(c(190, 0), c(112, 92)[i], 16), s$hall, s$hall + c(0.5, 1)[i], list(m$navy, m$marble_light)[[i]])
  for (a in c(0, 90)) k$panel(rotate_xy(rect_xy(c(110, -7, 270, 7)), a + 45), s$hall + 1, s$hall + 1.5 + a / 180, m$brass)
  k$panel(ngon_xy(c(40, 0), 60, 12), s$top - 90, s$top - 84, m$brass); k$panel(ngon_xy(c(40, 0), 50, 12), s$top - 96, s$top - 90, m$glow)
  k$panel(ngon_xy(c(40, 0), 30, 12), s$top - 116, s$top - 110, m$brass); k$panel(ngon_xy(c(40, 0), 24, 12), s$top - 122, s$top - 116, m$glow)
  k$box(38, -2, 42, 2, s$top - 116, s$top - 12, m$brass)
  k$light(40, 0, s$top - 140, 180); k$light(190, 0, s$suites + 20, 125); k$light(210, 90, s$cabins - 20, 70); k$light(-20, -180, s$cabins - 20, 65)
  k$box(200, 330, 420, 352, s$hall, s$hall + 42, m$polished, m$marble_light); k$box(200, 352, 222, 428, s$hall, s$hall + 42, m$polished, m$marble_light) # reception
  p("props/cs_office/computer", 300, 341, s$hall + 42, 90, 10, 0); p("props/cs_office/phone", 360, 341, s$hall + 42, 90, 5, 0)
  draw_letters(k, "RECEPTION", 310, 431, s$hall + 92, 20, m$brass)
  for (x in c(-60, 20)) { p("props/cs_office/sofa", x, 330, s$hall, 270, 50); p("props/cs_office/table_coffee", x, 280, s$hall, 90, 30) }
  for (q in list(c(-190, -330), c(-190, 330), c(410, -400), c(230, -400), c(-20, -400))) ship_planter(k, q[1], q[2], s$hall)
  for (z in c(s$cabins, s$suites, s$lounge)) for (q in list(c(-200, -400), c(405, 400))) ship_planter(k, q[1], q[2], z)
  for (z in c(s$cabins, s$suites, s$lounge)) for (x in c(-40, 240)) for (y in c(-400, 400)) { # seats along the galleries
    p("props/cs_office/sofa", x, y, z, if (y < 0) 90 else 270, 50)
  }
  for (z in c(s$hall, s$cabins, s$suites, s$lounge)) {
    top <- if (z == s$lounge) s$top - 12 else min(c(s$cabins, s$suites, s$lounge)[c(s$cabins, s$suites, s$lounge) > z]) - 12
    for (x in c(-190, 100, 390)) for (y in c(-330, 330)) ship_lamp(k, x, y, top, if (z == s$hall) 80 else 105)
  }
  k$goal("lobby", 190, 150, s$hall); k$goal("gallery by the cabins", -190, 0, s$cabins); k$goal("gallery by the suites", 390, 176, s$suites); k$goal("gallery by the lounge", -190, 0, s$lounge)
  k$goal("footbridge", 200, 176, s$suites)
}

ship_planter <- function(k, x, y, z) {
  k$box(x - 26, y - 26, x + 26, y + 26, z, z + 30, k$m$polished, k$m$soil)
  ship_prop(k, "props/cs_office/plant01", x, y, z + 20, x, 10, 0)
}

# --- Entertainment deck: theatre, casino, restaurant ------------------------------------------------

ship_hall <- function(k) {
  m <- k$m; z <- ship$hall; top <- ship$cabins - 12
  p <- function(...) ship_prop(k, ...)
  # Theatre: the floor steps down to a stage at the bow end
  for (i in 0:4) k$box(c(-568, -632, -696, -760, -900)[i + 1], -328, c(-484, -568, -632, -696, -760)[i + 1], 432, -12, z - 16 * i, m$dark, m$carpet_red, deck = TRUE)
  k$box(-1032, -328, -900, 432, -12, 34, m$polished, m$stage, deck = TRUE)
  for (y in c(-150, 254)) k$box(-900, y - 36, -876, y + 36, 0, 17, m$polished, m$stage)
  estate_wall(k, "x", -332, -1032, -484, -12, top, m$wine, list(ship_gap(-524, 60, z)))
  estate_wall(k, "y", -480, -432, 432, z, top, m$wine, list(ship_gap(-380, 60, z), ship_gap(-210, 100, z), ship_gap(270, 100, z)))
  for (y in c(-1, 1)) { a <- if (y < 0) c(-328, -210) else c(314, 432); k$box(-912, a[1], -904, a[2], 34, top, m$curtain) }
  k$box(-912, -210, -904, 314, 178, top, m$curtain); k$box(-1030, -210, -1024, 314, 34, top, m$curtain)
  for (i in 0:3) { # a row of seats on each step, with three ways down
    x <- c(-572, -636, -700, -764)[i + 1]; h <- z - 16 * (i + 1)
    for (y in list(c(-278, -6), c(98, 370))) { k$box(x - 26, y[1], x - 4, y[2], h, h + 17, m$carpet_red); k$box(x - 6, y[1], x, y[2], h, h + 36, m$carpet_red, m$polished) }
  }
  for (y in c(-150, 52, 250)) { k$light(-960, y, top - 24, 150); k$box(-930, y - 8, -916, y + 8, top - 14, top, m$dark) }
  for (y in c(-200, 52, 300)) for (x in c(-560, -720)) ship_lamp(k, x, y, top, 70)
  k$box(-1000, 20, -950, 84, 34, 74, m$polished); p("props/cs_militia/barstool01", -930, 52, 34, 0, 10) # a piano, more or less
  k$box(-1032, 356, -1002, 424, 34, 49, m$polished, m$stage); p("props/de_nuke/crate_small", -950, -290, 34, 10, 34); p("props/de_nuke/crate_extrasmall", -950, 404, 34, 30, 26)
  k$goal("stage", -940, -60, 34); k$goal("theatre, top row", -520, 52, z); k$goal("theatre, front", -850, 52, 0)
  # Crew stairs from the mess, and the passage beside the theatre
  k$box(-1032, -432, -484, -336, -12, z, m$dark, m$marble, deck = TRUE)
  ship_flight(k, "x", -740, -984, -424, -336, z, ship$cabins, 10, c(FALSE, FALSE), filled = TRUE)
  k$box(-1032, -432, -984, -336, z, ship$cabins - 12, m$white)
  ship_lamp(k, -600, -380, top, 75); p("props/cs_office/shelves_metal", -690, -413, z, 90, 16)
  k$goal("crew passage", -640, -384, z)
  # Foyer
  for (y in c(-330, 330)) ship_lamp(k, -360, y, top, 95)
  for (y in c(-60, 150)) k$box(-475, y - 20, -473, y + 20, z + 46, z + 100, m$brass)
  # Casino on the quay side, restaurant on the sea side
  estate_wall(k, "y", 444, -432, 432, z, top, m$panel, list(ship_gap(-250, 130, z, 120), ship_gap(250, 130, z, 120)))
  estate_wall(k, "x", 0, 448, 992, z, top, m$panel, list(ship_gap(720, 110, z)))
  k$box(448, -432, 1232, -4, z, z + 0.5, m$carpet); k$box(1232, -432, 1552, 432, z, z + 0.5, m$carpet_red)
  for (q in list(c(560, -140), c(700, -290), c(860, -150), c(990, -300))) ship_card_table(k, q[1], q[2], z)
  for (x in c(540, 860)) for (i in 0:3) ship_slots(k, x + i * 30, -420, z, 1)
  for (i in 0:4) ship_slots(k, 1030 + i * 30, -118, z, -1)
  ship_roulette(k, 1140, -270, z)
  ship_table(k, 540, 120, z); ship_table(k, 540, 330, z); ship_table(k, 690, 220, z); ship_table(k, 840, 120, z); ship_table(k, 840, 340, z); ship_table(k, 980, 230, z); ship_table(k, 1120, 340, z)
  k$box(640, 400, 780, 428, z, z + 44, m$polished, m$marble_light); for (x in c(660, 700, 740)) k$box(x, 404, x + 26, 422, z + 44, z + 52, m$brass) # buffet
  estate_wall(k, "y", 1236, -432, 432, z, top, m$panel, list(ship_gap(-270, 130, z, 120), ship_gap(0, 64, z), ship_gap(270, 130, z, 120)))
  # Stern bar joins the two
  k$box(1400, -130, 1424, 130, z, z + 44, m$polished, m$marble_light); k$box(1500, -130, 1550, 130, z, z + 40, m$polished); k$box(1536, -130, 1550, 130, z + 40, z + 112, m$polished, m$brass)
  for (i in 0:4) { k$box(1534, -112 + i * 48, 1536, -80 + i * 48, z + 62, z + 100, m$glow_dim); p("props/cs_militia/barstool01", 1380, -100 + i * 50, z, i * 40, 10) }
  p("props/cs_office/sofa", 1300, -408, z, 90, 50); p("props/cs_office/sofa", 1300, 408, z, 270, 50); ship_planter(k, 1510, -390, z); ship_planter(k, 1510, 390, z)
  for (x in c(560, 760, 960, 1130)) { ship_lamp(k, x, -220, top, 85); ship_lamp(k, x, 220, top, 95) }
  for (y in c(-300, 0, 300)) ship_lamp(k, 1330, y, top, 85)
  k$goal("casino", 780, -60, z); k$goal("restaurant", 760, 60, z); k$goal("stern bar", 1460, 0, z)
}

ship_card_table <- function(k, x, y, z) {
  m <- k$m
  k$box(x - 12, y - 10, x + 12, y + 10, z, z + 30, m$polished); k$box(x - 44, y - 26, x + 44, y + 26, z + 30, z + 34, m$polished, m$baize)
  for (a in c(-28, 0, 28)) ship_prop(k, "props/cs_militia/barstool01", x + a, y - 38, z, a, 8)
}
ship_roulette <- function(k, x, y, z) {
  m <- k$m
  k$panel(ngon_xy(c(x, y), 36, 10), z, z + 34, m$polished); k$panel(ngon_xy(c(x, y), 26, 10), z + 34, z + 36, m$red); k$panel(ngon_xy(c(x, y), 14, 8), z + 36, z + 39, m$brass)
  k$box(x - 120, y - 24, x - 30, y + 24, z + 28, z + 33, m$polished, m$baize); k$box(x - 108, y - 14, x - 96, y + 14, z, z + 28, m$polished)
}
ship_slots <- function(k, x, y, z, face) { # face = 1 looks north
  m <- k$m; f <- y + face * 13
  k$box(x - 13, y - 12, x + 13, y + 12, z, z + 68, m$red); k$box(x - 10, min(f, f - face * 2), x + 10, max(f, f - face * 2), z + 38, z + 56, m$glow_dim)
}
ship_table <- function(k, x, y, z) {
  ship_prop(k, "props/de_tides/restaurant_table", x, y, z, 0, 30)
  for (s in list(c(-40, 0, 0), c(40, 0, 180))) ship_prop(k, "props/de_inferno/chairantique", x + s[1], y + s[2], z, s[3], 12)
}

# --- Cabin decks ---------------------------------------------------------------------------------

# A row of rooms between a corridor and the hull. xs = the walls between them; open = which can be
# entered; link = rooms joined to the next one by a door. side = -1 for the quay side, 1 for the sea
ship_rooms <- function(k, xs, side, z, top, open, link, floor, doors = integer()) {
  m <- k$m; y <- function(a, b) sort(side * c(a, b))
  for (i in seq_along(open)) {
    a <- xs[i]; b <- xs[i + 1]; mid <- (a + b) / 2; door <- a + 44
    if (!open[i]) { # shut: one solid block with a door painted on it
      r <- y(194, 432); k$box(a, r[1], b, r[2], z, top, m$wall); r <- y(192, 194)
      k$box(door - 24, r[1], door + 24, r[2], z, z + 104, m$door)
      next
    }
    estate_wall(k, "x", side * 198, a, b, z, top, m$wall, list(ship_gap(door, 48, z)))
    if (i %in% doors) k$door(door - 23.5, side * 198, z, 0, 2)
    for (e in c(a, b)) { # the wall to each neighbour, drawn once
      n <- if (e == a) i - 1 else i + 1
      if (n >= 1 && n <= length(open) && open[n] && n < i) next
      r <- y(202, 432); linked <- (e == b && i %in% link && n <= length(open) && open[n])
      at <- if (e == xs[1]) e + 4 else if (e == xs[length(xs)]) e - 4 else e
      estate_wall(k, "y", at, r[1], r[2], z, top, m$wall, if (linked) list(ship_gap(side * 400, 48, z)))
    }
    ship_lamp(k, mid, side * 300, top, if (b - a > 200) 95 else 75, 10)
  }
}

# The corridor side of the rooms in the middle of the ship: solid, or a way through
ship_middle <- function(k, xs, z, top, through, floor) {
  m <- k$m
  for (i in seq_along(through)) {
    a <- xs[i]; b <- xs[i + 1]; mid <- (a + b) / 2
    if (!through[i]) {
      k$box(a, -96, b, 96, z, top, m$wall)
      for (y in c(-1, 1)) k$box(mid - 24, min(y * 96, y * 98), mid + 24, max(y * 96, y * 98), z, z + 104, m$door)
      next
    }
    for (y in c(-100, 100)) estate_wall(k, "x", y, a, b, z, top, m$wall, list(ship_gap(if (y < 0) a + 50 else b - 50, 48, z)))
    for (e in c(a + 4, b - 4)) estate_wall(k, "y", e, -96, 96, z, top, m$wall)
    ship_lamp(k, mid, 0, top, 75, 10)
  }
}

ship_cabins <- function(k) { # standard class: small cabins with portholes
  m <- k$m; z <- ship$cabins; top <- ship$suites - 12
  p <- function(...) ship_prop(k, ...)
  fore <- seq(-712, -244, length.out = 4); aft <- round(seq(448, 1552, length.out = 8)); inner <- round(seq(448, 992, length.out = 4))
  open <- list(south_fore = c(TRUE, FALSE, TRUE), north_fore = c(FALSE, TRUE, TRUE),
               south_aft = c(TRUE, TRUE, FALSE, TRUE, TRUE, FALSE, TRUE), north_aft = c(TRUE, FALSE, TRUE, TRUE, FALSE, TRUE, TRUE))
  ship_rooms(k, fore, -1, z, top, open$south_fore, integer(), m$carpet); ship_rooms(k, fore, 1, z, top, open$north_fore, 2, m$carpet, doors = 3)
  ship_rooms(k, aft, -1, z, top, open$south_aft, c(1, 4), m$carpet); ship_rooms(k, aft, 1, z, top, open$north_aft, c(3, 6), m$carpet)
  ship_middle(k, c(-712, -478), z, top, TRUE); ship_middle(k, inner, z, top, c(FALSE, TRUE, FALSE))
  holes <- list(south = list(), north = list())
  rows <- list(list(fore, open$south_fore, -1), list(fore, open$north_fore, 1), list(aft, open$south_aft, -1), list(aft, open$north_aft, 1))
  for (r in rows) for (i in seq_along(r[[2]])) {
    a <- r[[1]][i]; b <- r[[1]][i + 1]; mid <- (a + b) / 2; s <- r[[3]]
    if (r[[2]][i]) {
      holes[[if (s < 0) "south" else "north"]] <- c(holes[[if (s < 0) "south" else "north"]], list(list(mid, 40, z + 50, z + 86, TRUE)))
      p("props/cs_militia/bunkbed2", b - 30, s * 330, z, if (s < 0) 0 else 180, 30); p("props_c17/furnituredresser001a", a + 24, s * 300, z + 40, 0, 24)
      k$box(mid - 30, min(s * 260, s * 370), mid + 26, max(s * 260, s * 370), z, z + 0.5, m$rug)
      if (i %% 2) p("props/cs_militia/footlocker01_closed", mid, s * 408, z + 12, 90, 20) else p("props/de_inferno/chairantique", mid - 8, s * 400, z, 40 * i, 12)
    } else k$box(mid - 20, min(s * 440, s * 442), mid + 20, max(s * 440, s * 442), z + 50, z + 86, m$window)
  }
  mess <- list(list(-960, 40, z + 50, z + 86, TRUE), list(-800, 40, z + 50, z + 86, TRUE))
  for (x in c(-190, 390)) mess <- c(mess, list(list(x, 80, z + 48, z + 88, TRUE)))
  mess <- c(mess, list(ship_gap(100, 72, z)))
  estate_wall(k, "x", -436, ship$fore + 8, ship$aft - 8, z, top, m$white, c(mess, holes$south)); estate_wall(k, "x", 436, ship$fore + 8, ship$aft - 8, z, top, m$white, c(mess, holes$north))
  estate_wall(k, "y", ship$fore + 4, -440, 440, z, top, m$white, list(ship_gap(-150, 64, z), ship_gap(0, 40, z + 50, 36), ship_gap(200, 64, z)))
  estate_wall(k, "y", ship$aft - 4, -440, 440, z, top, m$white, list(ship_gap(-148, 64, z), ship_gap(148, 64, z)))
  # Crew mess in the bow
  estate_wall(k, "y", -716, -432, 432, z, top, m$wall, list(ship_gap(-148, 72, z), ship_gap(148, 72, z)))
  estate_rail(k, -984, -336, -740, -333, z, m$brass); estate_rail(k, -740, -424, -737, -336, z, m$brass)
  for (x in c(-960, -850)) { k$box(x - 40, 300, x + 40, 330, z + 26, z + 30, m$polished); k$box(x - 30, 308, x + 30, 322, z, z + 26, m$dark); for (y in c(286, 344)) k$box(x - 40, y - 7, x + 40, y + 7, z, z + 17, m$polished) }
  k$box(-760, 260, -724, 420, z, z + 42, m$white, m$steel); p("props/cs_militia/refrigerator01", -742, 214, z, 180, 24); p("props/cs_office/vending_machine", -742, -300, z, 270, 26)
  p("props/cs_office/shelves_metal", -742, 20, z, 180, 30)
  for (x in c(-960, -800)) for (y in c(-240, 0, 240)) ship_lamp(k, x, y, top, 85)
  # Bulkheads either side of the atrium, and the linen room between the corridors at the stern
  estate_wall(k, "y", -240, -432, 432, z, top, m$panel, list(ship_gap(-148, 84, z), ship_gap(0, 68, z, 112), ship_gap(148, 84, z)))
  estate_wall(k, "y", 444, -432, 432, z, top, m$panel, list(ship_gap(-148, 84, z), ship_gap(148, 84, z)))
  for (y in c(-100, 100)) estate_wall(k, "x", y, 1232, 1400, z, top, m$wall, list(ship_gap(1320, 60, z)))
  estate_wall(k, "y", 1396, -96, 96, z, top, m$wall)
  p("props/cs_office/shelves_metal", 1380, 40, z, 180, 30); p("props_c17/furniturewashingmachine001a", 1372, -60, z + 22, 180, 20)
  for (y in c(-148, 148)) for (x in c(-620, -440, -290, 540, 740, 940, 1130, 1310, 1480)) ship_lamp(k, x, y, top, 62, 8)
  ship_lamp(k, 1310, 0, top, 75)
  k$goal("crew mess", -880, 60, z); k$goal("stern deck", 1630, 0, z); k$goal("linen room", 1300, 0, z)
  for (r in rows) for (i in which(r[[2]])) k$goal(sprintf("cabin at %.0f %s", r[[1]][i], if (r[[3]] < 0) "south" else "north"), mean(r[[1]][i + 0:1]), r[[3]] * 260, z)
}

ship_suites <- function(k) { # first class: bigger rooms, each with a balcony
  m <- k$m; z <- ship$suites; top <- ship$lounge - 12
  p <- function(...) ship_prop(k, ...)
  fore <- c(-712, -478, -244); aft <- seq(448, 1552, length.out = 5); inner <- c(448, 720, 992)
  ship_rooms(k, fore, -1, z, top, c(TRUE, TRUE), 1, m$carpet_red); ship_rooms(k, fore, 1, z, top, c(TRUE, FALSE), integer(), m$carpet_red)
  ship_rooms(k, aft, -1, z, top, c(TRUE, FALSE, TRUE, TRUE), 3, m$carpet_red, doors = 1); ship_rooms(k, aft, 1, z, top, c(TRUE, TRUE, TRUE, TRUE), c(1, 3), m$carpet_red)
  ship_middle(k, c(-712, -478), z, top, FALSE); ship_middle(k, inner, z, top, c(TRUE, FALSE))
  rows <- list(list(fore, c(TRUE, TRUE), -1), list(fore, c(TRUE, FALSE), 1), list(aft, c(TRUE, FALSE, TRUE, TRUE), -1), list(aft, rep(TRUE, 4), 1))
  holes <- list(south = list(), north = list())
  for (r in rows) {
    s <- r[[3]]; row <- if (s < 0) "south" else "north"; x <- r[[1]]; n <- length(r[[2]])
    lo <- min(s * 446, s * 506); hi <- max(s * 446, s * 506); out <- if (s < 0) c(-506, -503) else c(503, 506)
    k$box(x[1], lo, x[n + 1], hi, z - 12, z, m$white, m$deck); k$box(x[1], lo, x[n + 1], hi, z + 140, z + 148, m$white) # balcony and the roof over it
    estate_rail(k, x[1], out[1], x[n + 1], out[2], z, m$white)
    for (e in x) k$box(e - 3, if (s < 0) -503 else 440, e + 3, if (s < 0) -440 else 503, z, z + 140, m$white)
    for (i in seq_len(n)) {
      a <- x[i]; b <- x[i + 1]; mid <- (a + b) / 2
      if (!r[[2]][i]) { k$box(mid - 34, min(s * 440, s * 442), mid + 34, max(s * 440, s * 442), z, z + 104, m$window); next }
      holes[[row]] <- c(holes[[row]], list(ship_gap(mid, 64, z)))
      p("props/de_inferno/bed", b - 54, s * 330, z, 0, 46); p("props_c17/furnituredresser001a", b - 24, s * 262, z + 40, 180, 24)
      p("props/cs_office/sofa", a + 34, s * 330, z, 0, 46); p("props/cs_office/table_coffee", a + 84, s * 330, z, 0, 30)
      k$box(mid - 60, min(s * 270, s * 390), mid + 50, max(s * 270, s * 390), z, z + 0.5, m$rug)
      p("props/de_inferno/potted_plant2", b - 30, s * 408, z, 0, 24); p("props/de_tides/patio_chair2", mid + 70, s * 476, z, if (s < 0) 270 else 90, 17)
    }
  }
  for (x in c(-190, 100, 390)) for (q in c("south", "north")) holes[[q]] <- c(holes[[q]], list(list(x, 100, z + 48, z + 88, TRUE)))
  for (x in c(-960, -800)) for (q in c("south", "north")) holes[[q]] <- c(holes[[q]], list(list(x, 100, z + 48, z + 88, TRUE)))
  estate_wall(k, "x", -436, ship$fore, ship$aft - 8, z, top, m$white, holes$south); estate_wall(k, "x", 436, ship$fore, ship$aft - 8, z, top, m$white, holes$north)
  estate_wall(k, "y", ship$aft - 4, -440, 440, z, top, m$white, list(list(-148, 72, z + 48, z + 88, TRUE), list(148, 72, z + 48, z + 88, TRUE)))
  # Forward lounge, looking down on the mooring deck
  ship_front(k, -1130, 340, z, top, z + 32, z + 112)
  estate_wall(k, "y", -716, -432, 432, z, top, m$panel, list(ship_gap(-148, 90, z), ship_gap(148, 90, z)))
  for (y in c(-1, 1)) { p("props/cs_office/sofa", -1020, y * 250, z, if (y < 0) 150 else 210, 50); p("props/cs_office/sofa_chair", -930, y * 330, z, y * 40, 28); p("props/cs_office/table_coffee", -950, y * 250, z, 0, 30); ship_planter(k, -760, y * 400, z) }
  k$box(-900, -60, -876, 60, z, z + 44, m$polished, m$marble_light); for (y in c(-40, 0, 40)) p("props/cs_militia/barstool01", -920, y, z, y, 10)
  k$box(-760, -80, -720, 80, z, z + 110, m$polished, m$brass)
  for (x in c(-980, -800)) for (y in c(-250, 0, 250)) ship_lamp(k, x, y, top, 85)
  estate_wall(k, "y", -240, -432, 432, z, top, m$panel, list(ship_gap(-148, 84, z), ship_gap(0, 68, z, 112), ship_gap(148, 84, z)))
  estate_wall(k, "y", 444, -432, 432, z, top, m$panel, list(ship_gap(-148, 84, z), ship_gap(148, 84, z)))
  # Quiet lounge between the corridors at the stern
  for (y in c(-100, 100)) estate_wall(k, "x", y, 1232, 1420, z, top, m$wall, list(ship_gap(1330, 80, z)))
  estate_wall(k, "y", 1416, -96, 96, z, top, m$wall); p("props/cs_office/sofa", 1385, 0, z, 180, 46)
  for (y in c(-148, 148)) for (x in c(-620, -440, -290, 540, 740, 940, 1130, 1310, 1480)) ship_lamp(k, x, y, top, 66, 8)
  ship_lamp(k, 1320, 0, top, 75)
  k$goal("forward lounge", -850, 120, z)
  for (r in rows) for (i in which(r[[2]])) { at <- mean(r[[1]][i + 0:1]); w <- if (r[[3]] < 0) "south" else "north"; k$goal(sprintf("suite at %.0f %s", r[[1]][i], w), at, r[[3]] * 260, z); k$goal(sprintf("balcony at %.0f %s", r[[1]][i], w), at, r[[3]] * 474, z) }
}

# The slanting, glazed front of a deck
ship_front <- function(k, x, w, z, top, sill, head) {
  p <- rbind(c(ship$fore, -440), c(x, -w), c(x, w), c(ship$fore, 440))
  for (i in 1:3) { if (i == 2) ship_glazed(k, p[3, ], p[2, ], z, top, sill, head) else ship_glazed(k, p[i + 1, ], p[i, ], z, top, sill, head) }
}

# --- Observation lounge and restaurant ---------------------------------------------------------------

ship_lounge <- function(k) {
  m <- k$m; z <- ship$lounge; top <- ship$top - 12
  p <- function(...) ship_prop(k, ...)
  big <- c(list(ship_gap(-940, 56, z)), lapply(seq(-720, 1480, 220), function(x) list(x, 130, z + 48, z + 88, TRUE)))
  estate_wall(k, "x", -436, ship$fore, ship$aft - 8, z, top, m$white, big); estate_wall(k, "x", 436, ship$fore, ship$aft - 8, z, top, m$white, big)
  estate_wall(k, "y", ship$aft - 4, -440, 440, z, top, m$white, lapply(c(-330, -110, 110, 330), function(y) list(y, 130, z + 48, z + 88, TRUE)))
  # Observation lounge: glass all round the front, a bar in the middle
  ship_front(k, -1180, 300, z, top, z + 26, z + 118)
  k$box(-860, -110, -836, 110, z, z + 44, m$polished, m$marble_light); k$box(-780, -110, -756, 110, z, z + 112, m$polished, m$brass)
  for (i in 0:3) { k$box(-782, -90 + i * 50, -780, -58 + i * 50, z + 60, z + 98, m$glow_dim); p("props/cs_militia/barstool01", -880, -80 + i * 52, z, i * 50, 10) }
  for (y in c(-1, 1)) {
    p("props/cs_office/sofa", -1060, y * 170, z, 180, 50); p("props/cs_office/table_coffee", -1110, y * 170, z, 0, 30)
    p("props/cs_office/sofa", -900, y * 395, z, if (y < 0) 90 else 270, 50); p("props/cs_office/sofa", -620, y * 395, z, if (y < 0) 90 else 270, 50)
    p("props/cs_office/table_coffee", -900, y * 340, z, 90, 30); p("props/cs_office/sofa_chair", -700, y * 250, z, 90 * y, 28); ship_planter(k, -520, y * 230, z)
  }
  k$box(-1060, -20, -1020, 20, z, z + 0.5, m$rug)
  # Restaurant round the aft stairs, with the galley between the two halves
  estate_wall(k, "y", 444, -432, 432, z, top, m$panel, list(ship_gap(-260, 170, z, 120), ship_gap(260, 170, z, 120)))
  for (y in c(-104, 104)) estate_wall(k, "x", y, 660, 992, z, top, m$wall, list(ship_gap(if (y < 0) 720 else 900, 60, z)))
  estate_wall(k, "y", 664, -100, 100, z, top, m$wall)
  k$box(690, -18, 940, 18, z, z + 38, m$steel); for (x in c(780, 830, 880)) p("props/cs_militia/stove01", x, -84, z + 18, 90, 18); p("props/cs_militia/refrigerator01", 960, -76, z, 90, 26); p("props/cs_office/shelves_metal", 780, 86, z, 270, 30)
  draw_letters(k, "GALLEY", 820, -108, z + 114, 18, m$brass)
  for (x in c(540, 740, 940, 1140)) for (y in c(-360, -220, 220, 360)) if (!(x == 740 && abs(y) == 220)) ship_table(k, x, y, z)
  for (y in c(-300, -100, 100, 300)) ship_table(k, 1470, y, z); ship_table(k, 1330, -220, z); ship_table(k, 1330, 220, z)
  for (x in c(-1080, -940, -700, -540, -340)) for (y in c(-250, 250)) ship_lamp(k, x, y, top, 90)
  ship_lamp(k, -950, 0, top, 90); ship_lamp(k, -620, 0, top, 80)
  for (x in c(560, 760, 960, 1160, 1400)) for (y in c(-280, 280)) ship_lamp(k, x, y, top, 95)
  for (x in c(740, 900)) ship_lamp(k, x, 50, top, 80); ship_lamp(k, 1420, 0, top, 90)
  k$goal("observation lounge", -1130, 0, z); k$goal("upper restaurant", 1400, 40, z); k$goal("galley", 850, 50, z)
}

# --- Open deck ---------------------------------------------------------------------------------------

ship_top <- function(k) {
  m <- k$m; z <- ship$top
  p <- function(...) ship_prop(k, ...)
  # Rails right round, solid to knee height like the real thing
  rail <- function(a, b) { d <- (b - a) / sqrt(sum((b - a)^2)); len <- sqrt(sum((b - a)^2)); for (h in c(30, 50, 69)) k$panel(ship_strip(a, b, 3), z + h, z + h + 3, m$white)
    k$panel(ship_strip(a, b, 2), z, z + 14, m$white); n <- ceiling(len / 110); for (i in 0:n) { q <- a + d * min(len - 4, len * i / n); k$panel(ship_strip(q, q + d * 4, 4), z, z + 73, m$white) } }
  nose <- rbind(c(ship$fore, -440), c(-1224, -286), c(-1224, 286), c(ship$fore, 440))
  lad <- ship$ladder; e <- ship$aft - 4 # open at the three outside ladders
  rail(nose[1, ], c(lad - 24, -440)); rail(c(lad + 24, -440), c(e, -440)); rail(c(e, -440), c(e, -24)); rail(c(e, 24), c(e, 440)); rail(c(e, 440), c(lad + 24, 440)); rail(c(lad - 24, 440), nose[4, ]); rail(nose[4, ], nose[3, ]); rail(nose[3, ], nose[2, ]); rail(nose[2, ], nose[1, ])
  # Helipad
  disc <- function(r, h, mat) k$panel(ngon_xy(c(-930, 0), r, 24), z, z + h, mat)
  disc(232, 1, m$white); disc(218, 1.5, m$pad)
  for (y in c(-62, 46)) k$box(-1010, y, -850, y + 16, z + 1.5, z + 2, m$white); k$box(-938, -46, -922, 46, z + 1.5, z + 2, m$white)
  for (q in list(c(-1130, -250), c(-1130, 250), c(-720, -330), c(-720, 330))) { k$box(q[1] - 5, q[2] - 5, q[1] + 5, q[2] + 5, z, z + 20, m$yellow); k$box(q[1] - 3, q[2] - 3, q[1] + 3, q[2] + 3, z + 20, z + 25, m$glow) }
  p("props/de_nuke/crate_large", -760, -390, z, 4, 48); k$box(-760, 372, -640, 424, z, z + 50, m$orange, m$white) # fire-fighting store, clear of the ladder
  # Side decks: lockers, vents and bins to move between
  vent <- function(x, y, w = 30, h = 70) { k$box(x - w, y - 24, x + w, y + 24, z, z + h, m$white); k$box(x - w - 3, y - 27, x + w + 3, y + 27, z + h, z + h + 5, m$steel) }
  for (q in list(c(-120, -300), c(-20, 360), c(330, 300), c(900, -330), c(780, 320), c(1060, 250), c(1100, -260), c(-420, -390), c(-460, 390))) vent(q[1], q[2], if (abs(q[2]) > 350) 50 else 30, if (abs(q[2]) > 350) 46 else 74)
  # Pool, sunk into a raised sun deck
  k$box(430, -230, 790, 230, z, z + 16, m$deck_light); k$box(454, -206, 766, -130, z + 16, z + 32, m$deck_light); k$box(454, 130, 766, 206, z + 16, z + 32, m$deck_light)
  k$box(454, -130, 486, 130, z + 16, z + 32, m$deck_light); k$box(734, -130, 766, 130, z + 16, z + 32, m$deck_light)
  k$box(486, -130, 734, 130, z + 16, z + 16.5, m$tiles)
  k$water(486, -130, 734, 130, z + 16.5, z + 28)
  for (x in c(500, 560, 620, 680, 730)) for (y in c(-172, 172)) { k$box(x - 11, y - 30, x + 11, y + 30, z + 40, z + 44, m$white); k$box(x - 11, y + sign(y) * 24 - 4, x + 11, y + sign(y) * 24 + 4, z + 44, z + 62, m$white); k$box(x - 9, y - 26, x + 9, y + 26, z + 32, z + 40, m$white) }
  for (y in c(-300, 320)) { p("props/de_tides/patio_table2", 560, y, z, 0, 40); p("props/de_tides/patio_chair2", 500, y, z, 0, 16); p("props/de_tides/patio_chair2", 620, y, z, 180, 16) }
  # Poolside bar
  k$box(300, -400, 312, -282, z, z + 44, m$polished, m$marble_light); k$box(300, -282, 400, -270, z, z + 44, m$polished, m$marble_light)
  for (q in list(c(302, -398), c(302, -276), c(398, -276), c(398, -398))) k$box(q[1] - 4, q[2] - 4, q[1] + 4, q[2] + 4, z, z + 110, m$polished)
  k$box(286, -414, 412, -258, z + 110, z + 118, m$canvas); k$box(382, -396, 396, -352, z, z + 96, m$polished)
  ship_funnel(k, 850, z, m$white, m$navy)
  # Sports deck: one court across the ship. The crane reaches over it
  k$box(1262, -400, 1528, 400, z, z + 1, m$court)
  line <- function(x0, y0, x1, y1) k$box(x0, y0, x1, y1, z + 1, z + 1.5, m$white)
  line(1274, -388, 1278, 388); line(1512, -388, 1516, 388); line(1278, -388, 1512, -384); line(1278, 384, 1512, 388); line(1278, -2, 1512, 2)
  for (s in c(-1, 1)) {
    a <- function(p, q) sort(s * c(p, q))
    line(1345, a(270, 384)[1], 1349, a(270, 384)[2]); line(1441, a(270, 384)[1], 1445, a(270, 384)[2]); line(1349, a(270, 274)[1], 1441, a(270, 274)[2])
    k$box(1391, a(404, 412)[1], 1399, a(404, 412)[2], z, z + 125, m$steel); k$box(1362, a(396, 400)[1], 1428, a(396, 400)[2], z + 94, z + 137, m$white) # just clears the crane's arm
    k$box(1384, a(376, 396)[1], 1406, a(376, 396)[2], z + 102, z + 105, m$orange); k$box(1391, a(400, 404)[1], 1399, a(400, 404)[2], z + 116, z + 124, m$steel)
  }
  p("props/cs_militia/wood_bench", 1250, 200, z, 90, 14); k$box(1236, 250, 1262, 340, z, z + 54, m$steel); k$box(1236, -340, 1262, -250, z, z + 54, m$steel)
  k$box(1510, -120, 1544, -30, z, z + 46, m$white, m$steel); p("props/de_nuke/crate_small", 1500, 250, z, 8, 34)
  k$goal("helipad", -930, 0, z); k$goal("sports deck", 1390, 100, z); k$goal("sun deck", 470, -180, z + 32); k$goal("pool", 610, 0, z + 16); k$goal("pool bar", 350, -340, z)
  k$goal("bow rail", -1190, 0, z)
}

# The funnel, on the engine casing in front of a staircase that starts at x + 150
ship_funnel <- function(k, x, z, low, high) {
  m <- k$m
  k$box(x, -104, (x+142), 104, z, z + 140, low)
  k$loft(rect_xy(c((x-8), -112, (x+386), 112)), rect_xy(c((x+26), -96, (x+372), 96)), z + 140, z + 230, low)
  k$loft(rect_xy(c((x+26), -96, (x+372), 96)), rect_xy(c((x+46), -84, (x+364), 84)), z + 230, z + 300, high)
  k$loft(rect_xy(c((x+46), -84, (x+364), 84)), rect_xy(c((x+70), -72, (x+356), 72)), z + 300, z + 340, m$black)
  for (i in 0:2) { a <- rbind(c((x+100), -18), c((x+160), -18), c((x+160), 18), c((x+100), 18)); a[, 1] <- a[, 1] + i * 74; b <- a; b[, 1] <- b[, 1] + 22; k$loft(a, b, z + 340, z + 410, m$black) }
  for (y in c(-1, 1)) for (e in x + c(10, 80)) k$box(e, if (y < 0) -106 else 104, e + 50, if (y < 0) -104 else 106, z + 80, z + 126, m$louvre)
}

# The navigation bridge over the fore stairs, with open wings and the communications mast
ship_bridge <- function(k, z = ship$top, up = ship$bridge) {
  m <- k$m; roof <- up + 148
  p <- function(...) ship_prop(k, ...)
  # Lower house: two doors, forward to the helipad and aft to the pool
  estate_wall(k, "y", -604, -290, 290, z, up - 12, m$white, list(list(-220, 90, z + 46, z + 86, TRUE), ship_gap(0, 76, z), list(220, 90, z + 46, z + 86, TRUE)))
  estate_wall(k, "y", -226, -290, 290, z, up - 12, m$white, list(ship_gap(-150, 76, z), list(150, 90, z + 46, z + 86, TRUE)))
  for (y in c(-286, 286)) estate_wall(k, "x", y, -600, -230, z, up - 12, m$white, list(list(-420, 120, z + 46, z + 86, TRUE)))
  hole <- c(-510, 196, -290, 282)
  ship_flight(k, "x", -290, -510, 196, 282, z, up, 9, c(TRUE, FALSE))
  ship_floor(k, -640, -290, -222, 290, up, m$tiles_dark, list(hole), under = m$ceiling, draw = k$box)
  for (y in c(-1, 1)) { # open wings
    a <- sort(y * c(290, 432)); k$box(-640, a[1], -520, a[2], up - 12, up, m$white, m$deck)
    estate_rail(k, -640, a[1], -637, a[2], up, m$white)
    e <- if (y < 0) c(-432, -429) else c(429, 432); estate_rail(k, -640, e[1], -520, e[2], up, m$white)
    estate_rail(k, -523, if (y < 0) -432 else 290, -520, if (y < 0) -350 else 350, up, m$white) # the rest is open: a drop to the deck below
    k$box(-600, if (y < 0) -400 else 370, -576, if (y < 0) -370 else 400, up, up + 44, m$white, m$steel)
  }
  estate_rail(k, -510, 196, -290, 199, up, m$brass); estate_rail(k, -290, 196, -287, 282, up, m$brass)
  # Bridge: slanting glass across the front, consoles behind it
  ship_glazed(k, c(-636, 286), c(-636, -286), up, roof - 12, up + 40, up + 112)
  for (y in c(-286, 286)) estate_wall(k, "x", y, -628, -230, up, roof - 12, m$white, list(ship_gap(-560, 56, up), list(-360, 120, up + 46, up + 86, TRUE)))
  estate_wall(k, "y", -226, -290, 290, up, roof - 12, m$white, list(list(-150, 120, up + 46, up + 86, TRUE), list(60, 120, up + 46, up + 86, TRUE)))
  for (y in c(-180, 0, 180)) { k$box(-604, y - 62, -574, y + 62, up, up + 34, m$steel, m$dark); k$box(-606, y - 50, -598, y + 50, up + 34, up + 42, m$dark); p("props/cs_office/computer", -588, y + 24, up + 34, 0, 10, 0) }
  k$panel(ngon_xy(c(-530, 0), 10, 8), up, up + 38, m$brass); p("props/cs_office/chair_office", -536, 90, up, 200, 13); k$box(-420, -120, -340, -60, up, up + 38, m$polished, m$chart)
  p("props/cs_office/file_cabinet1", -250, -250, up, 90, 14); p("props/cs_office/shelves_metal", -250, 120, up, 180, 30)
  ship_floor(k, -652, -300, -216, 300, roof, m$white, draw = k$box)
  # Radio room below
  k$box(-560, -270, -440, -240, z, z + 32, m$polished); p("props/cs_office/computer", -500, -256, z + 32, 90, 10, 0); p("props/cs_office/chair_office", -500, -215, z, 260, 13)
  for (x in c(-560, -420)) for (y in c(-190, 190)) ship_lamp(k, x, y, up - 12, 80); ship_lamp(k, -250, 130, up - 12, 70, 10)
  for (y in c(-200, 0, 200)) { ship_lamp(k, -540, y, roof - 12, 75); ship_lamp(k, -340, y * 0.8, roof - 12, 75) }
  # Communications tower
  k$loft(rect_xy(c(-460, -44, -372, 44)), rect_xy(c(-436, -20, -396, 20)), roof, roof + 120, m$white); k$box(-424, -8, -408, 8, roof + 120, roof + 300, m$white)
  for (h in c(90, 150, 210)) k$box(-420, -120 + h / 4, -412, 120 - h / 4, roof + h, roof + h + 6, m$white)
  k$box(-470, -6, -362, 6, roof + 132, roof + 142, m$white); k$box(-426, -60, -406, 60, roof + 186, roof + 200, m$steel) # radar scanners
  for (y in c(-70, 70)) k$box(-418, y - 1, -414, y + 1, roof + 156, roof + 250, m$dark)
  for (y in c(-190, 190)) { # satellite domes
    k$box(-330, y - 8, -314, y + 8, roof, roof + 24, m$white)
    for (i in 1:5) k$panel(ngon_xy(c(-322, y), c(30, 44, 48, 44, 28)[i], 12), roof + 24 + 16 * (i - 1), roof + 24 + 16 * i, m$white)
  }
  p("props_rooftop/roof_dish001", -560, 200, roof, 180, 30); p("props_rooftop/roof_dish001", -560, -200, roof, 200, 30)
  k$goal("navigation bridge", -520, -140, up); k$goal("bridge wing north", -560, 340, up); k$goal("bridge wing south", -560, -340, up); k$goal("radio room", -520, 150, z)
}

# --- On the quay -----------------------------------------------------------------------------------------

# A harbour crane with ladders inside its tower and an arm you can walk along (local +y), open at
# its end. size = height of the arm, its reach from the tower
ship_crane <- function(k, f) {
  m <- k$m; reach <- f$size[[1]]; lev <- c(0, unlist(f$size)[-(1:2)]); n <- length(lev) - 1; h <- lev[n + 1]; w <- 90; d <- 70
  for (x in c(-w - 8, w)) for (y in c(-d - 8, d)) k$box(x, y, x + 8, y + 8, 0, h + 110, m$yellow)
  # One ladder from the catwalk to the top, up a well on the east side. Every landing wraps round
  # the well, so a climber can step off sideways on the way
  for (i in seq_len(n)) {
    z <- lev[i + 1]
    k$box(-w, -d, if (i == 1) w else 30, d, z - 8, z, m$yellow, m$grate, deck = TRUE)
    if (i > 1) {
      for (y in c(-1, 1)) k$box(30, min(y * 34, y * d), w, max(y * 34, y * d), z - 8, z, m$yellow, m$grate, deck = TRUE)
      k$ladder(29, -14, 36, 14, lev[i], if (i == n) z + 2 else z) # drawn floor by floor, but without a break
    }
    for (y in c(-d - 4, d)) { if (i < n || y < 0) k$box(-w, y, w, y + 4, z - 12, z - 4, m$yellow); if (i < n || y < 0) k$box(-w, y, w, y + 4, z, z + 46, m$yellow) } # plates to duck behind
    for (x in c(-w - 4, w)) {
      k$box(x, -d, x + 4, d, z - 12, z - 4, m$yellow)
      if (i == 1 && x < 0) for (q in list(c(-d, -38), c(38, d))) k$box(x, q[1], x + 4, q[2], z, z + 46, m$yellow) else k$box(x, -d, x + 4, d, z, z + 46, m$yellow)
    }
    if (i == 1) { # joined to the catwalk, so railed like it
      for (y in c(-d - 4, d)) k$box(-w, y, w, y + 4, z + 69, z + 72, m$yellow); k$box(w, -d, w + 4, d, z + 69, z + 72, m$yellow)
      for (q in list(c(-d, -38), c(38, d))) k$box(-w - 4, q[1], -w, q[2], z + 69, z + 72, m$yellow)
    }
    k$goal(sprintf("landing %d", i), -50, 45, z)
  }
  for (y in c(-18, 14)) k$box(30.5, y, 34, y + 4, lev[2], h, m$dark)
  for (z in seq(lev[2] + 10, h - 12, 12)) k$box(30.5, -14, 33, 14, z, z + 3, m$dark)
  # Arm
  k$box(-38, d, 38, reach, h - 10, h, m$yellow, m$grate); k$box(-60, d, -42, d + 4, h, h + 46, m$yellow); k$box(42, d, 60, d + 4, h, h + 46, m$yellow); k$box(-w, d, -60, d + 4, h, h + 46, m$yellow); k$box(60, d, w, d + 4, h, h + 46, m$yellow)
  for (x in c(-42, 38)) { k$box(x, d, x + 4, reach, h - 10, h + 46, m$yellow); k$box(x, reach - 4, x + 4, reach, h + 46, h + 80, m$yellow) }
  # Counterweight, cab roof, stay and hook
  k$box(-46, -d - 190, 46, -d - 4, h - 14, h, m$yellow); k$box(-60, -d - 200, 60, -d - 110, h - 50, h - 14, m$grey)
  k$box(-w - 8, -d - 8, w + 8, d + 8, h + 110, h + 118, m$yellow); k$box(-10, -10, 10, 10, h + 118, h + 250, m$yellow)
  k$slope(c(0, 0), c(0, reach - 40), 6, h + 244, h + 120, 5, m$dark); k$slope(c(0, 0), c(0, -d - 180), 6, h + 244, h + 6, 5, m$dark)
  k$box(-3, reach - 42, 3, reach - 36, h + 76, h + 118, m$dark); k$box(-42, reach - 42, 42, reach - 36, h + 74, h + 80, m$yellow)
  {
    foot <- f$size[[2]] # a ladder from the end of the arm to the deck below
    k$ladder(-14, reach - 3, 14, reach + 4, foot, h + 2)
    for (z in seq(foot + 10, h - 12, 12)) k$box(-14, reach - 1, 14, reach + 1, z, z + 3, m$dark)
    for (x in c(-18, 14)) k$box(x, reach - 1, x + 4, reach + 2, foot, h - 10, m$dark)
  }
  k$goal("end of the arm", 0, reach - 30, h)
}

# A shipping container of plain panels: size = height off the ground it starts at
ship_container <- function(k, f) {
  m <- k$m; z <- if (is.null(f$size)) 0 else f$size[[1]]; mat <- m[[if (is.null(f$color)) "red" else f$color]]
  k$box(-192, -62, 192, 62, z, z + 124, mat)
  for (x in c(-194, 186)) for (y in c(-64, 56)) k$box(x, y, x + 8, y + 8, z, z + 126, m$dark)
  for (y in c(-65, 62)) for (x in seq(-170, 170, 34)) k$box(x, y, x + 12, y + 3, z + 8, z + 118, mat)
}

# A way out of the water: a ladder on a quay wall; local +x is the sea
ship_sea_ladder <- function(k, f) k$rungs(0, -14, 14, -130, 0, 1)

# The raised platform the CTs start on, and the ways off it: a covered boarding ramp down to the
# lobby door, a catwalk to the crane, and stairs to the quay. Drawn in the ship's coordinates.
# size = height of the platform
ship_platform <- function(k, f) {
  m <- k$m; z <- f$size[[1]]; y0 <- f$size[[2]] # y0 = how far back the platform reaches
  deck <- function(x0, y0, x1, y1) k$box(x0, y0, x1, y1, 0.1, z, m$grey, m$paving, deck = TRUE)
  deck(560, y0, 1180, y0 + 330); deck(560, y0 + 330, 760, -1290); deck(430, -1290, 870, -1120)
  # Low walls to duck behind and shoot over, with a slim rail on top so hostages don't hop them
  low <- function(x0, y0, x1, y1, lo = z) {
    k$box(x0, y0, x1, y1, lo, lo + 46, m$white, m$navy); k$box(x0, y0, x1, y1, lo + 69, lo + 72, m$brass)
    for (x in unique(c(x0, x1 - 4))) for (y in unique(c(y0, y1 - 4))) k$box(x, y, x + 4, y + 4, lo + 46, lo + 69, m$brass)
  }
  low(430, -1128, 690, -1120); low(770, -1128, 870, -1120); low(862, -1290, 870, -1128); low(430, -1290, 438, -1234); low(430, -1146, 438, -1128)
  low(760, y0 + 322, 1180, y0 + 330)
  # Ramp down to the west, a landing, then straight to the ship
  ramp <- function(a, b, wide, za, zb) {
    d <- (b - a) / sqrt(sum((b - a)^2)); n <- c(-d[2], d[1]) * (wide / 2 - 2)
    k$slope(a, b, wide, za, zb, 8, m$steel)
    for (s in c(-1, 1)) { k$slope(a + n * s, b + n * s, 4, za + 40, zb + 40, 40, m$hull); k$slope(a + n * s, b + n * s, 4, za + 73, zb + 73, 3, m$brass) }
  }
  half <- round(z - (z - ship$hall) * 0.38)
  tx <- f$size[[5]]; hall <- ship$hall # where the ramp turns north: further west is a longer way in
  ramp(c(430, -1190), c(tx + 56, -1190), 88, z, half)
  k$box(tx - 56, -1234, tx + 56, -1146, half - 8, half, m$steel, deck = TRUE); estate_rail(k, tx - 56, -1234, tx + 56, -1231, half, m$white)
  ramp(c(tx, -1146), c(tx, -620), 112, half, hall)
  for (y in c(-1140, -880, -630)) { top <- half + (hall - half) * (y + 1146) / 526; for (x in tx + c(-60, 56)) k$box(x - 4, y - 4, x + 4, y + 4, 0.1, top + 126, m$white) }
  k$slope(c(tx, -1146), c(tx, -620), 128, half + 130, hall + 130, 5, m$navy)
  # Along a covered landing stage beside the ship, then in at the door
  k$box(tx - 56, -620, 160, -508, hall - 8, hall, m$steel, deck = TRUE); k$box(40, -508, 160, -474, hall - 8, hall, m$steel, deck = TRUE)
  k$box(tx - 64, -620, 168, -500, hall + 125, hall + 130, m$navy)
  estate_rail(k, tx + 56, -620, 160, -617, hall, m$white); estate_rail(k, tx - 56, -511, 40, -508, hall, m$white)
  estate_rail(k, tx - 56, -620, tx - 53, -508, hall, m$white); estate_rail(k, 157, -620, 160, -446, hall, m$white); estate_rail(k, 40, -508, 43, -446, hall, m$white)
  for (x in c(tx - 50, 30, 150)) for (y in c(-614, -514)) k$box(x - 4, y - 4, x + 4, y + 4, 0.1, if (x == 30 && y > -600) hall - 8 else hall + 125, m$white)
  # Catwalk to the crane's first landing
  cat <- f$size[[3]]; east <- f$size[[4]]
  k$box(690, -1120, 770, cat + 38, z - 8, z, m$steel, m$grate, deck = TRUE); k$box(770, cat - 38, east, cat + 38, z - 8, z, m$steel, m$grate, deck = TRUE)
  low(690, -1120, 694, cat + 38); low(690, cat + 34, east, cat + 38); low(766, -1120, 770, cat - 38); low(766, cat - 38, east, cat - 34)
  for (x in c(700, 960, 1180)) for (y in c(-30, 30)) k$box(x - 5, cat + y - 5, x + 5, cat + y + 5, 0.1, z - 8, m$yellow)
  # Stairs down to the quay from the turn in the ramp: the long way round to the stern
  ship_flight(k, "x", tx - 292, tx - 56, -1234, -1146, 0, half, 10)
  k$goal("start", 900, y0 + 160, z); k$goal("front edge", 600, -1180, z); k$goal("boarding ramp", tx, -1190, half)
}

# --- Outside the hull -------------------------------------------------------------------------------------

# Walkways along both sides at cabin level, joining the bow deck to the stern deck; ladders from
# them up to the open deck, with a landing and a side door to the lounge on the way; and a ladder
# up the stern
ship_outside <- function(k) {
  m <- k$m; z <- ship$cabins; s <- ship; out <- 512; lad <- s$ladder; mid <- s$lounge
  slab <- function(x0, y0, x1, y1, z) k$box(x0, min(y0, y1), x1, max(y0, y1), z - 8, z, m$white, m$deck, deck = TRUE)
  for (e in c(-1, 1)) {
    rail_x <- function(x0, x1, y, z) estate_rail(k, x0, min(e * y, e * (y - 3)), x1, max(e * y, e * (y - 3)), z, m$white)
    rail_y <- function(y0, y1, x, z) estate_rail(k, x, min(e * c(y0, y1)), x + 3, max(e * c(y0, y1)), z, m$white)
    slab(-1040, e * 446, s$aft, e * out, z)
    slab(-1108, e * 438, -1040, e * out, z); end <- s$aft + if (e < 0) 54 else 64; slab(s$aft, e * 330, end, e * out, z) # the crew stairs arrive beside it
    # Wider platform under the ladder, standing out over the quay
    slab(-1000, e * out, -740, e * 590, z)
    rail_x(-1108, -1000, out, z); rail_x(-740, end, out, z); rail_x(-1000, -740, 590, z)
    rail_y(out, 590, -1000, z); rail_y(out, 590, -743, z); rail_y(442, out, -1108, z)
    if (e > 0) rail_y(330, out, end - 3, z) else rail_y(400, out, end - 3, z)
    for (x in seq(-600, 1500, 300)) k$slope(c(x, e * 440), c(x, e * (out - 4)), 8, z - 40, z - 8, 24, m$white) # brackets
    # First ladder, up the outer edge of the landing beside the lounge
    slab(-1000, e * 446, -770, e * out, mid)
    a <- lad - 120 # the two ladders stand apart, so nobody falls all the way
    rail_x(-1000, a - 24, out, mid); rail_x(a + 24, -770, out, mid); rail_y(446, out, -1000, mid); rail_y(446, out, -773, mid)
    ship_wall_ladder(k, a, e * out, e, z, mid)
    # Second, up the ship's side from the landing to the open deck
    ship_wall_ladder(k, lad, e * 446, e, mid, s$top)
    where <- if (e < 0) "south" else "north"
    k$goal(paste("walkway", where), 200, e * 480, z); k$goal(paste("side landing", where), -900, e * 478, mid); k$goal(paste("side platform", where), -780, e * 550, z)
  }
  ship_wall_ladder(k, 0, s$aft, 2, z, s$top)
}

# A ladder on a face at y (e = -1 looks south, 1 north) or, with e = 2, on a face at x = y looking aft
ship_wall_ladder <- function(k, x, y, e, z0, z1) {
  m <- k$m
  put <- function(a0, a1, out, lo, hi, mat = NULL) {
    r <- if (e == 2) c(y, a0, y + out, a1) else c(a0, min(y, y + e * out), a1, max(y, y + e * out))
    if (is.null(mat)) k$ladder(r[1], r[2], r[3], r[4], lo, hi) else k$box(r[1], r[2], r[3], r[4], lo, hi, mat)
  }
  put(x - 14, x + 14, 6, z0, z1 + 2)
  for (h in seq(z0 + 10, z1 - 6, 12)) put(x - 14, x + 14, 3, h, h + 3, m$steel)
  for (s in c(x - 18, x + 14)) put(s, s + 4, 4, z0, z1, m$steel)
}

# Crew stairs from the quay up to the stern deck, along local +y. size = width, run
ship_crew_stairs <- function(k, f) {
  m <- k$m; w <- f$size[[1]] / 2; run <- f$size[[2]]; up <- ship$cabins; n <- 15
  for (i in seq_len(n)) k$box(-w, run * (i - 1) / n, w, run * i / n, max(0.1, up * i / (n + 1) - 24), up * i / (n + 1), m$steel, m$grate)
  end <- run + f$size[[3]]
  k$box(-w, run, w, end, up - 8, up, m$steel, m$grate, deck = TRUE)
  for (x in c(-w, w - 3)) { for (h in c(24, 48, 75)) k$slope(c(x + 1.5, 0), c(x + 1.5, run), 3, 8 + h, up + h, 3, m$white); estate_rail(k, x, run, x + 3, end, up, m$white) }
  for (x in c(-w + 6, w - 6)) k$box(x - 6, run + 4, x + 6, run + 16, 0, up - 8, m$steel)
  k$goal("top", 0, run + 40, up)
}

# A plain harbour building that nobody goes into: brick or tin over a concrete foot, with high windows.
# parapet = a low wall round the roof (see coast_parapet), for a building people can get on to; then
# back = height of a wall on the south side instead, ladders = places (x) on the north face, and
# clutter = [what, x, y] things to hide behind
ship_warehouse <- function(k, f) {
  m <- k$m; w <- f$size[[1]] / 2; d <- f$size[[2]] / 2; h <- f$size[[3]]
  k$mass(-w, -d, w, d, 0, h, m[[f$color]], m$roof)
  k$box(-w - 2, -d - 2, w + 2, d + 2, 0, 24, m$grey); k$box(-w - 6, -d - 6, w + 6, d + 6, h, h + 12, m$grey)
  if (d < 60) return(invisible())
  for (s in c(-1, 1)) {
    for (y in seq(-d + 110, d - 110, length.out = max(1, floor(d / 110)))) k$box(min(s * w, s * (w + 2)), y - 50, max(s * w, s * (w + 2)), y + 50, h - 120, h - 60, m$window)
    for (up in if (h > 600) c(h - 120, h - 380) else h - 120) for (x in seq(-w + 110, w - 110, length.out = max(1, floor(w / 110)))) if (s < 0 || !any(abs(x - unlist(f$ladders)) < 72)) k$box(x - 50, min(s * d, s * (d + 2)), x + 50, max(s * d, s * (d + 2)), up, up + 60, m$window)
  }
  if (is.null(f$parapet)) return(invisible())
  top <- h + 12; wall <- m[[f$color]]
  coast_parapet(k, f$parapet, w, d, top, wall)
  if (!is.null(f$back)) { k$box(-w - 3, -d - 3, w + 3, -d + 5, top, top + f$back, wall); k$box(-w - 6, -d - 6, w + 6, -d + 8, top + f$back, top + f$back + 4, m$grey) }
  for (x in unlist(f$ladders)) { k$box(x - 24, d + 6, x + 24, d + 7, 24, h, m$grey); ship_wall_ladder(k, x, d + 7, 1, 0, top) }
  for (q in f$clutter) {
    x <- q[[2]]; y <- q[[3]]
    switch(q[[1]],
      cooler = { k$box(x - 52, y - 30, x + 52, y + 30, top, top + 8, m$dark); k$box(x - 48, y - 27, x + 48, y + 27, top + 8, top + 58, m$white); for (a in c(-24, 24)) k$panel(ngon_xy(c(x + a, y), 18, 10), top + 58, top + 62, m$dark)
        for (a in c(-27, 25)) k$box(x - 42, y + a + if (a < 0) -2 else 2, x + 42, y + a + if (a < 0) 0 else 4, top + 16, top + 50, m$louvre) },
      skylight = { k$box(x - 70, y - 36, x + 70, y + 36, top, top + 30, wall); k$box(x - 64, y - 30, x + 64, y + 30, top + 30, top + 33, m$window) },
      tank = { for (a in c(-26, 20)) for (b in c(-26, 20)) k$box(x + a, y + b, x + a + 6, y + b + 6, top, top + 30, m$dark); k$panel(ngon_xy(c(x, y), 40, 12), top + 30, top + 118, m$rust); k$panel(ngon_xy(c(x, y), 43, 12), top + 118, top + 124, m$grey) },
      stair = { k$box(x - 60, y - 44, x + 60, y + 44, top, top + 110, wall); k$box(x - 66, y - 50, x + 66, y + 50, top + 110, top + 116, m$grey); k$box(x - 24, y + 44, x + 24, y + 46, top, top + 92, m$door) },
      stop("No such thing for a roof: ", q[[1]]))
  }
  k$goal("roof", unlist(f$ladders)[1], d - 40, top)
}
