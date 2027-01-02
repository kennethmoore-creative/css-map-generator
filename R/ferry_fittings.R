# A car ferry on the open sea, drawn with the kit in R/playground.R and the tools in
# R/ship_fittings.R. Local x runs from the bow (-1820) to the stern (2000), y from the south side
# (-440) to the north (440). Heights are above the lower car deck.

ferry <- list(engine = -260, catwalk = -130, lower = 0, upper = 160, lounge = 320, top = 472, bridge = 624, # floors
              water = -120, bow = -1100, fore = -900, aft = 2000,
              room = c(-300, 1500),                                  # the engine room, front to back
              core_fore = c(-470, -246), core_mid = c(560, 784),     # the two enclosed staircases
              hatch = c(1356, -240, 1436, -196),                     # open on its south side: ladder from the lower car deck to the engine room
              hatch_fore = c(-296, 20, -252, 100),                   # and another at the bow end
              stair = c(-270, -130, -40, -40),                       # front stairs to the engine room, clear of the foot of the car ramp
              trunk = c(1780, 296, 1860, 340))                       # crew ladder from the open deck to the upper car deck

ferry_ship <- function(k, f) {
  ferry_hull(k, f); ferry_bow(k); ferry_slabs(k)
  ship_core(k, ferry$core_fore, c(ferry$upper, ferry$lounge, ferry$top))
  ship_core(k, ferry$core_mid, c(ferry$engine, ferry$lower, ferry$upper, ferry$lounge, ferry$top))
  ferry_engine(k); ferry_cars(k); ferry_lounge(k); ferry_top(k)
  ship_bridge(k, ferry$top, ferry$bridge)
}

# --- Hull ------------------------------------------------------------------------------------------

ferry_hull <- function(k, f) {
  m <- k$m; s <- ferry; low <- -330; line <- -130 # red below, blue above
  a <- s$room[1]; b <- s$room[2]
  k$mass(s$bow, -440, s$aft, 440, low, -272, m$red)
  k$mass(a, -400, b, 400, -272, s$engine, m$dark, m$plate, deck = TRUE)
  for (z in list(list(-272, line, m$red), list(line, -12, m$hull))) {
    k$mass(s$bow, -440, a, 440, z[[1]], z[[2]], z[[3]]); k$mass(b, -440, s$aft, 440, z[[1]], z[[2]], z[[3]])
    for (y in list(c(-440, -400), c(400, 440))) k$mass(a, y[1], b, y[2], z[[1]], z[[2]], z[[3]])
  }
  # Sides of the car decks, with a pilot door near the front on each side
  for (y in list(c(-440, -432), c(432, 440))) {
    k$mass(s$fore, y[1], -780, y[2], -12, 200, m$hull); k$mass(-700, y[1], s$aft, y[2], -12, 200, m$hull)
    k$mass(-780, y[1], -700, y[2], -12, 0, m$hull); k$mass(-780, y[1], -700, y[2], 108, 200, m$hull)
    k$mass(s$fore, y[1], s$aft, y[2], 200, s$lounge - 12, m$white)
    o <- if (y[1] < 0) c(-446, -440) else c(440, 446)
    k$box(-786, o[1], -780, o[2], 0, 114, m$yellow); k$box(-700, o[1], -694, o[2], 0, 114, m$yellow); k$box(-780, o[1], -700, o[2], 108, 114, m$yellow)
    w <- if (y[1] < 0) c(-442, -440) else c(440, 442)
    for (x in seq(-500, 1900, 160)) k$box(x - 36, w[1], x + 36, w[2], 226, 276, m$window) # blind windows along the car deck
    k$box(s$fore, w[1], s$aft, w[2], 200, 210, m$red)
    # Ladders up from the boats: to the pilot door, and further forward to the bow deck
    e <- sign(y[1]); for (x in c(-760, -720)) ferry_sea_ladder(k, x, e, s$lower) # two abreast, or the bots jam
     ferry_sea_ladder(k, -1000, e, s$upper)
  }
  k$mass(s$aft - 8, -432, s$aft, 432, -12, s$lounge - 12, m$hull)
  k$box(s$aft, -300, s$aft + 6, 300, 0, 180, m$steel); for (y in seq(-250, 250, 100)) k$box(s$aft + 6, y - 6, s$aft + 12, y + 6, 0, 180, m$yellow) # stern ramp, shut
  # Front wall of the car decks, with the bow door open above the winches
  k$mass(s$fore, -432, s$fore + 8, 432, -12, 148, m$white)
  k$mass(s$fore, -432, s$fore + 8, -130, 148, 308, m$white); k$mass(s$fore, 130, s$fore + 8, 432, 148, 308, m$white)
  k$mass(s$fore, -130, s$fore + 8, 130, 296, 308, m$white)
  for (y in c(-138, 130)) k$box(s$fore - 6, y, s$fore, y + 8, 160, 304, m$yellow); k$box(s$fore - 6, -130, s$fore, 130, 296, 304, m$yellow)
  draw_letters(k, f$text, 640, -440, 40, 110, m$white)
}

# Up the side from a boat. The rungs run on under water, but swimmers climb into the boat first
ferry_sea_ladder <- function(k, x, e, top) {
  ship_wall_ladder(k, x, e * 440, e, ferry$water + 6, top)
  for (z in seq(ferry$water - 60, ferry$water, 12)) { q <- sort(e * c(440, 443)); k$box(x - 14, q[1], x + 14, q[2], z, z + 3, k$m$steel) }
}

ferry_bow <- function(k) {
  m <- k$m; s <- ferry; z <- s$upper; p <- function(...) ship_prop(k, ...)
  k$mass(s$bow, -440, s$fore, 440, -12, z, m$hull, m$green_deck, deck = TRUE)
  at <- c(s$bow, -1300, -1500, -1660, -1770, -1820); wide <- c(440, 405, 310, 185, 70, 8)
  foot <- c(s$bow, -1300, -1480, -1600, -1660, -1690); thin <- c(440, 350, 210, 85, 40, 8)
  low <- -330; line <- -130; mix <- (line - low) / (z - low)
  mid <- round(foot + (at - foot) * mix); half <- round(thin + (wide - thin) * mix)
  quad <- function(x, w, i) rbind(c(x[i + 1], -w[i + 1]), c(x[i], -w[i]), c(x[i], w[i]), c(x[i + 1], w[i + 1]))
  wall <- function(q, p) { # bulwark as high as a ducking player, with a slim rail above
    k$panel(ship_strip(q, p, 10), z, z + 50, m$hull); k$panel(ship_strip(q, p, 10), z + 69, z + 72, m$white)
  }
  for (i in 1:5) {
    k$loft(quad(foot, thin, i), quad(mid, half, i), low, line, m$red)
    k$loft(quad(mid, half, i), quad(at, wide, i), line, z, m$hull, m$green_deck, deck = TRUE)
    wall(c(at[i], -wide[i]), c(at[i + 1], -wide[i + 1])); wall(c(at[i + 1], wide[i + 1]), c(at[i], wide[i]))
  }
  for (x in list(c(s$bow, -1030), c(-970, s$fore))) { wall(c(x[2], -440), c(x[1], -440)); wall(c(x[1], 440), c(x[2], 440)) } # open at the ladders
  k$panel(ngon_xy(c(-1690, 0), 44, 8), low + 60, -170, m$red) # the bulb, under water
  # Winches, windlass, bollards and the foremast
  for (y in c(-1, 1)) {
    p("props_industrial/winch_deck", -1330, y * 120, z, 0, 46); p("props_industrial/winch_stern", -1420, y * 215, z, 90, 44)
    k$box(-1570, min(y * 40, y * 130), -1480, max(y * 40, y * 130), z, z + 10, m$steel)
    k$panel(ngon_xy(c(-1525, y * 85), 30, 10), z + 10, z + 44, m$green); k$panel(ngon_xy(c(-1525, y * 85), 38, 10), z + 44, z + 50, m$steel)
    for (x in c(-1340, -1610)) for (d in c(-16, 16)) k$panel(ngon_xy(c(x + d, y * (if (x < -1600) 100 else 300)), 9, 8), z, z + 30, m$yellow)
  }
  p("props/de_nuke/crate_small", -1180, -60, z, 12, 34); p("props/de_train/pallet_barrels", -1190, 60, z, 30, 34)
  k$box(-1690, -12, -1666, 12, z, z + 200, m$white); k$box(-1684, -60, -1672, 60, z + 160, z + 167, m$white)
  # Stairs either side of the bow door, up to a balcony in front of the lounge
  for (y in c(-290, 200)) ship_flight(k, "x", -1260, -1000, y, y + 90, z, s$lounge, 9)
  k$box(-1000, -432, s$fore, 432, s$lounge - 12, s$lounge, m$white, m$green_deck, deck = TRUE)
  for (y in c(-420, -320, 320, 420)) k$box(-926, y - 6, -914, y + 6, z, s$lounge - 12, m$white)
  for (r in list(c(-432, -290), c(-200, 200), c(290, 432))) estate_rail(k, -1000, r[1], -997, r[2], s$lounge, m$white)
  for (y in c(-432, 429)) estate_rail(k, -996, y, s$fore - 6, y + 3, s$lounge, m$white)
  for (y in c(-300, 0, 300)) k$light(-960, y, s$lounge - 30, 60)
  k$goal("bow deck", -1440, 0, z); k$goal("balcony", -950, 0, s$lounge)
}

# --- Floors ----------------------------------------------------------------------------------------

ferry_slabs <- function(k) {
  m <- k$m; s <- ferry; lip <- 446
  core <- function(c) c(c[1] - 4, -96, c[2] - 60, 96) # edges end inside the stairwell walls, or they flicker
  fore <- core(s$core_fore); mid <- core(s$core_mid)
  ship_floor(k, s$fore + 8, -432, s$aft - 8, 432, s$lower, m$road, list(mid, s$hatch, s$hatch_fore, s$stair), under = m$pipe_grey)
  ship_floor(k, s$fore, -lip, s$aft, lip, s$lounge, m$carpet, list(fore, mid, s$trunk))
  ship_floor(k, s$fore - 12, -lip, s$aft, lip, s$top, m$green_deck, list(fore, mid, s$trunk))
  # Crew quarters nobody enters fill the stern end of the lounge deck, round the ladder trunk
  t <- s$trunk; z <- c(s$lounge, s$top - 12)
  for (r in list(c(1300, -440, t[1], 440), c(t[3], -440, s$aft, 440), c(t[1], -440, t[3], t[2]), c(t[1], t[4], t[3], 440))) k$mass(r[1], r[2], r[3], r[4], z[1], z[2], m$white)
  for (y in c(-1, 1)) for (x in seq(1380, 1940, 110)) k$box(x - 30, min(y * 440, y * 442), x + 30, max(y * 440, y * 442), z[1] + 46, z[1] + 88, m$window)
}

# --- Engine room -------------------------------------------------------------------------------------

ferry_engine <- function(k) {
  m <- k$m; s <- ferry; z <- s$engine; c1 <- s$catwalk; top <- s$lower - 12; a <- s$room[1]; b <- s$room[2]
  p <- function(...) ship_prop(k, ...)
  # Lining, ribs and pipes along the hull
  for (y in c(-400, 396)) k$box(a, y, b, y + 4, z, top, m$engine_wall)
  k$box(a, -396, a + 4, 396, z, top, m$engine_wall); k$box(b - 4, -396, b, 396, z, top, m$engine_wall)
  for (x in seq(a + 150, b - 100, 200)) for (y in c(-396, 386)) k$box(x, y, x + 10, y + 10, z, top, m$pipe_grey)
  for (q in list(c(-384, -24, 10), c(-366, -30, 7), c(374, -26, 12), c(352, -34, 8), c(60, -26, 9), c(-60, -32, 7)))
    for (x in if (abs(q[1]) < 100) list(c(if (q[1] < 0) -30 else -200, 546), c(800, b - 4)) else list(c(a + 4, b - 4))) k$box(x[1], q[1] - q[3], x[2], q[1] + q[3], q[2] + top - q[3], q[2] + top + q[3], if (q[3] > 9) m$orange else m$pipe_grey)
  # Front stairs: down to the catwalk, then back under themselves to the floor
  h <- s$stair
  ship_flight(k, "x", h[3], h[1], h[2], h[4], c1, s$lower, 8)
  ship_flight(k, "x", -260, -40, -250, -165, z, c1, 8)
  for (y in c(h[2] - 3, h[4])) estate_rail(k, h[1], y, h[3], y + 3, s$lower, m$yellow); estate_rail(k, h[3], h[2] - 3, h[3] + 3, h[4] + 3, s$lower, m$yellow)
  # Catwalks: along the south side, across the back and along the north side
  walk <- function(x0, y0, x1, y1) k$box(x0, y0, x1, y1, c1 - 8, c1, m$steel, m$grate, deck = TRUE)
  rail <- function(x0, y0, x1, y1) estate_rail(k, x0, y0, x1, y1, c1, m$yellow)
  walk(-40, -396, 60, -40); walk(60, -396, 1350, -306); walk(1350, -396, 1440, 396); walk(700, 306, 1350, 396)
  rail(60, -309, 1350, -306); rail(57, -306, 60, -40); rail(-40, -43, 57, -40); rail(-40, -396, -37, -253); rail(-40, -162, -37, -133); for (y in c(-145, -52)) k$box(46, y, 54, y + 8, z, c1 - 8, m$pipe_grey)
  rail(1350, -306, 1353, 306); rail(700, 306, 1350, 309); rail(1437, -396, 1440, 36); rail(1437, 84, 1440, 396)
  ship_flight(k, "x", 480, 700, 306, 396, z, c1, 8, c(TRUE, FALSE))
  for (x in seq(200, 1300, 220)) { k$box(x - 4, -312, x + 4, -304, z, c1 - 8, m$pipe_grey); if (x > 750) k$box(x - 4, 304, x + 4, 312, z, c1 - 8, m$pipe_grey) }
  ship_wall_ladder(k, 60, 1440, 2, z, c1) # off the back of the crosswalk
  # Ladder from the hatch in the car deck
  t <- s$hatch; x <- (t[1] + t[3]) / 2; k$box(x - 24, t[2] - 4, x + 24, t[2], c1, top, m$steel); ship_wall_ladder(k, x, t[2], 1, c1, s$lower)
  for (q in list(c(t[1] - 3, t[2], t[1], t[4]), c(t[3], t[2], t[3] + 3, t[4]), c(t[1] - 3, t[4], t[3] + 3, t[4] + 3))) estate_rail(k, q[1], q[2], q[3], q[4], s$lower, m$yellow)
  t <- s$hatch_fore; ship_wall_ladder(k, (t[2] + t[4]) / 2, t[1], 2, z, s$lower)
  for (q in list(c(t[1], t[2] - 3, t[3], t[2]), c(t[1], t[4], t[3], t[4] + 3), c(t[3], t[2] - 3, t[3] + 3, t[4] + 3))) estate_rail(k, q[1], q[2], q[3], q[4], s$lower, m$yellow)
  # Two main engines, each driving a propeller shaft
  for (y in c(-185, 185)) {
    k$box(870, y - 72, 1290, y + 72, z, z + 24, m$dark)
    k$box(880, y - 60, 1280, y + 60, z + 24, z + 110, m$engine); k$box(890, y - 44, 1270, y + 44, z + 110, z + 138, m$engine)
    for (x in seq(915, 1245, 55)) { k$box(x - 18, y - 30, x + 18, y + 30, z + 138, z + 156, m$pipe_grey, m$steel); k$box(x - 14, if (y < 0) y + 60 else y - 64, x + 14, if (y < 0) y + 64 else y - 60, z + 44, z + 92, m$steel) }
    k$panel(ngon_xy(c(900, y), 22, 10), z + 138, top, m$orange); k$panel(ngon_xy(c(1265, y), 16, 10), z + 138, top, m$pipe_grey)
    k$box(1290, y - 40, 1360, y + 40, z, z + 90, m$engine) # gearbox
    k$box(1360, y - 14, b - 4, y + 14, z + 34, z + 62, m$brass); k$box(1360, y - 10, b - 4, y + 10, z + 30, z + 66, m$brass) # shaft
    k$box(1420, y - 24, 1444, y + 24, z, z + 32, m$dark)
  }
  for (y in c(-112, 110)) k$box(880, y, 1290, y + 2, z, z + 0.5, m$yellow) # walkway lines
  # Generators
  for (x in c(150, 340)) for (y in c(-90, 40)) ferry_generator(k, x, y, z)
  # Boilers, tanks and pumps
  for (x in c(330, 520)) { k$panel(ngon_xy(c(x, 260), 56, 12), z, z + 170, m$pipe_grey); k$panel(ngon_xy(c(x, 260), 60, 12), z + 60, z + 70, m$brass); k$panel(ngon_xy(c(x, 260), 16, 8), z + 170, top, m$orange)
    k$box(x - 18, 200, x + 18, 206, z + 14, z + 50, m$dark) }
  for (x in c(200, 420, 640)) { k$box(x - 70, -390, x + 70, -330, z, z + 96, m$engine_blue); k$box(x - 60, -332, x + 60, -328, z + 70, z + 76, m$yellow) } # fuel tanks under the catwalk
  for (x in c(560, 690)) { k$box(x - 26, -240, x + 26, -200, z, z + 12, m$dark); k$panel(ngon_xy(c(x, -220), 16, 8), z + 12, z + 44, m$engine_blue); p("props_pipes/valve002", x + 50, -222, z, 0, 14) }
  p("props/de_train/barrel", 700, 250, z, 0, 14); p("props/de_train/barrel", 730, 262, z, 40, 14); p("props/de_nuke/crate_small", 1330, 60, z, 15, 34); p("props/de_nuke/crate_large", 850, -20, z, 8, 48); p("props/de_nuke/crate_small", 1180, 58, z, 30, 34)
  # Switchboard room, glazed towards the engines
  estate_wall(k, "x", 130, a + 4, 60, z, z + 120, m$white, list(ship_gap(-190, 64, z, 104), list(-40, 130, z + 44, z + 92, TRUE)))
  estate_wall(k, "y", 64, 126, 396, z, z + 120, m$white, list(list(200, 90, z + 44, z + 92, TRUE), ship_gap(340, 64, z, 104)))
  k$box(a + 4, 126, 72, 396, z + 120, z + 128, m$white)
  for (i in 0:3) { x <- a + 30 + i * 74; k$box(x, 372, x + 66, 396, z, z + 88, m$pipe_grey); k$box(x + 8, 370, x + 34, 372, z + 50, z + 76, m$glow_dim); k$box(x + 42, 370, x + 58, 372, z + 40, z + 48, m$red) }
  k$box(-150, 236, -40, 276, z, z + 34, m$steel, m$dark); p("props/cs_office/computer", -100, 256, z + 34, 90, 10, 0); p("props/cs_office/chair_office", -96, 300, z, 250, 13)
  ship_lamp(k, -200, 260, z + 120, 90); ship_lamp(k, -30, 260, z + 120, 90)
  for (x in c(-180, 110, 330, 480, 860, 1060, 1260, 1460)) for (y in c(-230, 20, 230)) if (!(x < 60 && y > 200)) ship_lamp(k, x, y, top, 65)
  for (x in c(820, 1080, 1320)) { k$light(x, 0, c1, 70) }
  for (x in c(140, 480, 820, 1160)) { ship_lamp(k, x, -350, c1 - 8, 55, 8); if (x > 700) ship_lamp(k, x, 350, c1 - 8, 55, 8) }
  k$goal("switchboard room", -60, 330, z); k$goal("catwalk", 700, -350, c1); k$goal("north catwalk", 1000, 350, c1); k$goal("generators", 250, -20, z); k$goal("behind the engines", 1400, 0, z)
}

ferry_generator <- function(k, x, y, z) {
  m <- k$m
  k$box(x - 70, y - 24, x + 70, y + 24, z, z + 10, m$dark); k$box(x - 62, y - 18, x + 14, y + 18, z + 10, z + 58, m$engine); k$box(x - 52, y - 12, x + 4, y + 12, z + 58, z + 72, m$pipe_grey)
  k$box(x + 14, y - 16, x + 60, y + 16, z + 14, z + 50, m$engine_blue); k$box(x - 70, y - 20, x - 62, y + 20, z + 10, z + 62, m$louvre); k$box(x - 20, y - 4, x - 12, y + 4, z + 72, -12, m$pipe_grey)
}

# --- Car decks ----------------------------------------------------------------------------------------

ferry_cars <- function(k) {
  m <- k$m; s <- ferry; z <- s$upper; y0 <- 150; aft <- s$aft - 8
  deck <- function(x0, y0, x1, y1) k$box(x0, y0, x1, y1, z - 12, z, m$white, m$road, deck = TRUE)
  rail <- function(x0, y0, x1, y1) estate_rail(k, x0, y0, x1, y1, z, m$yellow)
  # The upper deck: a wide platform inside the bow door, a strip down the north side, and landings at the stairs
  deck(s$fore + 8, -432, -560, 432); deck(-560, -112, -180, 150); deck(-560, 150, aft, 432); deck(724, -150, 860, 150); deck(1500, 60, 1580, 150)
  rail(-563, -432, -560, -404); rail(-563, -246, -560, -112); rail(-560, -112, -180, -109); rail(-183, -109, -180, y0)
  rail(-180, y0, 724, y0 + 3); rail(860, y0, 1500, y0 + 3); rail(1580, y0, aft, y0 + 3)
  rail(792, -150, 860, -147); rail(724, -150, 792, -147); rail(857, -147, 860, y0); rail(1500, 60, 1580, 63); rail(1577, 63, 1580, y0)
  k$box(724, -146, 727, -100, z + 3, z + 73, m$yellow); k$box(724, 100, 727, 150, z + 3, z + 73, m$yellow)
  # The ramp for cars, and stairs at the far end
  k$slope(c(-560, -325), c(-120, -325), 150, z, 0, 12, m$road)
  for (y in c(-404, -250)) { k$slope(c(-560, y + 2), c(-120, y + 2), 4, z + 14, 14, 26, m$yellow); k$slope(c(-560, y + 2), c(-120, y + 2), 3, z + 73, 73, 3, m$yellow); k$slope(c(-560, y + 2), c(-120, y + 2), 3, z + 44, 44, 3, m$yellow) }
  ship_flight(k, "x", 1240, 1500, 60, y0, 0, z, 9)
  # Pillars, beams and painted lanes
  for (x in c(-540, -360, -200, seq(40, 1900, 310))) { if (x < 540 || x > 800) k$box(x - 9, y0 + 4, x + 9, y0 + 22, 0, z - 12, m$white); k$box(x - 7, y0 + 5, x + 7, y0 + 19, z, s$lounge - 12, m$white) }
  for (x in c(-540, -360, -200)) { y <- if (x == -200) -28 else -96; k$box(x - 9, y, x + 9, y + 18, 0, z - 12, m$white) }
  for (y in c(-236, -104)) for (x in seq(-80, 1880, 160)) if (x + 70 < 600 || x > 980) if (!(x < 1440 && x + 70 > 1340 && y < -190)) k$box(x, y - 2, x + 70, y + 2, 0, 0.5, m$yellow)
  for (x in seq(-500, 1700, 160)) k$box(x, 338, x + 70, 342, z, z + 0.5, m$white)
  for (x in seq(-420, 1900, 240)) { # lamps: high over the open side, lower under the upper deck
    for (y in c(-330, -110)) ship_lamp(k, x, y, s$lounge - 12, 150); ship_lamp(k, x, 300, s$lounge - 12, 70); ship_lamp(k, x, 300, z - 12, 85)
  }
  for (x in c(-800, -640)) for (y in c(-300, 0, 300)) { ship_lamp(k, x, y, s$lounge - 12, 70); ship_lamp(k, x, y, z - 12, 85) }
  ship_lamp(k, -400, -30, z - 12, 80)
  # Ventilation ducts under the lounge
  for (y in c(-416, 60)) k$box(if (y < 0) -540 else 870, y - 14, 1980, y + 14, s$lounge - 44, s$lounge - 16, m$louvre)
  # Bomb site A, painted on the deck
  for (q in list(c(620, -404, 960, -398), c(620, -136, 960, -130), c(620, -398, 626, -136), c(954, -398, 960, -136))) k$box(q[1], q[2], q[3], q[4], 0, 0.5, m$red)
  k$goal("pilot door south", -740, -400, 0); k$goal("pilot door north", -740, 400, 0); k$goal("lower car deck, stern", 1940, -100, 0); k$goal("under the upper deck", 900, 290, 0)
  k$goal("bow door", -800, 0, z); k$goal("upper car deck", 300, 290, z); k$goal("upper car deck, stern", 1940, 300, z); k$goal("overlook", 830, -100, z)
}

# A lorry's trailer, parked without its cab: a box on a chassis with wheels. Local x along it
ferry_semi <- function(k, f) {
  m <- k$m; mat <- m[[if (is.null(f$color)) "red" else f$color]]
  k$box(-200, -50, 200, 50, 38, 48, m$dark); k$box(-200, -52, 200, 52, 48, 156, mat)
  for (y in c(-54, 52)) for (x in seq(-180, 176, 36)) k$box(x, y, x + 10, y + 2, 54, 150, mat)
  for (x in c(90, 150)) for (y in c(-1, 1)) ship_prop(k, "props_vehicles/tire001b_truck", x, y * 42, 24, 90, 24)
  for (y in c(-36, 30)) k$box(-140, y, -130, y + 6, 0, 38, m$steel); k$box(196, -50, 202, 50, 20, 34, m$yellow)
}

# --- Lounge and shops -----------------------------------------------------------------------------------

ferry_shelf <- function(k, x0, y0, x1, y1, z, high = 62) { # goods on both sides
  m <- k$m; k$box(x0, y0, x1, y1, z, z + high, m$white, m$polished); along <- x1 - x0 > y1 - y0
  goods <- list(m$red, m$engine_blue, m$yellow, m$engine, m$orange)
  for (h in seq(10, high - 18, 20)) for (e in 1:2) {
    mat <- goods[[(h %/% 10 + e + round(abs(x0 + y0)) %/% 20) %% 5 + 1]]
    if (along) { y <- if (e == 1) c(y0 - 3, y0) else c(y1, y1 + 3); k$box(x0 + 4, y[1], x1 - 4, y[2], z + h, z + h + 14, mat) }
    else { x <- if (e == 1) c(x0 - 3, x0) else c(x1, x1 + 3); k$box(x[1], y0 + 4, x[2], y1 - 4, z + h, z + h + 14, mat) }
  }
}

ferry_lounge <- function(k) {
  m <- k$m; s <- ferry; z <- s$lounge; top <- s$top - 12; p <- function(...) ship_prop(k, ...)
  panes <- lapply(seq(-800, 1200, 200), function(x) list(x, 130, z + 46, z + 88, TRUE))
  for (y in c(-436, 436)) estate_wall(k, "x", y, s$fore + 8, 1300, z, top, m$white, panes)
  # Front: glass, with a door to the balcony on each side
  for (q in list(c(440, 240), c(160, -160), c(-240, -440))) ship_glazed(k, c(s$fore, q[1]), c(s$fore, q[2]), z, top, z + 34, z + 112)
  for (y in c(-240, 160)) k$box(s$fore, y, s$fore + 8, y + 80, z + 108, top, m$white)
  # Forward lounge
  for (y in c(-1, 1)) {
    p("props/cs_office/sofa", -820, y * 60, z, 0, 50); p("props/cs_office/table_coffee", -765, y * 60, z, 0, 30); p("props/cs_office/sofa_chair", -700, y * 60, z, 180, 28)
    p("props/cs_office/sofa", -660, y * 395, z, if (y < 0) 90 else 270, 50); p("props/cs_office/table_coffee", -660, y * 340, z, 90, 30); ship_planter(k, -860, y * 400, z); ship_planter(k, -500, y * 130, z)
  }
  estate_wall(k, "y", -190, -432, 432, z, top, m$panel, list(ship_gap(-270, 170, z, 120), ship_gap(0, 84, z), ship_gap(270, 170, z, 120)))
  draw_letters(k, "LOUNGE", -560, 431, z + 104, 22, m$brass)
  # Duty free along the north side, open to the concourse at both ends
  estate_wall(k, "x", 134, -140, 440, z, top, m$white, list(ship_gap(-60, 110, z, 116), list(70, 110, z + 34, z + 104, TRUE), ship_gap(360, 110, z, 116), list(210, 110, z + 34, z + 104, TRUE)))
  estate_wall(k, "y", 436, 138, 432, z, top, m$white, list(ship_gap(380, 72, z)))
  draw_letters(k, "DUTY FREE", 150, 130, z + 110, 22, m$red)
  for (x in c(-60, 60, 180)) ferry_shelf(k, x, 220, x + 26, 360, z); ferry_shelf(k, -130, 412, 300, 430, z, 84)
  k$box(300, 190, 320, 300, z, z + 42, m$polished, m$marble_light); k$box(320, 190, 370, 206, z, z + 42, m$polished, m$marble_light); p("props_c17/cashregister01a", 310, 240, z + 54, 180, 12, 0)
  # Cafe and newsagent on the south side
  estate_wall(k, "x", -134, -140, 440, z, top, m$white, list(ship_gap(-10, 150, z, 116), list(200, 110, z + 34, z + 104, TRUE), ship_gap(360, 110, z, 116)))
  estate_wall(k, "y", 120, -432, -138, z, top, m$wall, list(ship_gap(-200, 64, z)))
  draw_letters(k, "SHOP", 290, -138, z + 118, 18, m$navy)
  k$box(-120, -400, 70, -380, z, z + 44, m$polished, m$marble_light); k$box(-120, -430, 70, -418, z, z + 90, m$polished, m$brass)
  ship_table(k, -90, -290, z); ship_table(k, 50, -300, z)
  for (x in c(180, 290)) ferry_shelf(k, x, -380, x + 24, -250, z); ferry_shelf(k, 400, -420, 424, -220, z, 84); p("props/cs_office/vending_machine", 150, -412, z, 90, 26)
  # Reception and the concourse
  estate_rail(k, 180, -70, 300, -67, z, m$brass); k$box(140, -24, 330, 24, z, z + 20, m$polished, m$carpet_red); k$box(140, -4, 330, 4, z + 20, z + 46, m$polished) # back-to-back benches
  ship_planter(k, 60, 0, z); ship_planter(k, 410, 0, z); ship_planter(k, 470, 320, z); ship_planter(k, 470, -320, z)
  k$box(600, 330, 800, 350, z, z + 42, m$polished, m$marble_light); k$box(780, 350, 800, 428, z, z + 42, m$polished, m$marble_light); draw_letters(k, "RECEPTION", 700, 431, z + 100, 20, m$brass)
  p("props/cs_office/computer", 660, 340, z + 42, 90, 10, 0)
  p("props/cs_office/sofa", 620, -395, z, 90, 50); p("props/cs_office/sofa", 760, -395, z, 90, 50)
  # Restaurant at the back
  estate_wall(k, "y", 850, -432, 432, z, top, m$panel, list(ship_gap(-250, 170, z, 120), ship_gap(250, 170, z, 120)))
  for (x in c(950, 1100)) for (y in c(-360, -230, -100, 100, 230, 360)) ship_table(k, x, y, z)
  k$box(1220, -200, 1242, 200, z, z + 44, m$polished, m$marble_light); k$box(1284, -200, 1300, 200, z, z + 110, m$polished, m$brass)
  for (x in c(-800, -640, -100, 60, 220, 380)) for (y in c(-280, 280)) ship_lamp(k, x, y, top, 78)
  for (x in c(-780, -560, -120, 100, 300, 490)) ship_lamp(k, x, 0, top, 70)
  for (y in c(-280, 280)) for (x in c(-400, -260, 520, 680, 930, 1080, 1230)) ship_lamp(k, x, y, top, 78); for (x in c(930, 1180)) ship_lamp(k, x, 0, top, 74)
  k$goal("forward lounge", -580, 0, z); k$goal("duty free", 120, 300, z); k$goal("shop", 240, -310, z); k$goal("cafe", 0, -240, z); k$goal("ferry restaurant", 1020, 0, z)
}

# --- Open deck -------------------------------------------------------------------------------------------

ferry_top <- function(k) {
  m <- k$m; s <- ferry; z <- s$top; p <- function(...) ship_prop(k, ...)
  rail <- function(x0, y0, x1, y1) { estate_rail(k, x0, y0, x1, y1, z, m$white) }
  for (y in c(-440, 437)) rail(s$fore - 6, y, s$aft - 6, y + 3); rail(s$fore - 9, -440, s$fore - 6, 440); rail(s$aft - 6, -440, s$aft - 3, 440)
  ship_funnel(k, s$core_mid[1] - 150, z, m$hull, m$white)
  # The crew ladder by the helipad: straight down to the upper car deck
  t <- s$trunk; x <- (t[1] + t[3]) / 2
  ship_wall_ladder(k, x, t[2], 1, s$upper, z) # stepping off towards the helipad, where the rail is open
  for (q in c(x - 18, x + 14)) k$box(q, t[2] - 5, q + 4, t[2], s$upper, s$lounge - 12, m$steel)
  rail(t[1] - 3, t[2], t[1], t[4] + 3); rail(t[3], t[2], t[3] + 3, t[4] + 3); rail(t[1], t[4], t[3], t[4] + 3)
  # Helipad
  disc <- function(r, h, mat) k$panel(ngon_xy(c(1640, 0), r, 24), z, z + h, mat)
  disc(330, 1, m$white); disc(314, 1.5, m$pad)
  for (a in seq(0, 330, 30)) { q <- c(1640, 0) + 345 * c(cos(a * pi / 180), sin(a * pi / 180)); if (abs(q[1] - x) > 60 || q[2] < 200) { k$box(q[1] - 4, q[2] - 4, q[1] + 4, q[2] + 4, z, z + 5, m$yellow) } }
  ferry_helicopter(k, 1660, 0, z + 1.5)
  # Cover on the way forward: lifeboats on cradles, vents, lockers and a little container
  for (y in c(-1, 1)) for (bx in c(960, 200)) ferry_lifeboat(k, bx, y * 350, z)
  vent <- function(x, y, w = 34, h = 74) { k$box(x - w, y - 26, x + w, y + 26, z, z + h, m$white); k$box(x - w - 3, y - 29, x + w + 3, y + 29, z + h, z + h + 5, m$steel) }
  for (q in list(c(1180, -130), c(1130, 180), c(900, 0), c(330, -190), c(300, 180), c(40, -60), c(0, 220), c(-120, -240))) vent(q[1], q[2])
  k$box(1040, -60, 1140, 0, z, z + 50, m$orange, m$white); p("props/de_nuke/crate_large", 1260, 330, z, 10, 48); p("props/de_nuke/crate_small", 1230, -330, z, 25, 34)
  p("props/cs_militia/wood_bench", 560, -300, z, 0, 14); p("props/cs_militia/wood_bench", 700, 300, z, 0, 14)
  p("props/de_nuke/crate_small", -760, 300, z, 12, 34); vent(-780, -200)
  # Lifeboats in davits down the sides
  for (y in c(-476, 476)) for (bx in c(-300, 0, 440, 1100)) ship_tender(k, bx, y, z - 92)
  k$goal("helipad", 1420, 180, z); k$goal("open deck", 120, 60, z); k$goal("foredeck", -800, 0, z); k$goal("by the crew ladder", x, 250, z)
}

ferry_lifeboat <- function(k, x, y, z) { # covered, on two cradles
  m <- k$m
  for (a in c(-64, 52)) k$box(x + a, y - 30, x + a + 12, y + 30, z, z + 16, m$steel)
  k$loft(rect_xy(c(x - 84, y - 14, x + 84, y + 14)), rect_xy(c(x - 110, y - 40, x + 110, y + 40)), z + 12, z + 48, m$orange)
  k$loft(rect_xy(c(x - 106, y - 38, x + 106, y + 38)), rect_xy(c(x - 70, y - 22, x + 70, y + 22)), z + 48, z + 86, m$orange, m$white)
  k$box(x + 20, y - 18, x + 62, y + 18, z + 86, z + 100, m$white)
}

# A twin-rotor transport helicopter big enough for a whole team, nose to the stern (+x), its loading
# door open towards the bow and a side door near the nose on each side
ferry_helicopter <- function(k, x, y, z) {
  m <- k$m; b <- function(x0, y0, x1, y1, z0, z1, mat = m$heli, top = mat, deck = NULL) k$box(x + x0, y + y0, x + x1, y + y1, z + z0, z + z1, mat, top, deck = deck)
  quad <- function(x0, w0, x1, w1) rbind(c(x + x0, y - w0), c(x + x1, y - w1), c(x + x1, y + w1), c(x + x0, y + w0))
  f <- 15; h <- 116; w <- 66 # floor, ceiling, half the width inside
  b(-206, -w, 206, w, 4, f, m$dark, m$steel, deck = TRUE)
  for (e in c(-1, 1)) {
    wall <- function(x0, x1, z0, z1) { q <- sort(e * c(w, w + 7)); b(x0, q[1], x1, q[2], z0, z1) }
    wall(-206, 120, 4, 62); wall(-206, 120, 88, h); wall(174, 206, 4, h); wall(120, 174, 108, h); wall(120, 174, 4, f)
    at <- seq(-206, 120, length.out = 6)
    for (i in 1:6) { a <- min(max(at[i] - 13, -206), 94); wall(a, a + 26, 62, 88) }
    for (i in 1:5) { q <- sort(e * c(w + 2, w + 4)); k$pane(x + max(at[i] + 13, -180), y + q[1], x + min(at[i + 1] - 13, 94), y + q[2], z + 62, z + 88) }
    q <- sort(e * c(w + 7, w + 26)); b(-120, q[1], 100, q[2], 6, 40) # fuel tanks along the sides
    for (a in c(-150, 130)) { q <- sort(e * c(w + 8, w + 24)); b(a - 16, q[1], a + 16, q[2], 0, 26, m$black) } # wheels
    q <- sort(e * c(w - 16, w)); b(-190, q[1], 110, q[2], f + 30, f + 33, m$carpet_red) # folding seats
  }
  b(-206, -w - 7, 206, w + 7, h, h + 8)
  k$loft(quad(-206, w + 7, 206, w + 7), quad(-200, 42, 200, 42), z + h + 8, z + h + 26, m$heli)
  b(-250, -w + 6, -206, w - 6, 0, 8, m$dark, m$steel, deck = TRUE) # the loading ramp, flat on the deck
  # Nose: a cockpit with slanting windows
  b(206, -w - 7, 212, w + 7, 4, h, m$dark)
  k$loft(quad(212, w + 7, 300, 40), quad(212, w + 7, 292, 46), z + 6, z + 58, m$heli)
  k$loft(quad(212, w + 7, 292, 46), quad(212, w, 250, 46), z + 58, z + 104, m$window, m$heli)
  k$loft(quad(206, w, 250, 46), quad(206, 42, 236, 34), z + 104, z + h + 26, m$heli)
  # Rotor towers, low at the front and tall at the back, each with three drooping blades
  for (r in list(c(196, 176, 30), c(-170, 214, 90))) {
    k$loft(quad(r[1] - 44, 30, r[1] + 40, 26), quad(r[1] - 26, 16, r[1] + 20, 14), z + h + 20, z + r[2] - 6, m$heli)
    k$panel(ngon_xy(c(x + r[1], y), 12, 8), z + r[2] - 6, z + r[2] + 8, m$dark)
    for (a in r[3] + c(0, 120, 240)) { u <- c(cos(a * pi / 180), sin(a * pi / 180)); k$slope(c(x + r[1], y) + u * 10, c(x + r[1], y) + u * 236, 16, z + r[2] + 5, z + r[2] - 9, 3, m$black) }
  }
  for (a in c(-140, 0, 120)) { k$box(x + a - 8, y - 8, x + a + 8, y + 8, z + h - 3, z + h, m$glow); k$light(x + a, y, z + h - 20, 80) }
}

# --- Pirates ----------------------------------------------------------------------------------------------

# A small inflatable with an outboard motor, bow towards -x. Its floor is 6 above the water
ferry_dinghy <- function(k, f) {
  m <- k$m
  k$box(-84, -26, 84, 26, -6, 6, m$dark, m$plank, deck = TRUE)
  for (y in c(-1, 1)) { q <- sort(y * c(26, 42)); k$box(-84, q[1], 92, q[2], -8, 17, m$black, m$rubber); q <- sort(y * c(28, 40)); k$box(-84, q[1], 92, q[2], 17, 20, m$rubber)
    q <- sort(y * c(42, 43)); k$box(-84, q[1], 92, q[2], 4, 9, m$red) }
  p <- rbind(c(-84, -42), c(-84, 42), c(-120, 24), c(-130, 0), c(-120, -24)); if (sum(p[, 1] * p[c(2:5, 1), 2] - p[c(2:5, 1), 1] * p[, 2]) < 0) p <- p[5:1, ]
  k$panel(p, -6, 20, m$rubber)
  e <- sign(f$at[[2]]) # a grab rail round the seaward side, or people pushing past each other fall in
  for (h in c(31, 44)) { q <- sort(e * c(37, 40)); k$box(-88, q[1], 90, q[2], h, h + 3, m$steel); q <- sort(e * c(-20, 37)); for (x in c(-88, 87)) k$box(x, q[1], x + 3, q[2], h, h + 3, m$steel) }
  for (x in c(-88, -30, 28, 87)) { q <- sort(e * c(37, 40)); k$box(x, q[1], x + 3, q[2], 20, 47, m$steel) }; for (x in c(-88, 87)) { q <- sort(e * c(-20, -17)); k$box(x, q[1], x + 3, q[2], 16, 47, m$steel) }
  k$box(84, -26, 90, 26, -6, 16, m$steel); k$box(92, -9, 108, 9, 10, 34, m$black, m$dark); k$box(96, -4, 104, 4, -30, 10, m$steel); k$box(70, -2, 92, 2, 24, 27, m$dark) # outboard and tiller
}
