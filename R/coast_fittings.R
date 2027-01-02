# Designs for waterside maps, drawn with the kit in R/playground.R. Local -y is the
# front of a building; angle 0 faces it south. Heights are above the ground, or above
# the water for jetties and boats. Anything not listed here comes from R/mall_fittings.R.

draw_coast <- function(k, f) {
  set.seed(if (is.null(f$seed)) round(sum(abs(k$point(0, 0)) * c(3, 7))) else f$seed,
           kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  draw <- list(apartments = coast_apartments, hall = coast_hall, terrace = coast_terrace, jetty = coast_jetty, boat = coast_yacht, gangway = coast_gangway, ramp = coast_ramp,
               bridge = coast_bridge, trailer = coast_trailer, bed = coast_bed, island = coast_island, green = coast_green,
               windmill = coast_windmill, lighthouse = coast_lighthouse, ship = coast_ship, pump = coast_pump, shelter = coast_shelter,
               signwall = coast_signwall, court = coast_court, tower = coast_tower, line = coast_line,
               villa = estate_villa, gate = estate_gate, flats = estate_tower, block = estate_block, garden_wall = estate_wall_line,
               slat_gate = estate_slat_gate, kerb = estate_kerb, palms = estate_palms, catwalk = estate_catwalk, fire_escape = estate_fire_escape, steps = estate_steps,
               podium = estate_podium, shed = estate_shed, carport = estate_carport, columns = estate_columns, plant = estate_plant,
               liner = ship_liner, quay_crane = ship_crane, ferry = ferry_ship, semi = ferry_semi, dinghy = ferry_dinghy, container = ship_container, sea_ladder = ship_sea_ladder, platform = ship_platform, crew_stairs = ship_crew_stairs, warehouse = ship_warehouse)[[f$type]]
  if (is.null(draw)) draw_fitting(k, f) else draw(k, f)
}

window_box <- function(k, x0, x1, y, z0, z1) k$box(x0, y - 2, x1, y, z0, z1, k$m$window, fit = TRUE)

# Two-storey beach houses in three shapes; the front line is y = 0
draw_house <- function(k, w, d, style, wall, trim) {
  m <- k$m
  h <- w / 2
  k$mass(-h, 0, h, d, 0, 116, wall, m$roof)
  k$box(-h + 14, -3, -h + 114, 0, 0, 88, m$garage, fit = TRUE)
  k$box(-h + 128, -3, -h + 170, 0, 0, 86, m$door)
  if (h * 2 > 220) window_box(k, -h + 180, h - 12, 0, 34, 84)
  window_box(k, -50, 50, d + 2, 34, 84)
  if (style == 1) { # upper floor hangs over the drive on the garage side
    k$mass(-h, -34, h * 0.35, d - 50, 116, 226, trim, m$roof)
    window_box(k, -h + 16, h * 0.35 - 16, -34, 146, 204)
    k$box(h * 0.35, 0, h, 4, 116, 152, m$rail); k$box(h * 0.35, 0, h, 6, 152, 156, m$frame)
  } else if (style == 2) { # balcony across the front, sloping roof
    k$mass(-h + 0, 46, h, d, 116, 214, trim, m$roof)
    k$box(-h, 0, h, 4, 116, 150, m$rail); k$box(-h, 0, h, 6, 150, 154, m$frame)
    window_box(k, -h + 20, -8, 46, 122, 200); window_box(k, 12, h - 20, 46, 122, 200)
    k$slope(c(0, 24), c(0, d + 14), w + 24, 216, 262, 10, m$roof)
  } else { # tower over the door, low wing beside it
    k$mass(-h + 116, -12, h, d * 0.7, 116, 236, trim, m$roof)
    window_box(k, -h + 128, h - 12, -12, 150, 214)
    k$box(-h - 8, -26, h - (w - 116), 0, 104, 112, m$timber)
  }
}

# A block of flats with windows and balconies on both long sides. size = width, depth, storeys.
# ladders = [end (w or e), position along that end, height it starts from], up to the roof
coast_apartments <- function(k, f) {
  m <- k$m; w <- f$size[[1]] / 2; d <- f$size[[2]] / 2; n <- f$size[[3]]
  from <- if (is.null(f$upper)) 0 else f$upper # start this high, over a passage or a shop
  top <- n * 118
  k$mass(-w, -d, w, d, from, top, m[[if (is.null(f$color)) "white" else f$color]], m$roof)
  k$box(-w - 6, -d - 6, w + 6, d + 6, top, top + 12, m$frame)
  for (l in f$ladders) {
    if (!l[[1]] %in% c("w", "e")) stop("A ladder must be on the w or e end", call. = FALSE)
    d1 <- if (l[[1]] == "w") -1 else 1
    x <- d1 * (w + 6); y <- l[[2]] # clear of the edge of the roof
    k$rungs(x, y - 14, y + 14, l[[3]], top + 12, d1)
    for (s in c(-16, 14)) k$box(min(d1 * w, x + d1), y + s, max(d1 * w, x + d1), y + s + 2, l[[3]], top + 12, m$beam)
  }
  if (length(f$ladders)) k$goal("roof", 0, 0, top + 12)
  if (!is.null(f$parapet)) coast_parapet(k, f$parapet, w, d, top + 12, m[[if (is.null(f$color)) "white" else f$color]])
  bays <- max(1, floor(2 * w / 130))
  for (i in seq_len(n)) {
    z <- (i - 1) * 118
    if (z < from) next
    for (b in seq_len(bays)) {
      x <- -w + (b - 0.5) * 2 * w / bays
      for (s in c(-1, 1)) {
        y <- s * d
        k$box(x - 40, min(y, y + 2 * s), x + 40, max(y, y + 2 * s), z + 26, z + 96, m$window, fit = TRUE)
        if (i > 1 && b %% 2 == i %% 2) { # balcony
          k$box(x - 54, min(y, y + 38 * s), x + 54, max(y, y + 38 * s), z + 6, z + 14, m$white)
          k$box(x - 54, min(y + 34 * s, y + 38 * s), x + 54, max(y + 34 * s, y + 38 * s), z + 14, z + 48, m$rail)
        }
      }
    }
  }
}

# A parapet all round a roof, in the building's own colour under a thin coping: hides a ducking
# player, a standing one shoots over it. Slim posts frame the breaks, which are either open or
# glazed under a slim top rail: one shot clears the view. Both are lists of [side, position along it, width].
coast_parapet <- function(k, p, w, d, z, wall) {
  m <- k$m
  side_check(p$open, 1); side_check(p$glass, 1)
  for (s in c("n", "s", "e", "w")) {
    flat <- s %in% c("n", "s"); dir <- if (s %in% c("n", "e")) 1 else -1
    edge <- if (flat) d else w; half <- if (flat) w + 5 else d - 5 # the long sides take the corners
    # a to b along the side, in and out across it (0 = the face of the building)
    bar <- function(a, b, i, o, z0, z1, mat) if (b - a > 0.5) {
      e <- sort(dir * (edge + c(i, o)))
      if (flat) k$box(a, e[1], b, e[2], z + z0, z + z1, mat) else k$box(e[1], a, e[2], b, z + z0, z + z1, mat)
    }
    holes <- c(lapply(p$open, c, FALSE), lapply(p$glass, c, TRUE))
    holes <- Filter(function(o) o[[1]] == s, holes)
    holes <- holes[order(vapply(holes, `[[`, 0, 2))]
    at <- -half
    solid <- function(a, b, post_a, post_b) {
      if (b - a < 12) return()
      bar(a + if (post_a) 8 else 0, b - if (post_b) 8 else 0, -4, 4, 0, 42, wall)
      bar(a + if (post_a) 8 else 0, b - if (post_b) 8 else 0, -5, 5, 42, 46, m$frame)
      if (post_a) bar(a, a + 8, -5, 5, 0, 46, m$frame)
      if (post_b) bar(b - 8, b, -5, 5, 0, 46, m$frame)
    }
    for (o in holes) {
      a <- max(-half, o[[2]] - o[[3]] / 2); b <- min(half, o[[2]] + o[[3]] / 2)
      solid(at, a, at > -half, TRUE)
      if (o[[4]]) {
        bar(a, b, -1.5, 1.5, 44, 46, m$frame)
        e <- sort(dir * (edge + c(-0.5, 0.5)))
        if (flat) k$pane(a, e[1], b, e[2], z, z + 44) else k$pane(e[1], a, e[2], b, z, z + 44)
      }
      at <- b
    }
    solid(at, half, at > -half, FALSE)
  }
}

# Handrail in stretches along x. Low enough to jump over, high enough that nobody walks off the edge
coast_railing <- function(k, from, to) {
  m <- k$m
  for (i in which(to - from > 8)) {
    for (z in c(17, 33)) k$box(from[i], -2, to[i], 2, z, z + 3, m$frame)
    for (x in seq(from[i] + 2, to[i] - 2, length.out = max(2, ceiling((to[i] - from[i]) / 110) + 1))) k$box(x - 2.5, -2.5, x + 2.5, 2.5, 0, 33, m$frame)
  }
}

# A bare n in YAML means "no", so it has to be written "n"
side_check <- function(holes, key) {
  bad <- Filter(function(o) !o[[key]] %in% c("n", "s", "e", "w"), holes)
  if (length(bad)) stop("Door or window on an unknown side: ", bad[[1]][[key]], " (write \"n\" in quotes)", call. = FALSE)
}

# A room you can go into. size = width, depth, ceiling. doors and windows are
# [side, position along it, width] with side n, s, e or w.
coast_hall <- function(k, f) {
  m <- k$m; w <- f$size[[1]] / 2; d <- f$size[[2]] / 2; h <- f$size[[3]]; t <- 12
  wall <- m[[if (is.null(f$color)) "white" else f$color]]
  holes <- c(lapply(f$doors, function(o) list(side = o[[1]], at = o[[2]], w = o[[3]], z0 = 0, z1 = 100)),
             lapply(f$windows, function(o) list(side = o[[1]], at = o[[2]], w = o[[3]], z0 = 36, z1 = 104)))
  side_check(holes, "side")
  for (s in c("s", "n", "w", "e")) {
    long <- if (s %in% c("s", "n")) w else d - t
    put <- function(a, b, z0, z1, mat, thin = 0) {
      if (b - a < 1) return()
      y <- if (s %in% c("s", "w")) c(-1, -1) else c(1, 1)
      depth <- if (s %in% c("s", "n")) d else w
      e <- sort(c(y[1] * (depth - thin), y[1] * (depth - t + thin)))
      if (s %in% c("s", "n")) k$box(a, e[1], b, e[2], z0, z1, mat) else k$box(e[1], a, e[2], b, z0, z1, mat)
    }
    here <- Filter(function(o) o$side == s, holes)
    here <- here[order(vapply(here, `[[`, 0, "at"))]
    x <- -long
    for (o in here) {
      put(x, o$at - o$w / 2, 0, h, wall)
      if (o$z0 > 0) { put(o$at - o$w / 2, o$at + o$w / 2, 0, o$z0, wall); put(o$at - o$w / 2, o$at + o$w / 2, o$z0, o$z1, m$glass, 4) }
      put(o$at - o$w / 2, o$at + o$w / 2, o$z1, h, wall)
      x <- o$at + o$w / 2
    }
    put(x, long, 0, h, wall)
  }
  k$box(-w + t, -d + t, w - t, d - t, 0, 1, m$wood) # floor
  o <- f$doors[[1]] # just inside the first door, clear of any furniture
  k$goal("inside", if (o[[1]] %in% c("s", "n")) o[[2]] else (w - t - 40) * (if (o[[1]] == "e") 1 else -1),
         if (o[[1]] %in% c("s", "n")) (d - t - 40) * (if (o[[1]] == "n") 1 else -1) else o[[2]], 1)
  if (is.null(f$upper)) k$box(-w - 24, -d - 24, w + 24, d + 24, h, h + 14, m$roof)
  else k$mass(-w, -d, w, d, h, f$upper, wall, m$roof)
  for (x in seq(-w + 90, w - 80, length.out = max(1, round(w / 130)))) for (y in if (d > 100) c(-d / 2, d / 2) else 0) { # two rows, or a counter shades the room
    k$box(x - 24, y - 8, x + 24, y + 8, h - 3, h, m$glow); k$light(x, y, h - 16, 120)
  }
}

# A raised terrace with a glass balustrade, or none with style = open. size = width, depth, height;
# doors = flights of steps up to it: side, position along that side, width
coast_terrace <- function(k, f) {
  m <- k$m; w <- f$size[[1]] / 2; d <- f$size[[2]] / 2; h <- f$size[[3]]; n <- ceiling(h / 15) - 1
  side_check(f$doors, 1)
  k$box(-w, -d, w, d, 0, h, m$stone, m$stone); k$box(-w - 3, -d - 3, w + 3, -d, h - 8, h, m$kerb); k$box(-w - 3, d, w + 3, d + 3, h - 8, h, m$kerb)
  k$box(-w - 3, -d, -w, d, h - 8, h, m$kerb); k$box(w, -d, w + 3, d, h - 8, h, m$kerb)
  for (s in c("s", "n", "w", "e")) {
    flat <- s %in% c("s", "n"); out <- if (s %in% c("s", "w")) -1 else 1; edge <- if (flat) d else w; long <- if (flat) w else d
    put <- function(a, b, p, q, z0, z1, mat) { # a..b along the side, p..q outwards from its edge
      if (b - a < 1) return()
      o <- sort(out * (edge + c(p, q)))
      if (flat) k$box(a, o[1], b, o[2], z0, z1, mat) else k$box(o[1], a, o[2], b, z0, z1, mat)
    }
    x <- if (flat) -long else -long + 6
    end <- -x
    here <- Filter(function(o) o[[1]] == s, f$doors)
    for (o in c(here[order(vapply(here, `[[`, 0, 2))], list(NULL))) {
      stop <- if (is.null(o)) end else o[[2]] - o[[3]] / 2
      if (!identical(f$style, "open")) { put(x, stop, -5, -3, h, h + 32, m$rail); put(x, stop, -6, -2, h + 32, h + 36, m$frame) }
      if (is.null(o)) next
      x <- o[[2]] + o[[3]] / 2
      for (i in seq_len(n)) put(stop, x, 3 + 16 * (i - 1), 3 + 16 * i, 0, h * (n + 1 - i) / (n + 1), m$stone)
    }
  }
  k$goal("west end", -w + 40, 0, h); k$goal("back", w - 60, d - 90, h)
}

# One moored boat. (x, y) = its middle, s = which side of the jetty it lies on
moored <- function(k, x, y, s, z = 0, long = 186) {
  m <- k$m
  l <- long / 2
  at <- function(f0, f1, a0, a1, z0, z1, mat, top = mat) { # f runs towards the bow, which points at the jetty
    k$box(x + a0, y + min(-s * f0, -s * f1), x + a1, y + max(-s * f0, -s * f1), z + z0, z + z1, mat, top)
  }
  hull <- function(b, z0, z1, mat, nose = l) {
    p <- rbind(c(-b, -l), c(b, -l), c(b, l * 0.3), c(b * 0.3, nose), c(-b * 0.3, nose), c(-b, l * 0.3))
    p <- cbind(x + p[, 1], y - s * p[, 2])
    if (sum(turns(p)) < 0) p <- p[6:1, ]
    k$panel(p, z + z0, z + z1, mat)
  }
  trim <- m[[sample(c("navy", "white", "red", "teal"), 1)]]
  hull(30, -16, 10, trim, l - 8); hull(34, 10, 30, m$white)
  if (runif(1) < 0.55) { # motor cruiser
    at(-l * 0.55, l * 0.3, -24, 24, 30, 50, m$white)
    at(-l * 0.5, l * 0.36, -25, 25, 50, 64, m$navy)
    at(-l * 0.62, l * 0.25, -27, 27, 64, 69, m$white)
    if (runif(1) < 0.5) at(-l * 0.3, -l * 0.1, -20, 20, 69, 86, m$white)
  } else { # yacht with its sail furled
    at(-l * 0.25, l * 0.4, -18, 18, 30, 42, m$white)
    at(l * 0.12, l * 0.12 + 5, -2.5, 2.5, 42, 330, m$frame)
    at(-l * 0.8, l * 0.12, -4, 4, 74, 84, m[[sample(c("navy", "white", "teal"), 1)]])
  }
}

# A big motor yacht, moored stern to a jetty: x runs from the jetty to the bow. size = length, beam.
# Tall enough that nobody standing on land (eyes 128 above the water) sees over its cabins.
coast_yacht <- function(k, f) {
  m <- k$m; l <- f$size[[1]]; b <- f$size[[2]] / 2
  trim <- m[[if (is.null(f$color)) "navy" else f$color]]
  hull <- function(b, bow, z0, z1, mat) k$panel(rbind(c(84, -b), c(l * 0.6, -b), c(l * 0.85, -b * 0.6), c(bow, -5), c(bow, 5), c(l * 0.85, b * 0.6), c(l * 0.6, b), c(84, b)), z0, z1, mat)
  # A cabin with a band of dark windows and a roof that overhangs it
  cabin <- function(x0, x1, y, z0, z1) {
    k$box(x0, -y, x1, y, z0, z1, m$white)
    k$box(x0 - 1, -y - 1, x1 + 1, y + 1, z0 + (z1 - z0) * 0.4, z1 - 8, m$window, fit = TRUE)
    k$box(x0 - 16, -y - 7, x1 + 10, y + 7, z1, z1 + 5, m$white)
  }
  hull(b - 4, l - 14, -30, 18, trim); hull(b, l, 18, 50, m$white)
  k$deck(0, -b + 10, 20, b - 10, 14, 20, m$deck) # swimming platform, then the cockpit
  k$box(20, -b + 4, 84, b - 4, -30, 28, trim); k$deck(20, -b + 4, 84, b - 4, 28, 34, m$deck)
  for (s in c(-1, 1)) k$box(20, min(s * b, s * (b - 6)), 84, max(s * b, s * (b - 6)), 28, 58, m$white)
  cabin(l * 0.24, l * 0.66, b - 18, 50, 112)
  cabin(l * 0.27, l * 0.56, b - 26, 117, 168)
  for (s in c(-1, 1)) { # rail along the foredeck, and a mast
    k$slope(c(l * 0.67, s * (b * 0.86)), c(l * 0.96, s * 9), 2, 74, 78, 3, m$frame)
    for (t in c(0.02, 0.5, 0.98)) { x <- l * (0.67 + 0.29 * t); y <- s * (b * 0.86 + (9 - b * 0.86) * t); k$box(x - 1, y - 1, x + 1, y + 1, 50, 72, m$frame) }
  }
  k$box(l * 0.4 - 3, -3, l * 0.4 + 3, 3, 173, 226, m$white); k$box(l * 0.4 - 6, -24, l * 0.4 + 6, 24, 200, 205, m$white)
  k$goal("cockpit", 52, 0, 34)
}

# Floating jetty running out along x, with boats and short fingers. boats = both, left, right or none;
# skip = berths left empty on the left
coast_jetty <- function(k, f) {
  m <- k$m; len <- f$length
  k$deck(0, -40, len, 40, 14, 16, m$deck)
  k$goal("end", len - 30, 0, 16)
  for (x in seq(70, len - 150, length.out = max(2, round(len / 300)))) for (y in c(-44, 44)) {
    k$box(x - 5, y - 5, x + 5, y + 5, -90, 66, m$post); k$box(x - 6, y - 6, x + 6, y + 6, 66, 70, m$white)
  }
  boats <- if (is.null(f$boats)) "none" else f$boats
  sides <- c(if (boats %in% c("both", "left")) 1, if (boats %in% c("both", "right")) -1)
  if (!length(sides)) return(invisible())
  n <- floor((len - 60) / 196)
  for (s in sides) for (i in seq_len(n)) {
    x <- 40 + (i - 0.5) * (len - 80) / n
    e <- sort(s * c(40, 170))
    if (i %% 2 == 1) k$deck(x - 14 - 52, e[1], x + 14 - 52, e[2], 10, 14, m$deck)
    if (runif(1) < 0.8 && !(s == 1 && i %in% unlist(f$skip))) moored(k, x + 8, s * 144, s)
  }
}

# Sloping walkway from the land at x = 0 down to a jetty at the far end
coast_gangway <- function(k, f) {
  low <- -f$drop + 16
  k$deck(-14, -46, f$length + 14, 46, 6, 0, k$m$tread, zb = low)
  k$goal("middle", f$length / 2, 0, low / 2 + 3)
  for (y in c(-46, 46)) {
    k$slope(c(-10, y), c(f$length + 10, y), 3, 36, low + 36, 4, k$m$frame)
    for (x in c(0, f$length)) k$box(x - 2, y - 2, x + 2, y + 2, if (x > 0) low else 0.5, if (x > 0) low + 34 else 34, k$m$frame)
  }
}

# Boat ramp down into the water; you can swim to it and walk out. size = width
coast_ramp <- function(k, f) {
  k$slope(c(-4, 0), c(f$length, 0), f$size[[1]], 0, -f$drop - 90, 16, k$m$ramp)
}

# Arched footbridge with cable towers. Runs along x at land height, with walkways at both ends
coast_bridge <- function(k, f) {
  m <- k$m; len <- f$length; w <- f$size[[1]] / 2; rise <- f$size[[2]]
  a <- len * 0.34
  k$deck(-16, -w, a, w, 12, 0, m$deck, zb = rise)
  k$deck(a, -w, len - a, w, 12, rise, m$deck)
  k$deck(len - a, -w, len + 16, w, 12, rise, m$deck, zb = 0)
  k$goal("top", len / 2, 0, rise)
  for (y in c(-w, w)) {
    for (z in c(20, 38)) {
      k$slope(c(-16, y), c(a, y), 3, z, z + rise, 3, m$white); k$slope(c(len - a, y), c(len + 16, y), 3, z + rise, z, 3, m$white)
      k$box(a, y - 1.5, len - a, y + 1.5, z + rise - 3, z + rise, m$white)
    }
    for (x in c(a, len - a)) {
      s <- sign(y)
      k$box(x - 5, y + s * 8 - 5, x + 5, y + s * 8 + 5, -540, rise + 190, m$white)
      for (r in c(0.35, 0.8)) { # cables
        k$slope(c(x, y + s * 8), c(if (x == a) a - a * r else len - a + a * r, y + s * 2), 2.5, rise + 184 - r * 60, rise * (1 - r) + 38, 3, m$frame)
      }
    }
  }
}

# A boat out of the water on its trailer: good cover
coast_trailer <- function(k, f) {
  m <- k$m
  k$box(-24, -60, 24, 76, 12, 18, m$frame); k$box(-3, -118, 3, -60, 12, 18, m$frame)
  for (x in c(-32, 26)) k$box(x, 8, x + 6, 32, 0, 24, m$black)
  moored(k, 0, 0, 1, 36, 190)
}

# Raised garden bed. size = length, width; style = low keeps the bushes small
coast_bed <- function(k, f) {
  w <- f$size[[1]] / 2; d <- f$size[[2]] / 2
  k$box(-w, -d, w, d, 0, 14, k$m$kerb, k$m$soil)
  for (x in if (w < 50) 0 else seq(-w + 60, w - 60, length.out = max(1, round(w / 70)))) {
    if (identical(f$style, "low")) k$prop("models/props/de_inferno/bushgreensmall.mdl", x, 0, 13, sample(0:359, 1), 24, solid = 0, fade = 4500)
    else k$prop("models/props/de_inferno/bushgreenbig.mdl", x, 0, 13, sample(0:359, 1), 60, solid = 0, fade = 4500)
  }
}

# Middle of a roundabout. size = radius
coast_island <- function(k, f) {
  r <- f$size[[1]]
  k$panel(ngon_xy(c(0, 0), r, 12), 0, 10, k$m$kerb)
  k$panel(ngon_xy(c(0, 0), r - 20, 12), 10, 18, k$m$soil)
  for (a in seq(30, 330, by = 60) * pi / 180) k$prop("models/props/de_inferno/bushgreensmall.mdl", cos(a) * (r - 40), sin(a) * (r - 40), 17, 0, 24, solid = 0)
}

# Free-standing name wall, lettered on both sides. size = letter height
coast_signwall <- function(k, f) {
  m <- k$m; h <- f$size[[1]]
  w <- text_units(f$text) * h / 7 / 2 + 24
  col <- if (is.null(f$color)) "navy" else f$color
  k$box(-w, -7, w, 7, 0, 100, m[[col]]); k$box(-w - 4, -10, w + 4, 10, 100, 106, m$white)
  draw_letters(k, f$text, 0, -7, 62 - h / 2, h, letters_on(k, col))
}

# Mini golf hole. size = length, width; style adds a bump, a bend or a tunnel
coast_green <- function(k, f) {
  m <- k$m; l <- f$size[[1]] / 2; w <- f$size[[2]] / 2
  k$box(-l, -w, l, w, 0, 4, m$green)
  for (y in c(-w - 8, w)) k$box(-l - 8, y, l + 8, y + 8, 0, 13, m$brick)
  for (x in c(-l - 8, l)) k$box(x, -w, x + 8, w, 0, 13, m$brick)
  k$box(l - 32, -1, l - 30, 1, 4, 70, m$white); k$box(l - 30, -0.5, l - 8, 0.5, 54, 70, m$red)
  k$box(l - 37, -6, l - 25, 6, 4, 4.5, m$black)
  if (identical(f$style, "bump")) { k$slope(c(-40, 0), c(0, 0), 2 * w, 4.5, 18, 4, m$green); k$slope(c(0, 0), c(40, 0), 2 * w, 18, 4.5, 4, m$green) }
  if (identical(f$style, "tunnel")) {
    k$box(-46, -w, 46, -14, 4, 44, m$stone); k$box(-46, 14, 46, w, 4, 44, m$stone); k$box(-46, -w, 46, w, 44, 66, m$stone)
  }
  if (identical(f$style, "bend")) { k$box(-l * 0.3 - 6, -w, -l * 0.3 + 6, w * 0.3, 4, 26, m$brick); k$box(l * 0.2 - 6, -w * 0.3, l * 0.2 + 6, w, 4, 26, m$brick) }
}

coast_windmill <- function(k, f) {
  m <- k$m
  k$box(-38, -38, 38, -12, 0, 60, m$white); k$box(-38, 12, 38, 38, 0, 60, m$white)
  k$box(-38, -12, 38, 12, 22, 60, m$white)
  k$box(-30, -30, 30, 30, 60, 128, m$white)
  k$pyramid(-38, -38, 38, 38, 128, 168)
  k$box(-4, -46, 4, -30, 108, 116, m$black)
  for (s in c(-1, 1)) { k$box(min(4 * s, 66 * s), -44, max(4 * s, 66 * s), -42, 103, 121, m$red); k$box(-9, -44, 9, -42, if (s < 0) 50 else 116, if (s < 0) 108 else 174, m$red) }
}

# Child-sized lighthouse
coast_lighthouse <- function(k, f) {
  m <- k$m
  for (i in 0:4) k$panel(ngon_xy(c(0, 0), 44 - 4 * i, 8), i * 36, (i + 1) * 36, if (i %% 2) m$red else m$white)
  k$panel(ngon_xy(c(0, 0), 36, 8), 180, 186, m$black)
  k$panel(ngon_xy(c(0, 0), 18, 8), 186, 214, m$glow)
  k$panel(ngon_xy(c(0, 0), 26, 8), 214, 224, m$red)
}

# Playground ship: hide in the hold, stand on deck, jump off the bow
coast_ship <- function(k, f) {
  m <- k$m
  k$box(-150, -66, 90, 66, 62, 70, m$deck)
  for (y in c(-66, 60)) { k$box(-150, y, -60, y + 6, 0, 62, m$timber); k$box(10, y, 90, y + 6, 0, 62, m$timber); k$box(-150, y, 90, y + 6, 70, 98, m$timber) }
  k$box(-156, 12, -150, 66, 0, 106, m$timber)
  k$panel(rbind(c(90, -66), c(190, 0), c(90, 66)), 0, 70, m$timber); k$slope(c(96, 0), c(180, 0), 6, 100, 112, 30, m$timber)
  k$box(-6, -6, 6, 6, 70, 300, m$post); k$box(-3, -80, 3, 80, 236, 242, m$post)
  k$box(-2, -70, 2, 70, 160, 236, m$white)
  k$steps("x", -320, -150, -60, 8, 0, 70, 6)
  k$goal("deck", 50, 0, 70); k$goal("hold", -60, 0, 0)
}

coast_pump <- function(k, f) {
  m <- k$m
  k$box(-60, -20, 60, 20, 0, 8, m$kerb)
  for (x in c(-34, 34)) { k$box(x - 14, -11, x + 14, 11, 8, 74, m$red); k$box(x - 10, -12, x + 10, 12, 44, 64, m$white); k$box(x + 14, -4, x + 18, 4, 20, 56, m$black) }
}

# Roof on posts, with a back wall. size = width, depth
coast_shelter <- function(k, f) {
  m <- k$m; w <- f$size[[1]] / 2; d <- f$size[[2]] / 2
  for (x in c(-w + 6, w - 6)) for (y in c(-d + 6, d - 6)) k$box(x - 4, y - 4, x + 4, y + 4, 0, 108, m$post)
  k$box(-w - 12, -d - 12, w + 12, d + 12, 108, 118, m$roof)
  k$box(-w + 12, d - 8, w - 12, d - 4, 16, 88, m[[if (is.null(f$color)) "timber" else f$color]])
  k$box(-w + 24, d - 34, w - 24, d - 14, 14, 19, m$timber); k$box(-w + 40, d - 30, w - 40, d - 18, 0, 14, m$black)
}

# Tennis court: size = length, width
coast_court <- function(k, f) {
  m <- k$m; l <- f$size[[1]] / 2; w <- f$size[[2]] / 2
  k$box(-l, -w, l, w, 0, 2, m$court)
  for (y in c(-w + 24, w - 28)) k$box(-l + 40, y, l - 40, y + 4, 2, 2.5, m$white)
  for (x in c(-l + 40, l - 44, -l * 0.5, l * 0.5)) k$box(x, -w + 28, x + 4, w - 28, 2, 2.5, m$white)
  k$box(-1, -w + 10, 1, w - 10, 6, 38, m$net); k$box(-1.5, -w + 10, 1.5, w - 10, 38, 41, m$white)
  for (y in c(-w + 8, w - 12)) k$box(-2, y, 2, y + 4, 2, 42, m$frame)
}

# Lifeguard tower with a ramp up the back
coast_tower <- function(k, f) {
  m <- k$m
  k$box(-52, -52, 52, 52, 56, 64, m$deck)
  for (x in c(-46, 46)) for (y in c(-46, 46)) k$box(x - 4, y - 4, x + 4, y + 4, 0, 56, m$white)
  k$box(-52, -52, 52, -47, 64, 98, m$red); k$box(-52, -47, -47, 52, 64, 98, m$red); k$box(47, -47, 52, 52, 64, 98, m$red)
  for (x in c(-47, 47)) for (y in c(-47, 47)) k$box(x - 3, y - 3, x + 3, y + 3, 98, 150, m$white)
  k$box(-60, -60, 60, 60, 150, 158, m$yellow)
  k$slope(c(0, 202), c(0, 50), 56, 1, 64, 6, m$deck)
  k$goal("deck", 0, 0, 64)
}

# Painted road or parking lines. size = total length, line length, spacing
coast_line <- function(k, f) {
  for (x in seq(-f$size[[1]] / 2, f$size[[1]] / 2, by = f$size[[3]])) k$box(x - 2, 0, x + 2, f$size[[2]], 0, 0.5, k$m$white)
}
