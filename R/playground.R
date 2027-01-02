# Playground structures, designed in Source units around their own centre.
# Player size: 62 standing, 45 crouched, 32 wide; steps up to 18 are walkable.
# Level 1 decks sit at 60 with 52 underneath: you must duck to get under them.

# A small drawing kit. centre = map position, base = ground height there.
# Everything at local height 0 or below runs down through the ground.
# hang = TRUE lets things float: nothing is carried down to the bottom of the map.
# root = how far down that is (just under the surface where there are tunnels).
kit <- function(name, centre, base, angle, m, hang = FALSE, root = 0) {
  a <- angle * pi / 180
  spin <- function(p) round(cbind(centre[1] + p[, 1] * cos(a) - p[, 2] * sin(a),
                                  centre[2] + p[, 1] * sin(a) + p[, 2] * cos(a)), 2)
  parts <- list()
  goals <- list()
  props <- list()
  decals <- list()
  lights <- list()
  sites <- list()
  k <- new.env()
  k$m <- m
  k$beam <- m$beam
  k$plank <- m$plank
  push <- function(...) parts[[length(parts) + 1]] <<- list(name = name, ...)
  lift <- function(z) if (z <= 0 && !hang) root else base + z
  k$box <- function(x0, y0, x1, y1, z0, z1, mat = m$plank, top = mat, fit = FALSE, jump = FALSE, deck = NULL) {
    push(kind = "play", xy = spin(rect_xy(c(x0, y0, x1, y1))), z0 = lift(z0), z1 = base + z1, side = mat, top = top, fit = fit, jump = jump, deck = deck)
  }
  # The body of a building: also hides what is behind it from the game's drawing
  k$mass <- function(x0, y0, x1, y1, z0, z1, mat, top = mat, tile = NULL, jump = FALSE, deck = NULL) { # tile = units per texture pixel, across and down
    push(kind = "building", xy = round(spin(rect_xy(c(x0, y0, x1, y1)))), z0 = lift(z0), z1 = base + z1, side = mat, top = top, tile = tile, jump = jump, deck = deck)
  }
  # Window glass that breaks when shot
  k$pane <- function(x0, y0, x1, y1, z0, z1) {
    push(kind = "pane", xy = spin(rect_xy(c(x0, y0, x1, y1))), z0 = base + z0, z1 = base + z1, side = m$glass, top = m$glass)
  }
  k$glass <- function(p, z0, z1) { # the same, any four-cornered shape
    push(kind = "pane", xy = spin(p), z0 = base + z0, z1 = base + z1, side = m$glass, top = m$glass)
  }
  # Different outlines at the bottom and top (see loft() in R/vmf.R)
  k$loft <- function(bottom, top_xy, z0, z1, mat, top = mat, deck = NULL) {
    push(kind = "play", shape = "loft", xy = round(spin(top_xy)), foot = round(spin(bottom)), z0 = base + z0, z1 = base + z1, side = mat, top = top, deck = deck)
  }
  # Still water in a basin
  k$water <- function(x0, y0, x1, y1, z0, z1) {
    push(kind = "water", xy = round(spin(rect_xy(c(x0, y0, x1, y1)))), z0 = base + z0, z1 = base + z1, side = "tools/toolsnodraw", top = m$pool)
  }
  # A walkway over water, level or (with zb) sloping along x from z1 to zb
  k$deck <- function(x0, y0, x1, y1, thick, z1, mat, zb = z1) {
    xy <- spin(rect_xy(c(x0, y0, x1, y1)))
    if (zb == z1) push(kind = "play", xy = xy, z0 = base + z1 - thick, z1 = base + z1, side = mat, top = mat, deck = TRUE)
    else push(kind = "play", shape = "slope", xy = xy, tops = base + c(z1, zb, zb, z1), bottoms = base + c(z1, zb, zb, z1) - thick,
              z0 = base + min(z1, zb) - thick, z1 = base + max(z1, zb), side = mat, top = mat, deck = TRUE)
  }
  # A block that players must jump onto (up to 40 above where they stand)
  k$jump <- function(x0, y0, x1, y1, z1, mat, top = mat) {
    push(kind = "play", xy = spin(rect_xy(c(x0, y0, x1, y1))), z0 = root, z1 = base + z1, side = mat, top = top, jump = TRUE)
  }
  k$panel <- function(p, z0, z1, mat = m$plank) { # any four-cornered upright solid
    push(kind = "play", xy = spin(p), z0 = lift(z0), z1 = base + z1, side = mat, top = mat)
  }
  k$pyramid <- function(x0, y0, x1, y1, z0, z1) {
    push(kind = "play", shape = "pyramid", xy = spin(rect_xy(c(x0, y0, x1, y1))), z0 = base + z0, z1 = base + z1,
         side = m$shingle, top = m$shingle)
  }
  # A sloping slab from a (height za) to b (height zb): slides, ramps, walkways
  k$slope <- function(a, b, width, za, zb, thick = 6, mat = m$plank) {
    d <- (b - a) / sqrt(sum((b - a)^2))
    n <- c(-d[2], d[1]) * width / 2
    top <- base + c(za, zb, zb, za)
    push(kind = "play", shape = "slope", xy = spin(rbind(a - n, b - n, b + n, a + n)), tops = top,
         bottoms = top - thick, z0 = min(top) - thick, z1 = max(top), side = mat, top = mat)
  }
  k$ladder <- function(x0, y0, x1, y1, z0, z1) {
    push(kind = "ladder", xy = spin(rect_xy(c(x0, y0, x1, y1))), z0 = base + z0, z1 = base + z1,
         side = "tools/toolsinvisibleladder", top = "tools/toolsinvisibleladder")
  }
  # Upright planks with gaps to peek and shoot through
  k$slats <- function(x0, y0, x1, y1, z0, z1, plank = 12, gap = 7) {
    len <- max(x1 - x0, y1 - y0)
    for (s in seq(0, len - plank, by = plank + gap)) {
      if (x1 - x0 > y1 - y0) k$box(x0 + s, y0, x0 + s + plank, y1, z0, z1, m$slat)
      else k$box(x0, y0 + s, x1, y0 + s + plank, z0, z1, m$slat)
    }
  }
  # Stop just short, so a post never shares a surface with what it holds up (that flickers)
  k$posts <- function(xs, ys, z1, z0 = 0) for (x in xs) for (y in ys) k$box(x - 4, y - 4, x + 4, y + 4, z0, z1 - 0.5, m$beam)
  # Steps along x or y. from/to are the low and high ends; the deck is one more step up.
  k$steps <- function(axis, from, to, side0, side1, z0, z1, n) {
    for (i in seq_len(n)) {
      e <- sort(from + (to - from) * c(i - 1, i) / n)
      z <- z0 + (z1 - z0) * i / (n + 1)
      if (axis == "x") k$box(e[1], side0, e[2], side1, z0, z, m$beam, m$plank)
      else k$box(side0, e[1], side1, e[2], z0, z, m$beam, m$plank)
    }
  }
  # Slide with raised edges
  k$slide <- function(a, b, za, zb, width = 52) {
    k$slope(a, b, width, za, zb, 6, m$slide)
    d <- (b - a) / sqrt(sum((b - a)^2))
    n <- c(-d[2], d[1]) * (width / 2 + 2)
    for (s in c(-1, 1)) k$slope(a + n * s, b + n * s, 4, za + 16, zb + 16, 22, m$slide)
  }
  # Ladder with visible rungs up a face; d = which way the climber stands (-1 or 1 along x)
  k$rungs <- function(x, y0, y1, z0, z1, d) {
    e <- sort(c(x, x + 4 * d))
    k$ladder(e[1], y0, e[2], y1, z0, z1 + 4)
    r <- sort(c(x - 2 * d, x + d))
    for (z in seq(z0 + 10, z1 - 4, 12)) k$box(r[1], y0, r[2], y1, z, z + 3, m$beam)
  }
  # Name a spot a player must be able to reach (z = feet)
  k$goal <- function(label, x, y, z) {
    goals[[length(goals) + 1]] <<- list(name = paste(name, label), xy = as.vector(spin(cbind(x, y))), z = base + z)
  }
  k$point <- function(x, y) as.vector(spin(cbind(x, y)))
  # Stock model standing with its origin at local height z
  k$prop <- function(model, x, y, z, turn, radius, solid = 6, fade = NULL) {
    props[[length(props) + 1]] <<- list(model = model, at = c(as.vector(spin(cbind(x, y))), base + z),
                                        angle = (turn + angle) %% 360, radius = radius, solid = solid, fade = fade, fitting = TRUE)
  }
  # A real door, 47 wide and 108 high, hinged at x, y with its foot at z. It lies along local x
  # (turn 0) or y (turn 90). pair = the hinge of a second leaf that opens with it.
  k$door <- function(x, y, z, turn, skin, pair = NULL) {
    leaf <- function(x, y, turn, id, other = NULL) props[[length(props) + 1]] <<- list(model = "models/props_c17/door01_left.mdl",
      at = c(as.vector(spin(cbind(x, y))), base + z + 54), angle = (turn - 90 + angle) %% 360, radius = 6, solid = 6, fitting = TRUE, door = id, slave = other, skin = skin)
    id <- gsub(" ", "_", paste(name, "door", length(props) + 1))
    if (is.null(pair)) return(leaf(x, y, turn, id))
    leaf(x, y, turn, id, paste0(id, "b"))
    if (turn == 0) leaf(pair, y, 180, paste0(id, "b")) else leaf(x, pair, 270, paste0(id, "b"))
  }
  k$decal <- function(texture, x, y, z) {
    decals[[length(decals) + 1]] <<- list(texture = texture, at = c(as.vector(spin(cbind(x, y))), base + z))
  }
  k$light <- function(x, y, z, bright = NULL) {
    at <- c(as.vector(spin(cbind(x, y))), base + z)
    lights[[length(lights) + 1]] <<- if (is.null(bright)) at else list(at = at, bright = bright)
  }
  # Bomb site: one or more boxes, each x0, y0, x1, y1, planted from height z0 to z1
  k$site <- function(boxes, z0, z1) {
    parts <- lapply(boxes, function(b) spin(rect_xy(b)))
    xy <- do.call(rbind, parts)
    sites[[length(sites) + 1]] <<- list(name = name, parts = parts, z0 = base + z0, z1 = base + z1,
                                        rect = c(apply(xy, 2, min), apply(xy, 2, max)))
  }
  k$done <- function() list(sites = sites, parts = parts, goals = goals, props = props, decals = decals, lights = lights)
  k
}

# Three-storey fort: crawl space, main deck, upper deck, and a ladder to a lookout.
draw_castle <- function(k) {
  k$box(-180, -150, 120, 150, 52, 60)
  k$posts(c(-175, -75, 25, 115), c(-145, 0, 145), 52)
  # Crawl space: board skirts with three ways in and two inner walls
  k$box(-180, -150, -174, -30, 0, 52); k$box(-180, 30, -174, 150, 0, 52)
  k$box(114, -150, 120, 50, 0, 52);    k$box(114, 110, 120, 150, 0, 52)
  k$box(-174, -150, -104, -144, 0, 52); k$box(-44, -150, 114, -144, 0, 52)
  k$box(-174, 144, 114, 150, 0, 52)
  k$box(-20, -144, -14, 30, 0, 52); k$box(-174, 70, -90, 76, 0, 52)
  # Main deck parapets, open for the stairs and the walkway
  k$box(-180, -150, -174, 0, 60, 94)
  k$box(114, -150, 120, 150, 60, 94)
  k$box(-108, -150, 34, -144, 60, 94); k$box(100, -150, 114, -144, 60, 94)
  k$box(0, 144, 114, 150, 60, 94)
  k$steps("y", -214, -150, 36, 98, 0, 60, 4)
  # Upper deck and its stairs
  k$box(-180, 0, 0, 150, 126, 134)
  k$posts(-5, c(5, 145), 126, 60); k$posts(-100, 5, 126, 60)
  k$steps("x", 70, 0, 78, 144, 60, 134, 5)
  k$box(-70, 0, 0, 6, 134, 168); k$box(-6, 6, 0, 76, 134, 168)
  k$box(-180, 0, -70, 6, 134, 168); k$box(-180, 6, -174, 36, 134, 168)
  k$slats(-180, 36, -174, 150, 134, 206)
  k$slats(-174, 144, -66, 150, 134, 206)
  k$slide(c(-32, 150), c(-32, 330), 134, 4)
  # Lookout with a shingle spire
  k$box(-180, 40, -70, 150, 206, 214)
  k$posts(c(-175, -75), c(45, 145), 290, 134)
  k$box(-180, 40, -174, 150, 214, 248); k$box(-174, 144, -70, 150, 214, 248)
  k$box(-174, 40, -70, 46, 214, 248); k$box(-76, 46, -70, 68, 214, 248); k$box(-76, 122, -70, 144, 214, 248)
  k$pyramid(-192, 28, -58, 162, 290, 390)
  k$ladder(-70, 84, -66, 106, 134, 218)
  for (z in seq(144, 204, 12)) k$box(-72, 84, -69, 106, z, z + 3, k$beam)
  k$goal("crawl space", -100, 0, 0); k$goal("inner crawl space", 50, -60, 0)
  k$goal("main deck", 60, 0, 60); k$goal("under the upper deck", -120, 60, 60); k$goal("upper deck", -40, 60, 134)
  k$goal("lookout", -120, 95, 214)
}

# Low fort: a bigger crawl maze under a deck with a hatch, a hut and a raised turret.
draw_warren <- function(k) {
  # Deck in four pieces around the hatch
  k$box(-170, -110, -20, 120, 52, 60); k$box(36, -110, 130, 120, 52, 60)
  k$box(-20, -110, 36, -20, 52, 60);   k$box(-20, 36, 36, 120, 52, 60)
  k$posts(c(-165, -65, 125), c(-105, 115), 52)
  k$box(-14, -14, 30, 30, 0, 24) # step up inside the hatch
  # Maze: skirts with four ways in, and baffles
  k$box(-170, -110, -164, 20, 0, 52); k$box(-170, 76, -164, 120, 0, 52)
  k$box(124, -10, 130, 120, 0, 52)
  k$box(-164, -110, 60, -104, 0, 52)
  k$box(-164, 114, -60, 120, 0, 52); k$box(-4, 114, 124, 120, 0, 52)
  k$box(-110, -50, -104, 70, 0, 52); k$box(-60, -104, -54, 20, 0, 52); k$box(60, -20, 66, 114, 0, 52)
  # Deck parapets: open to the walkway (north), stairs (east) and slide (south)
  k$box(-170, -110, -164, 120, 60, 94)
  k$box(-164, 114, -134, 120, 60, 94); k$box(-66, 114, 124, 120, 60, 94)
  k$box(124, -20, 130, 120, 60, 94); k$box(124, -110, 130, -86, 60, 94)
  k$box(-70, -110, 40, -104, 60, 94); k$box(100, -110, 124, -104, 60, 94)
  k$steps("x", 194, 130, -84, -22, 0, 60, 4)
  k$slide(c(70, -110), c(70, -214), 60, 4)
  # Slatted hut with one doorway
  k$slats(44, 40, 50, 76, 60, 128); k$slats(44, 40, 124, 46, 60, 128); k$slats(118, 46, 124, 114, 94, 128)
  k$posts(c(49, 119), c(45, 109), 132, 60)
  k$pyramid(34, 30, 140, 130, 132, 200)
  # Raised turret
  k$box(-170, -110, -70, -10, 126, 134)
  k$posts(-75, c(-105, -15), 126, 60); k$posts(-165, -15, 126, 60)
  k$steps("x", 0, -70, -104, -42, 60, 134, 5)
  k$box(-170, -110, -164, -10, 134, 168); k$box(-164, -110, -70, -104, 134, 168)
  k$box(-164, -16, -70, -10, 134, 168); k$box(-76, -40, -70, -16, 134, 168)
  k$posts(c(-165, -75), c(-105, -15), 206, 134)
  k$pyramid(-180, -120, -60, 0, 206, 290)
  k$goal("crawl maze", -30, 60, 0); k$goal("far end of the maze", -138, -60, 0)
  k$goal("deck", 60, 0, 60); k$goal("hut", 84, 80, 60); k$goal("turret", -120, -60, 134)
}

# Beached wooden ship: hull to crouch behind, raised stern, mast.
draw_ship <- function(k) {
  side <- function(a, b, z1) {
    d <- (b - a) / sqrt(sum((b - a)^2)); n <- c(-d[2], d[1]) * 4
    p <- rbind(a - n, b - n, b + n, a + n)
    k$panel(p, 0, z1)
  }
  side(c(0, 156), c(-56, 70), 56); side(c(56, 70), c(0, 156), 56)
  side(c(-56, 70), c(-60, -110), 46)
  side(c(60, -110), c(58, -10), 46)
  k$box(-60, -114, 60, -106, 0, 88); k$box(-64, -110, -56, -34, 0, 88); k$box(56, -110, 64, -34, 0, 88)
  k$box(-56, -106, 56, -34, 0, 42)
  k$box(-50, -34, -6, -18, 0, 28); k$box(-50, -18, -6, -2, 0, 14)
  k$box(-5, 40, 5, 50, 0, 230); k$box(-60, 42, 60, 48, 170, 176); k$box(-40, 42, 40, 48, 205, 210)
  k$box(-3, 150, 3, 210, 52, 58)
  k$goal("hold", 0, 5, 0); k$goal("stern", 20, -70, 42)
}

# Two-level climbing frame: stand underneath, or shoot from the top.
draw_frame <- function(k) {
  k$box(-100, -50, 80, 50, 72, 80)
  k$posts(c(-95, -10, 75), c(-45, 45), 72)
  k$steps("x", -180, -100, -31, 31, 0, 80, 5)
  k$box(-100, 44, 80, 50, 80, 114); k$box(-100, -50, 80, -44, 80, 114); k$box(74, -44, 80, 44, 80, 114)
  k$slats(-60, 44, 80, 50, 0, 72)
  k$posts(c(-95, 75), c(-45, 45), 160, 80); k$box(-110, -60, 90, 60, 160, 166)
  # Monkey bars running off the end
  k$posts(200, c(-45, 45), 104)
  k$box(80, -48, 206, -42, 98, 104); k$box(80, 42, 206, 48, 98, 104)
  for (x in seq(100, 190, 18)) k$box(x, -42, x + 4, 42, 99, 103)
  k$goal("underneath", 20, 0, 0); k$goal("top", 20, 0, 80)
}

# Crawl-through box tunnel with a roof you can jump onto.
draw_tunnel <- function(k) {
  k$box(-90, -36, 90, -28, 0, 50); k$box(-90, 28, 90, 36, 0, 50); k$box(-94, -40, 94, 40, 50, 58)
  k$goal("inside", 0, 0, 0)
}

draw_logs <- function(k) {
  h <- c(14, 28, 42, 28, 14, 36, 50)
  x <- c(-90, -56, -20, 16, 50, 0, 36)
  y <- c(0, 18, 6, 22, 4, 62, 72)
  for (i in seq_along(h)) k$box(x[i] - 13, y[i] - 13, x[i] + 13, y[i] + 13, 0, h[i], k$beam)
}

# Tall slatted timber tower: open below, stairs to a first deck, stairs to a roofed top.
draw_tower <- function(k) {
  k$box(-110, -110, 110, 110, 88, 96)
  k$posts(c(-105, 105), c(-105, 105), 88); k$posts(0, c(-105, 105), 88)
  k$slats(-110, 104, 110, 110, 0, 88); k$slats(104, -110, 110, 20, 0, 88)
  k$steps("x", -200, -110, -62, 0, 0, 96, 5)
  # First deck: slatted walls to shoot through, open for the stairs and the slide
  k$slats(-110, -110, -104, -64, 96, 176); k$slats(-110, 4, -104, 110, 96, 176)
  k$slats(104, -110, 110, 110, 96, 176); k$slats(-104, 104, 104, 110, 96, 176)
  k$box(-104, -110, 30, -104, 96, 130); k$box(86, -110, 104, -104, 96, 130)
  k$slide(c(58, -110), c(58, -310), 96, 4)
  # Top deck, leaving a stairwell in one corner
  k$box(-110, -110, 110, 48, 184, 192); k$box(0, 48, 110, 110, 184, 192)
  k$posts(c(-105, 105), c(-105, 105), 296, 96)
  k$steps("x", -62, 0, 50, 102, 96, 192, 5) # room to turn at the bottom
  k$box(-110, -110, -104, 48, 192, 226); k$box(104, -110, 110, 110, 192, 226)
  k$box(-104, -110, 104, -104, 192, 226); k$box(0, 104, 104, 110, 192, 226); k$box(-104, 42, -6, 48, 192, 226)
  k$pyramid(-126, -126, 126, 126, 296, 390)
  k$goal("underneath", 0, -20, 0); k$goal("first deck", -30, -40, 96); k$goal("top deck", 50, 0, 192)
}

# Timber maze too tall to see over, with a crawl hole and a lookout block in the middle.
draw_maze <- function(k) {
  k$box(-160, -130, -50, -122, 0, 76); k$box(10, -130, 160, -122, 0, 76)
  k$box(-160, 122, -20, 130, 0, 76);   k$box(50, 122, 160, 130, 0, 76)
  k$box(-160, -122, -152, -20, 0, 76); k$box(-160, 50, -152, 122, 0, 76)
  k$box(152, -122, 160, 50, 0, 76)
  k$box(-94, -122, -86, -40, 0, 76);   k$box(-94, 10, -86, 70, 0, 76); k$box(-94, -40, -86, 10, 50, 76)
  k$box(96, -70, 104, 122, 0, 76)
  k$box(-40, -40, 40, 40, 0, 48);      k$steps("y", 80, 40, -24, 24, 0, 48, 2)
  k$goal("crawl hole", -90, -15, 0); k$goal("lookout block", 0, 0, 48); k$goal("far corner", 128, 0, 0)
}

# Stepped pyramid with crawl tunnels crossing underneath.
draw_mound <- function(k) {
  for (i in 1:3) { # low steps, cut into quarters by the tunnels
    r <- 172 - 22 * i
    for (sx in c(-1, 1)) for (sy in c(-1, 1)) {
      x <- sort(sx * c(28, r)); y <- sort(sy * c(28, r))
      k$box(x[1], y[1], x[2], y[2], 16 * (i - 1), 16 * i, k$beam, k$plank)
    }
  }
  for (i in 4:6) { r <- 172 - 22 * i; k$box(-r, -r, r, r, 16 * (i - 1), 16 * i, k$beam, k$plank) }
  k$goal("crawl crossing", 0, 0, 0); k$goal("summit", 0, 0, 96)
}

# Twin treehouses on stilts joined by a rope bridge: stairs to one, ladder to the other.
draw_stilts <- function(k) {
  for (s in c(-1, 1)) {
    x <- 130 * s
    k$box(x - 65, -65, x + 65, 65, 88, 96)
    k$posts(x + c(-60, 60), c(-60, 60), 88); k$posts(x + c(-60, 60), c(-60, 60), 186, 96)
    k$pyramid(x - 78, -78, x + 78, 78, 186, 270)
  }
  k$box(-65, -28, 65, 28, 88, 96)
  for (y in c(-26, 26)) for (z in c(116, 134)) k$box(-65, y - 2, 65, y + 2, z, z + 4, k$beam)
  # Left house: stairs on one side, slats on the others
  k$steps("y", 160, 65, -162, -98, 0, 96, 5)
  k$slats(-195, -59, -189, 59, 96, 160); k$slats(-195, -65, -65, -59, 96, 160)
  k$box(-71, 30, -65, 59, 96, 130); k$box(-71, -59, -65, -30, 96, 130)
  # Right house: ladder at the far end, slide out of the side
  k$box(189, 24, 195, 59, 96, 130); k$box(189, -59, 195, -24, 96, 130)
  k$rungs(195, -12, 12, 0, 96, 1)
  k$slats(65, 59, 195, 65, 96, 160)
  k$box(65, 30, 71, 59, 96, 130); k$box(65, -59, 71, -30, 96, 130)
  k$box(65, -65, 100, -59, 96, 130); k$box(160, -65, 195, -59, 96, 130)
  k$slide(c(130, -65), c(130, -255), 96, 4)
  k$goal("underneath", -120, 0, 0); k$goal("stairs house deck", -130, 0, 96)
  k$goal("rope bridge", 0, 0, 96); k$goal("ladder house deck", 130, 0, 96)
}

# Play train: an engine to climb and carriages to run through, 190 long.
draw_engine <- function(k) {
  k$box(-46, -95, 46, 95, 0, 16, k$beam)
  k$box(-28, -20, 28, 70, 16, 64, k$plank); k$box(-10, 36, 10, 56, 64, 116, k$beam)
  k$box(-28, 70, 28, 82, 16, 48, k$beam); k$box(-28, 82, 28, 94, 16, 32, k$beam)
  k$box(-46, -26, -28, -20, 16, 92); k$box(28, -26, 46, -20, 16, 92); k$box(-28, -26, 28, -20, 16, 58)
  k$box(-46, -95, -40, -26, 16, 54); k$box(40, -95, 46, -26, 16, 54)
  k$posts(c(-41, 41), -90, 92, 16); k$box(-52, -101, 52, -14, 92, 100)
  k$goal("cab", 0, -62, 16); k$goal("boiler", 0, 0, 64)
}

draw_carriage <- function(k) {
  k$box(-52, -95, 52, 95, 0, 16, k$beam)
  k$box(-52, -95, -46, 95, 16, 54); k$box(46, -95, 52, -26, 16, 54); k$box(46, 26, 52, 95, 16, 54)
  k$posts(c(-47, 47), c(-90, -30, 30, 90), 92, 16)
  k$box(-58, -101, 58, 101, 92, 100)
  k$rungs(-58, -11, 11, 0, 100, -1)
  k$goal("inside", 0, 0, 16); k$goal("roof", 0, 0, 100)
}

# Ranger's shed: two doorways and a slatted window. x- and y- are the door sides.
draw_shed <- function(k) {
  k$box(-88, -78, -80, -30, 0, 96); k$box(-88, 26, -80, 78, 0, 96); k$box(-88, -30, -80, 26, 82, 96)
  k$box(-80, -78, 10, -70, 0, 96); k$box(66, -78, 88, -70, 0, 96); k$box(10, -78, 66, -70, 82, 96)
  k$box(80, -70, 88, 78, 0, 96)
  k$box(-80, 70, 80, 78, 0, 46); k$slats(-80, 70, 80, 78, 46, 82); k$box(-80, 70, 80, 78, 82, 96)
  k$pyramid(-102, -92, 102, 92, 96, 160)
}

# A level leafy top beside the bridge, for a bomb site. x runs along the bridge and
# y = 0 is tucked under its edge. The top is under the girders, so there is
# no walking through below the deck. Jump up the blocks at the north end.
draw_hedge_top <- function(k) {
  m <- k$m
  top <- 152
  k$jump(-174, 0, 0, 149, top, m$leaves); k$jump(0, 0, 179, 218, top, m$leaves)
  for (i in 1:3) k$jump(-174 - 56 * i, 22, -174 - 56 * (i - 1), 118, top - 38 * i, m$beam, m$plank)
  bush <- "models/props/de_inferno/bushgreenbig.mdl"
  rim <- rbind(cbind(seq(-98, -18, 40), 121), cbind(28, c(150, 190)), cbind(seq(75, 151, 38), 190), cbind(151, seq(30, 140, 55)))
  for (z in c(0, 44, 86)) for (i in seq_len(nrow(rim))) { # leafy sides, never above the top
    k$prop(bush, rim[i, 1] + (z %% 5) * 3, rim[i, 2], z, (i * 67 + z * 5) %% 360, 70, solid = 0, fade = 2600)
  }
  k$site(list(c(-174, 0, 0, 149), c(0, 0, 179, 218)), top - 6, top + 66)
  k$decal("cstrike/{siteb", 20, 80, top)
  k$goal("bomb site, north part", -90, 75, top); k$goal("bomb site, south part", 90, 110, top)
}

build_playground <- function(items, pos, ground, m) {
  parts <- list()
  goals <- list()
  props <- list()
  decals <- list()
  lights <- list()
  sites <- list()
  anchors <- list()
  for (o in items) {
    if (isFALSE(o$enabled)) next
    centre <- pos(o$at)
    base <- ground(centre)
    k <- kit(o$name, centre, base, if (is.null(o$angle)) 0 else o$angle, m)
    draw <- switch(o$type, castle = draw_castle, warren = draw_warren, ship = draw_ship, frame = draw_frame,
                   tunnel = draw_tunnel, logs = draw_logs, tower = draw_tower, maze = draw_maze, mound = draw_mound,
                   stilts = draw_stilts, engine = draw_engine, carriage = draw_carriage, shed = draw_shed,
                   toilets = draw_toilets, hedge_top = draw_hedge_top, maintenance = draw_maintenance,
                   stop("Unknown playground type: ", o$type))
    draw(k)
    built <- k$done()
    parts <- c(parts, built$parts)
    goals <- c(goals, built$goals)
    props <- c(props, built$props)
    decals <- c(decals, built$decals)
    lights <- c(lights, built$lights)
    sites <- c(sites, built$sites)
    anchors[[o$type]] <- list(point = k$point, base = base)
  }
  # Raised walkway joining the two forts
  if (!is.null(anchors$castle) && !is.null(anchors$warren)) {
    a <- anchors$castle$point(-141, -150)
    b <- anchors$warren$point(-100, 120)
    k <- kit("walkway", c(0, 0), 0, 0, m)
    za <- anchors$castle$base + 60
    zb <- anchors$warren$base + 60
    k$slope(a, b, 60, za, zb, 8)
    d <- (b - a) / sqrt(sum((b - a)^2))
    n <- c(-d[2], d[1]) * 28
    for (s in c(-1, 1)) for (h in c(20, 38)) k$slope(a + n * s, b + n * s, 4, za + h, zb + h, 4, m$beam)
    for (f in seq(0.1, 0.9, by = 0.2)) for (s in c(-1, 1)) {
      p <- a + (b - a) * f + n * s
      k$box(p[1] - 4, p[2] - 4, p[1] + 4, p[2] + 4, 0, za + (zb - za) * f + 40, m$beam)
    }
    mid <- (a + b) / 2
    k$goal("middle", mid[1], mid[2], (za + zb) / 2)
    parts <- c(parts, k$done()$parts)
    goals <- c(goals, k$done()$goals)
  }
  list(parts = parts, goals = goals, props = props, decals = decals, lights = lights, sites = sites)
}
