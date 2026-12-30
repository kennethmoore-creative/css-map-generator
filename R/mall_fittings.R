# Furniture and shopfronts for indoor maps, drawn with the kit in R/playground.R.
# Anything on a wall is drawn with x running left to right as seen by the
# customer, y = 0 at the wall and y > 0 going into it.

# 5 x 7 letters, one number per row, as binary pixels
pixel_font <- list(
  A = c(14, 17, 17, 31, 17, 17, 17), B = c(30, 17, 17, 30, 17, 17, 30), C = c(14, 17, 16, 16, 16, 17, 14),
  D = c(30, 17, 17, 17, 17, 17, 30), E = c(31, 16, 16, 30, 16, 16, 31), F = c(31, 16, 16, 30, 16, 16, 16),
  G = c(14, 17, 16, 23, 17, 17, 15), H = c(17, 17, 17, 31, 17, 17, 17), I = c(14, 4, 4, 4, 4, 4, 14),
  J = c(7, 2, 2, 2, 2, 18, 12), K = c(17, 18, 20, 24, 20, 18, 17), L = c(16, 16, 16, 16, 16, 16, 31),
  M = c(17, 27, 21, 21, 17, 17, 17), N = c(17, 17, 25, 21, 19, 17, 17), O = c(14, 17, 17, 17, 17, 17, 14),
  P = c(30, 17, 17, 30, 16, 16, 16), Q = c(14, 17, 17, 17, 21, 18, 13), R = c(30, 17, 17, 30, 20, 18, 17),
  S = c(15, 16, 16, 14, 1, 1, 30), T = c(31, 4, 4, 4, 4, 4, 4), U = c(17, 17, 17, 17, 17, 17, 14),
  V = c(17, 17, 17, 17, 17, 10, 4), W = c(17, 17, 17, 21, 21, 21, 10), X = c(17, 17, 10, 4, 10, 17, 17),
  Y = c(17, 17, 10, 4, 4, 4, 4), Z = c(31, 1, 2, 4, 8, 16, 31), "&" = c(12, 18, 20, 8, 21, 18, 13), "-" = c(0, 0, 0, 31, 0, 0, 0)
)

# Glowing raised letters, centred on x, standing 3 in front of a wall at y
draw_letters <- function(k, text, x, y, z, height, mat = k$m$glow) {
  chars <- strsplit(toupper(text), "")[[1]]
  u <- height / 7
  wide <- ifelse(chars == " ", 3, 6)
  left <- x - (sum(wide) - 1) * u / 2
  for (i in seq_along(chars)) {
    rows <- pixel_font[[chars[i]]]
    if (!is.null(rows)) {
      on <- t(vapply(rows, function(r) bitwAnd(r, c(16L, 8L, 4L, 2L, 1L)) > 0, logical(5)))
      while (any(on)) { # biggest upright or level bar first
        s <- which(on, arr.ind = TRUE)
        s <- s[order(s[, 1], s[, 2]), , drop = FALSE][1, ]
        r2 <- s[1]; while (r2 < 7 && on[r2 + 1, s[2]]) r2 <- r2 + 1
        c2 <- s[2]; while (c2 < 5 && on[s[1], c2 + 1]) c2 <- c2 + 1
        if (r2 - s[1] >= c2 - s[2]) c2 <- s[2] else r2 <- s[1]
        on[s[1]:r2, s[2]:c2] <- FALSE
        k$box(left + (s[2] - 1) * u, y - 3, left + c2 * u, y, z + (7 - r2) * u, z + (8 - s[1]) * u, mat)
      }
    }
    left <- left + wide[i] * u
  }
}
# White letters, or black ones where the board is pale
letters_on <- function(k, color) if (isTRUE(color %in% c("yellow", "sand", "white", "orange"))) k$m$black else k$m$glow
text_units <- function(text) { ch <- strsplit(text, "")[[1]]; sum(ifelse(ch == " ", 3, 6)) - 1 }

# A row of goods: coloured cartons of different heights on one shelf
goods <- function(k, x0, x1, y0, y1, z, tall, mats, each = 40) {
  x <- x0
  while (x < x1 - 10) {
    w <- min(x1 - x, sample(seq(each * 0.6, each * 1.4, 4), 1))
    if (x1 - x - w < 10) w <- x1 - x
    k$box(x, y0, x + w - 1, y1, z, z + round(tall * runif(1, 0.7, 1)), sample(mats, 1))
    x <- x + w
  }
}

till <- function(k, x, y, z) {
  k$box(x - 9, y - 8, x + 9, y + 8, z, z + 6, k$m$black); k$box(x - 8, y - 2, x + 8, y + 1, z + 6, z + 18, k$m$navy)
}

# One shop: nobody can go in. styles: window, shutter, food, entry (doors to outside)
draw_shopfront <- function(k, s) {
  m <- k$m
  set.seed(s$seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  w <- s$width
  d <- s$depth
  zc <- s$ceiling
  head <- min(128, zc - 40)
  color <- m[[s$color]]
  k$box(0, 0, 8, d, 0, zc, m$pier); k$box(w - 8, 0, w, d, 0, zc, m$pier)
  k$box(8, 6, w - 8, d, head, zc, m$wall)               # wall over the shop
  k$box(8, 2, w - 8, 6, head, min(zc, head + 56), color) # name board
  if (!is.null(s$text)) {
    size <- min(34, (w - 36) / text_units(s$text) * 7)
    draw_letters(k, s$text, w / 2, 2, head + 28 - size / 2, size, letters_on(k, s$color))
  }
  if (s$style == "shutter") { k$box(8, 12, w - 8, 20, 0, head, m$shutter); return(invisible()) }
  if (s$style == "entry") { # glass doors with daylight behind
    k$box(8, 40, w - 8, 44, 0, head, m$glow)
    for (x in seq(8, w - 12, length.out = 5)) k$box(x, 10, x + 4, 16, 0, head - 4, m$frame)
    k$box(8, 9, w - 8, 17, head - 4, head, m$frame); k$box(8, 9, w - 8, 17, 40, 44, m$frame)
    k$box(12, 12, w - 12, 14, 0, head - 4, m$glass)
    return(invisible())
  }
  k$box(8, 10, w - 8, 18, 0, 10, m$frame)               # sill
  k$box(8, 10, w - 8, 18, head - 6, head, m$frame)
  for (x in c(w * 0.36, w * 0.62)) k$box(x, 11, x + 4, 17, 10, head - 6, m$frame)
  k$box(8, 13, w - 8, 15, 10, head - 6, m$glass)
  k$light(w / 2, 26, head - 14, 28)
  mats <- unlist(m[c("red", "yellow", "blue", "navy", "teal", "white", "orange", "sand")])
  if (s$style == "food") {
    k$box(10, 24, w - 10, 40, 0, 42, color, m$counter)
    k$box(16, 60, w - 16, 63, 74, 110, m$black)
    for (x in seq(24, w - 56, by = 44)) k$box(x, 57, x + 34, 60, 80, 104, sample(mats, 1))
    till(k, w * 0.3, 32, 42)
    goods(k, w * 0.45, w - 20, 27, 37, 42, 12, m$fruit, 30)
  } else {
    look <- sample(3, 1)
    if (look == 1) { # shelves of stock
      for (z in c(30, 58, 86)) {
        k$box(14, 44, w - 14, d - 1, z, z + 2, m$white)
        goods(k, 18, w - 18, 48, d - 4, z + 2, 20, mats, 34)
      }
    } else if (look == 2) { # clothes on a rail and a plinth
      k$box(14, 50, w - 14, 53, 84, 86, m$frame)
      goods(k, 20, w - 20, 47, 56, 40, 1, mats, 14)
      for (x in seq(20, w - 34, by = 15)) k$box(x, 44, x + 11, 59, 42 + sample(0:12, 1), 83, sample(mats, 1))
      k$box(24, 24, w * 0.34, 38, 0, 22, m$white)
    } else { # screens and plinths
      for (x in seq(20, w - 60, by = 62)) k$box(x, d - 5, x + 48, d - 1, 60, 92, sample(c(m$navy, m$black, m$teal), 1))
      for (x in seq(24, w - 50, by = 56)) { k$box(x, 28, x + 30, 46, 0, 34, m$white); k$box(x + 6, 32, x + 24, 42, 34, 44, sample(mats, 1)) }
    }
  }
}

draw_fitting <- function(k, f) {
  set.seed(if (is.null(f$seed)) round(sum(abs(unlist(f$at)[1:2]) * c(3, 7))) else f$seed,
           kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  draw <- switch(f$type, sign = fit_sign, gondola = fit_gondola, checkout = fit_checkout, fridges = fit_fridges, produce = fit_produce,
                 rack = fit_rack, table = fit_table, counter = fit_counter, kiosk = fit_kiosk, planter = fit_planter, board = fit_board,
                 dining = fit_dining, column = fit_column, wall = fit_wall, bays = fit_bays, mezzanine = fit_mezzanine,
                 lounge = fit_lounge, beds = fit_beds, pallet = fit_pallet, fountain = fit_fountain, site = fit_site,
                 bridge = fit_bridge, hoop = fit_hoop, treadmill = fit_treadmill, barber = fit_barber,
                 stop("Unknown fitting: ", f$type))
  draw(k, f)
}
stock_colors <- function(m) unlist(m[c("red", "yellow", "blue", "navy", "teal", "white", "orange", "sand", "green")])

# Big store name on a coloured board. size = letter height
fit_sign <- function(k, f) {
  h <- if (is.null(f$size)) 48 else f$size[[1]]
  z <- if (length(f$at) > 2) f$at[[3]] else min(200, f$z - h / 2 - 14)
  w <- text_units(f$text) * h / 7 + h * 0.6
  k$box(-w / 2, -5, w / 2, 0, z - h * 0.75, z + h * 0.75, k$m[[f$color]])
  draw_letters(k, f$text, 0, -5, z - h / 2, h, letters_on(k, f$color))
}

# Supermarket shelving, stocked on both sides. size = length, height
fit_gondola <- function(k, f) {
  m <- k$m; len <- f$size[[1]] / 2; h <- f$size[[2]]
  mats <- if (identical(f$style, "books")) m$books else stock_colors(m)
  k$box(-len, -20, len, 20, 0, 8, m$black)
  k$box(-len, -2, len, 2, 8, h, m$white)
  for (x in c(-len, len - 3)) k$box(x, -19, x + 3, 19, 8, h, if (is.null(f$color)) m$white else m[[f$color]])
  n <- if (h > 70) 3 else 2
  gap <- (h - 10) / n
  for (i in seq_len(n)) {
    z <- 8 + (i - 1) * gap
    if (i > 1) k$box(-len + 3, -18, len - 3, 18, z, z + 2, m$white)
    for (s in c(-1, 1)) goods(k, -len + 6, len - 6, if (s < 0) -16 else 3, if (s < 0) -3 else 16, z + if (i > 1) 2 else 0, gap - 6, mats, 30)
  }
}

# A till with a conveyor belt; low enough to shoot over
fit_checkout <- function(k, f) {
  m <- k$m
  k$box(-20, -64, 12, 64, 0, 36, m[[if (is.null(f$color)) "white" else f$color]], m$counter)
  k$box(-14, -56, 6, 24, 36, 38, m$black)
  till(k, -4, 44, 36)
  k$box(12, 20, 15, 60, 0, 58, m$white)
  k$box(-6, 60, -2, 64, 36, 96, m$frame); k$box(-16, 58, 8, 66, 96, 112, m$glow)
}

# A run of fridges against a wall
fit_fridges <- function(k, f) {
  m <- k$m; len <- f$size[[1]] / 2
  k$box(-len, -30, len, 0, 0, 14, m$black)
  k$box(-len, -4, len, 0, 14, 96, m$white)
  k$box(-len, -30, len, 0, 96, 108, m[[if (is.null(f$color)) "white" else f$color]])
  for (z in c(14, 42, 69)) {
    if (z > 14) k$box(-len + 2, -24, len - 2, -4, z - 2, z, m$white)
    goods(k, -len + 4, len - 4, -22, -5, z, 21, stock_colors(m), 26)
  }
  for (x in seq(-len, len - 4, length.out = max(2, round(len / 48) + 1))) k$box(x, -30, x + 4, -4, 14, 96, m$frame)
  for (x in seq(-len + 70, len - 40, by = 140)) k$light(x, -44, 88, 14)
}

# Fruit and vegetable stand: sloping trays either side
fit_produce <- function(k, f) {
  m <- k$m; len <- f$size[[1]] / 2
  k$box(-len, -34, len, 34, 0, 26, m$wood)
  k$box(-len, -4, len, 4, 26, 52, m$wood)
  n <- max(1, round(len / 32))
  e <- seq(-len, len, length.out = n + 1)
  for (i in seq_len(n)) for (s in c(-1, 1)) {
    k$slope(c((e[i] + e[i + 1]) / 2, s * 33), c((e[i] + e[i + 1]) / 2, s * 4), e[i + 1] - e[i] - 4, 32, 46, 6, sample(m$fruit, 1))
  }
}

# Round-ended clothes rail
fit_rack <- function(k, f) {
  m <- k$m; len <- f$size[[1]] / 2
  for (x in c(-len, len - 3)) k$box(x, -2, x + 3, 1, 0, 58, m$frame)
  k$box(-len, -14, -len + 3, 14, 0, 3, m$frame); k$box(len - 3, -14, len, 14, 0, 3, m$frame)
  k$box(-len, -1.5, len, 0.5, 58, 60, m$frame)
  mats <- sample(stock_colors(m), 3)
  for (x in seq(-len + 6, len - 16, by = 14)) k$box(x, -11, x + 10, 11, 14 + sample(0:10, 1), 57, sample(mats, 1))
}

# Display table with folded or boxed stock
fit_table <- function(k, f) {
  m <- k$m; w <- f$size[[1]] / 2; d <- f$size[[2]] / 2
  k$box(-w, -d, w, d, 28, 32, m$wood)
  k$box(-w + 6, -d + 6, w - 6, d - 6, 0, 28, m$white)
  for (y in c(-d + 6, 4)) goods(k, -w + 6, w - 6, y, y + d - 10, 32, 16, stock_colors(m), 28)
}

# Beauty counter: a glass-topped square with a lit pillar in the middle
fit_counter <- function(k, f) {
  m <- k$m; w <- f$size[[1]] / 2; d <- f$size[[2]] / 2
  col <- m[[if (is.null(f$color)) "white" else f$color]]
  k$box(-w, -d, w, -d + 18, 0, 40, col, m$counter); k$box(-w, d - 18, w, d, 0, 40, col, m$counter)
  k$box(-w, -d + 18, -w + 18, d - 18, 0, 40, col, m$counter); k$box(w - 18, -d + 18, w, d - 18, 0, 40, col, m$counter)
  k$box(-18, -18, 18, 18, 0, 104, col)
  k$box(-20, -20, 20, 20, 104, 112, m$glow)
  goods(k, -w + 4, w - 4, -d + 5, -d + 13, 40, 12, stock_colors(m), 22)
  goods(k, -w + 4, w - 4, d - 13, d - 5, 40, 12, stock_colors(m), 22)
}

# Pop-up stand in the middle of the mall: tall core, so it breaks long views
fit_kiosk <- function(k, f) {
  m <- k$m; w <- f$size[[1]] / 2; d <- f$size[[2]] / 2
  col <- m[[if (is.null(f$color)) "white" else f$color]]
  k$box(-w, -d, w, d, 0, 40, col, m$counter)
  k$box(-w + 14, -d + 14, w - 14, d - 14, 40, 100, m$white)
  for (z in c(44, 72)) for (s in c(-1, 1)) goods(k, -w + 18, w - 18, if (s < 0) -d + 6 else d - 14, if (s < 0) -d + 14 else d - 6, z, 20, stock_colors(m), 30)
  k$box(-w, -d, w, d, 100, 124, col)
  if (!is.null(f$text)) {
    size <- min(18, (2 * w - 12) / text_units(f$text) * 7)
    draw_letters(k, f$text, 0, -d, 112 - size / 2, size, letters_on(k, f$color))
  }
}

# Low planter with seats
fit_planter <- function(k, f) {
  m <- k$m; w <- f$size[[1]] / 2; d <- f$size[[2]] / 2
  k$box(-w, -d, w, d, 0, 20, m$wood); k$box(-w + 14, -d + 14, w - 14, d - 14, 20, 34, m$white, m$leaves)
  for (x in seq(-w + 34, w - 34, length.out = max(1, floor(w / 30)))) {
    k$prop("models/props/de_inferno/bushgreensmall.mdl", x, 0, 32, sample(0:359, 1), 24, solid = 0)
  }
}

# Shopping centre directory
fit_board <- function(k, f) {
  m <- k$m
  k$box(-34, -7, 34, 7, 0, 108, m$navy)
  for (s in c(-1, 1)) {
    y <- if (s < 0) -9 else 7
    k$box(-28, y, 28, y + 2, 30, 84, m$glow)
    for (z in seq(38, 74, by = 9)) k$box(-24, if (s < 0) -10 else 9, sample(-6:22, 1), if (s < 0) -9 else 10, z, z + 4, sample(stock_colors(m), 1))
  }
}

fit_dining <- function(k, f) {
  m <- k$m
  k$box(-17, -40, 17, 40, 29, 32, m$white); k$box(-4, -28, 4, 28, 0, 29, m$black)
  for (x in c(-30, 30)) { k$box(x - 8, -40, x + 8, 40, 15, 18, m[[sample(c("red", "yellow", "teal", "orange"), 1)]]); k$box(x - 3, -30, x + 3, 30, 0, 15, m$black) }
  k$box(-6, -20, 6, -8, 32, 34, m$red); k$box(-8, 14, 8, 26, 32, 33, m$sand)
}

fit_column <- function(k, f) {
  s <- f$size[[1]] / 2
  k$box(-s, -s, s, s, 0, f$z, k$m[[if (is.null(f$color)) "white" else f$color]])
  k$box(-s - 3, -s - 3, s + 3, s + 3, 0, 10, k$m$black)
}

# Plain partition. size = length, thickness, height
fit_wall <- function(k, f) {
  k$box(-f$size[[1]] / 2, -f$size[[2]] / 2, f$size[[1]] / 2, f$size[[2]] / 2, 0, min(f$size[[3]], f$z), k$m[[f$color]])
}

# Painted parking bays. size = total length, bay depth
fit_bays <- function(k, f) {
  for (x in seq(-f$size[[1]] / 2, f$size[[1]] / 2, by = 110)) k$box(x - 2, 0, x + 2, f$size[[2]], 0, 0.5, k$m$line)
}

# Upper floor along a wall with a wide escalator at the left end, or at the right
# end with style "mirror", or none with "flat". size = length, depth, height.
# open = from, to: a stretch without railing, where another upper floor joins on.
fit_mezzanine <- function(k, f) {
  m <- k$m; len <- f$size[[1]]; d <- f$size[[2]]; h <- f$size[[3]]
  s <- if (identical(f$style, "mirror")) -1 else 1
  edge <- m[[if (is.null(f$color)) "white" else f$color]]
  box <- function(x0, y0, x1, y1, ...) k$box(min(s * x0, s * x1), y0, max(s * x0, s * x1), y1, ...)
  box(0, 0, len, d, h - 10, h, m$white, m$carpet)
  for (x in c(12, len / 2, len - 12)) box(x - 8, d - 20, x + 8, d - 4, 0, h - 10, m$white)
  gap <- if (is.null(f$open)) c(len, len) else unlist(f$open)
  for (r in list(c(0, gap[1]), c(gap[2], len))) if (diff(r) > 0) {
    box(r[1], d, r[2], d + 1, h - 12, h + 2, edge)
    box(r[1], d - 4, r[2], d, h, h + 34, m$glass); box(r[1], d - 5, r[2], d + 1, h + 34, h + 38, m$frame)
  }
  k$goal("upper floor", s * (len - 60), d / 2, h)
  if (identical(f$style, "flat")) return(invisible())
  box(0, 0, 4, 10, h, h + 34, m$frame)
  n <- ceiling(h / 8)
  run <- 13
  for (i in seq_len(n - 1)) box(-run * (n - i), 12, -run * (n - i - 1), d - 12, 0, 8 * i, m$tread, m$tread)
  for (y in c(6, d - 12)) { # one wide flight: players on slanted stairs need the room
    k$slope(c(s * (-run * (n - 1) - 6), y + 3), c(s * 2, y + 3), 6, 42, h + 38, 6, m$black)
    k$slope(c(s * (-run * (n - 1) - 6), y + 3), c(s * 2, y + 3), 3, 36, h + 32, 34, m$glass)
  }
  k$goal("escalator", -s * run * (n - 1) / 2, d / 2, 8 * floor(n / 2))
}

# Skybridge over a corridor. size = span, width, height, depth of the doorways it
# joins (areas in the config; the wall below each doorway is filled in here); a
# fifth number if the doorway on the right is deeper. color and style: the
# colours of the stores at the left and right end
fit_bridge <- function(k, f) {
  m <- k$m; x <- f$size[[1]] / 2; w <- f$size[[2]] / 2; h <- f$size[[3]]; deep <- f$size[[4]]
  right <- if (length(f$size) > 4) f$size[[5]] else deep
  k$box(-x, -w, x, w, h - 10, h, m$white, m$carpet)
  for (e in list(c(-x - deep, -x), c(x, x + right))) k$box(e[1], -w, e[2], w, 0, h, m$white, m$carpet)
  for (y in c(-w, w - 4)) { k$box(-x, y, x, y + 4, h, h + 34, m$glass); k$box(-x, y - 1, x, y + 5, h + 34, h + 38, m$frame) }
  for (y in c(-w - 1, w)) {
    k$box(-x, y, 0, y + 1, h - 12, h + 2, m[[if (is.null(f$color)) "white" else f$color]])
    k$box(0, y, x, y + 1, h - 12, h + 2, m[[if (is.null(f$style)) "white" else f$style]])
  }
  k$goal("middle", 0, 0, h)
}

# Half a basketball court on the floor, with the hoop at the back. size = width, length
# (the hoop looks along local -y)
fit_hoop <- function(k, f) {
  m <- k$m; w <- min(f$size[[1]], 280) / 2; d <- f$size[[2]]
  line <- function(x0, y0, x1, y1) k$box(x0, y0, x1, y1, 0, 0.5, m$line)
  line(-w, -d, w, -d + 4); line(-w, -d + 4, -w + 4, 0); line(w - 4, -d + 4, w, 0)
  line(-50, -150, 50, -146); line(-50, -146, -46, 0); line(46, -146, 50, 0)
  k$box(-5, -14, 5, -4, 0, 150, m$black); k$box(-3, -40, 3, -14, 136, 142, m$black)
  k$box(-36, -44, 36, -40, 112, 160, m$glow)
  k$box(-12, -48, 12, -44, 119, 122, m$orange); k$box(-12, -68, 12, -64, 119, 122, m$orange)
  k$box(-12, -64, -8, -48, 119, 122, m$orange); k$box(8, -64, 12, -48, 119, 122, m$orange)
}

fit_treadmill <- function(k, f) {
  m <- k$m
  k$box(-16, -40, 16, 34, 0, 9, m$frame, m$black)
  for (x in c(-16, 12)) k$box(x, 26, x + 4, 34, 9, 50, m$frame)
  k$box(-16, 24, 16, 34, 50, 60, m$navy)
}

# Hairdressers' island: mirrors and chairs on both sides. size = length
fit_barber <- function(k, f) {
  m <- k$m; len <- f$size[[1]] / 2
  k$box(-len, -4, len, 4, 0, 88, m$white)
  k$box(-len, -14, len, -4, 30, 33, m$wood); k$box(-len, 4, len, 14, 30, 33, m$wood)
  n <- floor(2 * len / 90)
  for (x in (seq_len(n) - (n + 1) / 2) * 90) for (s in c(-1, 1)) {
    b <- function(x0, y0, x1, y1, ...) k$box(x + x0, min(s * y0, s * y1), x + x1, max(s * y0, s * y1), ...)
    b(-22, 4, 22, 6, 38, 80, m$navy)                    # mirror
    b(-5, 40, 5, 50, 0, 14, m$frame)                    # chair
    b(-12, 33, 12, 57, 14, 20, m$red); b(-12, 57, 12, 61, 14, 46, m$red)
  }
}

fit_lounge <- function(k, f) {
  k$prop("models/props/cs_office/sofa.mdl", 0, -50, 0, 90, 50)
  k$prop("models/props/cs_office/sofa_chair.mdl", -60, 20, 0, 0, 30)
  k$box(-30, -4, 34, 28, 14, 17, k$m$wood); k$box(-26, 0, 30, 24, 0, 14, k$m$black)
}

fit_beds <- function(k, f) {
  m <- k$m
  for (x in c(-70, 70)) {
    k$box(x - 34, -44, x + 34, 40, 0, 12, m$wood); k$box(x - 32, -42, x + 32, 36, 12, 22, m$white)
    k$box(x - 33, -43, x + 33, 4, 22, 25, m[[sample(c("blue", "red", "teal", "sand"), 1)]])
    k$box(x - 34, 40, x + 34, 46, 0, 44, m$wood)
    for (s in c(-15, 15)) k$box(x + s - 11, 18, x + s + 11, 34, 22, 28, m$white)
  }
  k$box(-14, 24, 14, 44, 0, 24, m$wood); k$box(-6, 29, 6, 39, 24, 42, m$lampshade)
}

# Stock waiting to be unpacked. style: high or low
fit_pallet <- function(k, f) {
  k$prop(if (identical(f$style, "high")) "models/props/cs_assault/box_stack1.mdl" else "models/props/cs_assault/box_stack2.mdl", 0, 0, 0, 0, 64)
}

fit_fountain <- function(k, f) {
  k$box(-80, -80, 80, 80, 0, 14, k$m$white, k$m$counter)
  k$prop("models/props/de_inferno/fountain.mdl", 0, 0, 14, 0, 58)
}

# Bomb site marking: painted letter on the floor
fit_site <- function(k, f) k$decal(paste0("cstrike/{site", tolower(f$text)), 0, 0, 0)
