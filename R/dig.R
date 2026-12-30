# Underground areas: flat rectangles cut out below the ground of a "land" map, all at
# one depth, with their own floors, walls, ceilings and lamps. "open" areas also cut
# the ground above them and hold the ramp or stairs down. First listed wins.

dig <- function(under, level, half_all, middle, m) {
  or <- function(x, default) if (is.null(x)) default else x
  check_keys(under$areas, c("name", "rect", "height", "open", "down", "style", "top", "rail", "floor", "wall", "lamps", "bright"))
  areas <- under$areas
  bed <- level - under$depth
  rects <- t(vapply(areas, function(a) unlist(a$rect) - rep(middle, 2), numeric(4)))
  open <- vapply(areas, function(a) isTRUE(a$open), NA)
  high <- vapply(areas, function(a) or(a$height, 104), 0)
  if (any(high[!open] > under$depth - 34)) stop("An underground ceiling is too close to the surface")
  xs <- sort(unique(c(rects[, c(1, 3)]))); ys <- sort(unique(c(rects[, c(2, 4)])))
  mx <- (xs[-1] + xs[-length(xs)]) / 2; my <- (ys[-1] + ys[-length(ys)]) / 2
  own <- outer(seq_along(mx), seq_along(my), Vectorize(function(i, j) {
    hit <- which(rects[, 1] < mx[i] & rects[, 3] > mx[i] & rects[, 2] < my[j] & rects[, 4] > my[j])
    if (length(hit)) hit[1] else 0L
  }))
  at <- function(i, j) if (i < 1 || j < 1 || i > nrow(own) || j > ncol(own)) 0L else own[i, j]
  parts <- list(); lights <- list()
  put <- function(r, z0, z1, side, top = side, bottom = side, name = "tunnel") {
    parts[[length(parts) + 1]] <<- list(kind = "play", name = name, xy = rect_xy(r), z0 = z0, z1 = z1, side = side, top = top, bottom = bottom)
  }
  mat <- function(a, what) m[[or(areas[[a]][[what]], if (what == "floor") "tunnel_floor" else "tunnel_wall")]]
  lid_of <- function(a) if (open[a]) level + if (or(areas[[a]]$top, 0) > 0) 0.1 else -0.5 else bed + high[a]
  # Walls stand in the solid cells beside an area. Two must never overlap: the compiler
  # drops both faces where they share a plane, which leaves a slit to see through. So at a
  # corner that sticks out, the walls running east-west stop at the ones running north-south.
  wall <- function(s, i, j, z0, z1, side) {
    r <- s[[3]]; ci <- i + s[[1]]; cj <- j + s[[2]] # the solid cell this wall stands in
    if (s[[2]] != 0) for (e in c(-1, 1)) {
      b <- at(ci + e, cj)
      if (!b) next
      corner <- r; if (e < 0) { corner[3] <- r[1] + 8; r[1] <- r[1] + 8 } else { corner[1] <- r[3] - 8; r[3] <- r[3] - 8 }
      if (z1 > lid_of(b)) put(corner, lid_of(b), z1, side) # taller than its neighbour
    } else for (e in c(-1, 1)) { # a post closes the outside of a corner that goes in
      if (at(i, j + e) || at(ci, cj + e) || at(ci + s[[1]], cj + e) || at(ci, cj + 2 * e)) next
      put(c(r[1], if (e < 0) r[2] - 8 else r[4], r[3], if (e < 0) r[2] else r[4] + 8), z0, z1, side)
    }
    put(r, z0, z1, side)
  }
  for (j in seq_along(my)) for (i in seq_along(mx)) {
    a <- own[i, j]
    if (!a) next
    r <- c(xs[i], ys[j], xs[i + 1], ys[j + 1])
    put(r, bed - 16, bed, mat(a, "floor"))
    lid <- lid_of(a)
    if (!open[a]) put(r, lid, level - 32, mat(a, "wall"))
    sides <- list(list(-1, 0, c(r[1] - 8, r[2], r[1], r[4])), list(1, 0, c(r[3], r[2], r[3] + 8, r[4])),
                  list(0, -1, c(r[1], r[2] - 8, r[3], r[2])), list(0, 1, c(r[1], r[4], r[3], r[4] + 8)))
    for (s in sides) {
      b <- at(i + s[[1]], j + s[[2]])
      if (!b) wall(s, i, j, bed - 16, lid, mat(a, "wall"))
      else if (open[a] && !open[b]) put(s[[3]], level - 32, lid, mat(b, "wall")) # the edge of the ground above the way in
    }
  }
  for (a in which(!open)) { # lamps along the middle
    r <- rects[a, ]; w <- r[3] - r[1]; h <- r[4] - r[2]
    if (identical(areas[[a]]$lamps, 0L)) next
    gap <- or(areas[[a]]$lamps, 230)
    for (x in r[1] + w * (seq_len(max(1, round(w / gap))) - 0.5) / max(1, round(w / gap))) for (y in r[2] + h * (seq_len(max(1, round(h / gap))) - 0.5) / max(1, round(h / gap))) {
      long <- if (w >= h) c(26, 5) else c(5, 26)
      put(c(x - long[1], y - long[2], x + long[1], y + long[2]), bed + high[a] - 3, bed + high[a], m$glow, name = "lamp")
      lights[[length(lights) + 1]] <- list(at = c(x, y, bed + high[a] - 14), bright = or(areas[[a]]$bright, 90))
    }
  }
  goals <- lapply(which(!open), function(a) {
    r <- rects[a, ]
    list(name = paste("tunnel", areas[[a]]$name), xy = c(mean(r[c(1, 3)]), mean(r[c(2, 4)])), z = bed)
  })
  for (a in which(open)) { # the way down
    r <- rects[a, ]; d <- areas[[a]]
    top <- level + or(d$top, 0)
    # Corners in order, starting at the high end and running down
    xy <- switch(d$down, east = rect_xy(r), west = rect_xy(r)[c(3, 4, 1, 2), ], north = rect_xy(r)[c(2, 3, 4, 1), ], south = rect_xy(r)[c(4, 1, 2, 3), ])
    if (identical(d$style, "ramp")) {
      parts[[length(parts) + 1]] <- list(kind = "play", name = "ramp", shape = "slope", xy = xy, tops = c(top, bed, bed, top) - c(0.5, 0, 0, 0.5),
        bottoms = rep(bed - 8, 4), z0 = bed - 8, z1 = top, side = mat(a, "wall"), top = m$ramp)
    } else {
      n <- ceiling((top - bed) / 15.9) - 1
      for (i in seq_len(n)) {
        f <- c(n - i, n - i + 1) / n
        lerp <- function(p, q, t) round(p + (q - p) * t)
        s <- rbind(lerp(xy[1, ], xy[2, ], f[1]), lerp(xy[1, ], xy[2, ], f[2]), lerp(xy[4, ], xy[3, ], f[2]), lerp(xy[4, ], xy[3, ], f[1]))
        parts[[length(parts) + 1]] <- list(kind = "play", name = "stairs", xy = s, z0 = bed, z1 = bed + (top - bed) * i / (n + 1), side = m$tunnel_wall, top = m$tread)
      }
    }
    if (isTRUE(d$rail)) { # keep people from falling in: every side but the way in
      e <- list(w = c(r[1] - 6, r[2] - 6, r[1], r[4] + 6), e = c(r[3], r[2] - 6, r[3] + 6, r[4] + 6),
                s = c(r[1], r[2] - 6, r[3], r[2]), n = c(r[1], r[4], r[3], r[4] + 6))
      for (s in setdiff(names(e), c(east = "w", west = "e", north = "s", south = "n")[[d$down]])) put(e[[s]], level - 0.5, level + 40, m$kerb, name = "rail")
    }
  }
  # The rock under the ground: a sheet that hides the tunnels from above, open at the ways in
  hx <- half_all[1]; hy <- half_all[2]
  # Cut a little wider than the opening, so the ground's edge is buried in the walls. On the
  # same plane as a wall the compiler drops both, leaving a slit under the barriers.
  wells <- rects[open, , drop = FALSE] + rep(c(-4, -4, 4, 4), each = sum(open))
  gx <- sort(unique(c(-hx, hx, wells[, c(1, 3)]))); gy <- sort(unique(c(-hy, hy, wells[, c(2, 4)])))
  sheet <- list()
  for (j in seq_len(length(gy) - 1)) {
    from <- NULL
    for (i in seq_len(length(gx) - 1)) {
      cx <- (gx[i] + gx[i + 1]) / 2; cy <- (gy[j] + gy[j + 1]) / 2
      hole <- any(wells[, 1] < cx & wells[, 3] > cx & wells[, 2] < cy & wells[, 4] > cy)
      if (!hole && is.null(from)) from <- gx[i]
      if (!is.null(from) && (hole || i == length(gx) - 1)) {
        sheet[[length(sheet) + 1]] <- c(from, gy[j], if (hole) gx[i] else gx[i + 1], gy[j + 1])
        from <- NULL
      }
    }
  }
  list(parts = parts, lights = lights, goals = goals, wells = wells, sheet = sheet, bed = bed, plan = rects)
}
