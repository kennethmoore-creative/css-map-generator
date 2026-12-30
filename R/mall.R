# Indoor maps: a floor plan drawn as walkable areas cut out of a solid building.
# Shopfronts fill the mall walls by themselves; big stores are furnished from the
# config with the designs in R/mall_fittings.R. All sizes are Source units.

read_mall <- function(cfg) {
  or <- function(x, default) if (is.null(x)) default else x
  check_keys(cfg$areas, c("name", "kind", "rect", "shape", "ceiling", "bright", "floor", "wall", "brand"))
  check_keys(cfg$fittings, c("name", "type", "at", "angle", "size", "text", "color", "style", "open", "seed", "enabled"))
  check_keys(cfg$fronts, c("text", "at", "width", "color", "style"))
  check_keys(cfg$props, c("model", "at", "z", "angle", "radius", "solid", "enabled"))
  check_keys(cfg$bomb_sites, c("name", "at", "size", "angle"))
  m <- cfg$materials
  top <- cfg$sky_height
  cfg$margin <- 0
  cfg$ground <- function(xy) rep(0, nrow(matrix(xy, ncol = 2)))
  poly <- function(xy) sf::st_polygon(list(rbind(xy, xy[1, ])))
  whole <- sf::st_sfc(poly(rect_xy(c(-cfg$width, -cfg$depth, cfg$width, cfg$depth) / 2)))

  # Where areas overlap, the first one listed wins
  used <- NULL
  areas <- lapply(cfg$areas, function(a) {
    xy <- if (!is.null(a$rect)) rect_xy(unlist(a$rect)) else do.call(rbind, lapply(a$shape, unlist))
    if (sum(xy[, 1] * xy[c(2:nrow(xy), 1), 2] - xy[c(2:nrow(xy), 1), 1] * xy[, 2]) < 0) xy <- xy[nrow(xy):1, ]
    kind <- cfg$kinds[[a$kind]]
    if (is.null(kind)) stop("Unknown kind of area: ", a$kind)
    a$shape <- sf::st_sfc(poly(xy))
    a$own <- if (is.null(used)) a$shape else sf::st_difference(a$shape, used)
    used <<- if (is.null(used)) a$shape else sf::st_union(used, a$shape)
    for (n in c("ceiling", "floor", "wall")) a[[n]] <- or(a[[n]], kind[[n]])
    a$tiles <- kind$tiles
    a$bright <- or(a$bright, kind$bright)
    a$shops <- isTRUE(kind$shops)
    a
  })
  names(areas) <- vapply(areas, `[[`, "", "name")

  # Shopfronts: a strip cut into the building along every free stretch of mall wall
  shops <- place_shops(areas, used, whole, cfg)
  strips <- if (length(shops)) sf::st_union(sf::st_sfc(lapply(shops, function(s) poly(s$opening)))) else sf::st_sfc()
  hollow <- if (length(shops)) sf::st_union(used, strips) else used

  cfg$floors <- list()
  cfg$blocks <- list()
  solid <- function(xy, z0, z1, side, bottom = side, kind = "building", name = "") {
    cfg$blocks[[length(cfg$blocks) + 1]] <<- list(kind = kind, name = name, xy = xy, z0 = z0, z1 = z1, side = side, top = side,
                                                  bottom = bottom)
  }
  for (xy in blocks_of(sf::st_difference(whole, hollow))) solid(xy, -16, top, m$wall)
  windows <- lapply(cfg$skylights, function(r) poly(rect_xy(unlist(r))))
  windows <- if (length(windows)) sf::st_union(sf::st_sfc(windows)) else sf::st_sfc(sf::st_polygon())
  for (a in areas) {
    for (xy in blocks_of(a$own)) cfg$floors[[length(cfg$floors) + 1]] <- list(xy = xy, material = a$floor, kind = a$kind)
    if (a$ceiling < top) for (xy in blocks_of(sf::st_difference(a$own, windows))) solid(xy, a$ceiling, top, m$wall, a$tiles, "ceiling")
  }
  for (s in shops) {
    cfg$floors[[length(cfg$floors) + 1]] <- list(xy = s$opening, material = m$shop_floor, kind = "shop")
    solid(s$opening, s$ceiling, top, m$wall, m$shop_ceiling, "ceiling")
  }
  # Wall linings, so each store can have its own walls
  for (a in Filter(function(a) !is.null(a$wall), areas)) {
    others <- sf::st_buffer(sf::st_union(do.call(c, lapply(areas[names(areas) != a$name], `[[`, "own"))), 1)
    for (e in wall_edges(a$own, others)) {
      d <- (e$b - e$a) / e$len
      n <- c(-d[2], d[1]) * 4 # the area is on the left
      xy <- round(rbind(e$a, e$b, e$b + n, e$a + n))
      if (e$len < 8) next
      solid(xy, 0, a$ceiling, a$wall, kind = "lining")
      if (is.null(a$brand)) next
      strip <- round(rbind(e$a + n, e$b + n, e$b + n * 1.25, e$a + n * 1.25)) # the store's colour, above the doors and along the floor
      if (abs(d[1]) > 0.01 && abs(d[2]) > 0.01) strip <- round(rbind(e$a, e$b, e$b + n * 1.6, e$a + n * 1.6)) # slanted: rounding needs more depth
      solid(strip, 144, 184, m[[a$brand]], kind = "lining")
      solid(strip, 0, 8, m[[a$brand]], kind = "lining")
    }
  }

  # Furniture, signs and shop interiors
  items <- lapply(cfg$fittings, function(f) { f$name <- or(f$name, f$type); f })
  parts <- list(); goals <- list(); props <- list(); decals <- list(); lights <- list()
  take <- function(b) {
    parts <<- c(parts, b$parts); goals <<- c(goals, b$goals); props <<- c(props, b$props)
    decals <<- c(decals, b$decals); lights <<- c(lights, b$lights)
  }
  for (f in Filter(function(f) or(f$enabled, TRUE), items)) {
    k <- kit(f$name, unlist(f$at), 0, or(f$angle, 0), m)
    f$z <- or(areas[[area_at(areas, unlist(f$at))]]$ceiling, top)
    draw_fitting(k, f)
    take(k$done())
  }
  for (s in shops) {
    k <- kit("shop", s$at, 0, s$angle, m)
    draw_shopfront(k, s)
    take(k$done())
  }
  # Ceiling lamps on a grid in every roofed area
  for (a in Filter(function(a) a$ceiling < top, areas)) {
    room <- sf::st_buffer(a$own, -30)
    bb <- sf::st_bbox(a$own)
    for (x in lamp_spots(bb[["xmin"]], bb[["xmax"]])) for (y in lamp_spots(bb[["ymin"]], bb[["ymax"]])) {
      p <- sf::st_point(c(x, y))
      if (!length(sf::st_intersects(p, room)[[1]])) next
      if (length(sf::st_intersects(sf::st_buffer(p, 44), windows)[[1]])) next
      parts[[length(parts) + 1]] <- list(kind = "lamp", name = "lamp", xy = rect_xy(c(x - 32, y - 16, x + 32, y + 16)),
        z0 = a$ceiling - 3, z1 = a$ceiling, side = m$lamp, top = m$lamp, fit = TRUE)
      lights[[length(lights) + 1]] <- list(at = c(x, y, a$ceiling - 14), color = cfg$light_color, bright = a$bright)
    }
  }
  cfg$blocks <- c(cfg$blocks, parts)
  cfg$goals <- goals
  cfg$decals <- decals
  cfg$lights <- lights
  cfg$areas <- areas
  middle <- sf::st_buffer(used, -20)
  cfg$indoors <- function(xy) lengths(sf::st_intersects(sf::st_as_sf(as.data.frame(xy), coords = 1:2), middle)) > 0
  cfg$shops <- shops

  square <- function(z) { p <- unlist(z$at); s <- unlist(z$size) / 2; c(p - s, p + s) }
  cfg$bomb_sites <- lapply(cfg$bomb_sites, function(s) {
    xy <- rotate_xy(rect_xy(square(s)), or(s$angle, 0))
    list(name = s$name, rect = c(apply(xy, 2, min), apply(xy, 2, max)), parts = list(xy), z0 = 0, z1 = 96)
  })
  for (s in cfg$bomb_sites) {
    cfg$goals[[length(cfg$goals) + 1]] <- list(name = paste("bomb site", s$name), xy = colMeans(s$parts[[1]]), z = 0)
  }
  cfg$buy_zones <- lapply(cfg$spawns, square)
  cfg$spawn_points <- do.call(rbind, lapply(names(cfg$spawns), function(team) {
    s <- cfg$spawns[[team]]
    g <- expand.grid(x = seq_len(s$cols), y = seq_len(s$rows))
    data.frame(team = team, x = s$at[[1]] + (g$x - (s$cols + 1) / 2) * s$spacing,
               y = s$at[[2]] + (g$y - (s$rows + 1) / 2) * s$spacing, facing = s$facing)
  }))
  own <- lapply(Filter(function(p) or(p$enabled, TRUE), cfg$props), function(p) {
    list(model = p$model, at = c(unlist(p$at), or(p$z, 0)), angle = or(p$angle, 0), radius = p$radius, solid = or(p$solid, 6))
  })
  cfg$props <- c(own, props)
  cfg
}

area_at <- function(areas, p) {
  hit <- vapply(areas, function(a) length(sf::st_intersects(sf::st_point(p), a$own)[[1]]) > 0, NA)
  if (any(hit)) which(hit)[1] else stop("Nothing can stand at ", paste(p, collapse = ", "), ": it is inside a wall")
}

lamp_spots <- function(lo, hi, gap = 250) {
  n <- max(1, round((hi - lo) / gap))
  round(lo + (seq_len(n) - 0.5) * (hi - lo) / n)
}

# Straight wall pieces of an area's outline that don't open into another area.
# Anticlockwise, so the area is on the left of a -> b.
wall_edges <- function(shape, others) {
  out <- list()
  for (p in only(shape, "POLYGON")) for (ring in seq_along(p)) {
    xy <- p[[ring]][, 1:2]
    area2 <- sum(xy[-nrow(xy), 1] * xy[-1, 2] - xy[-1, 1] * xy[-nrow(xy), 2])
    if ((area2 > 0) != (ring == 1)) xy <- xy[nrow(xy):1, ]
    for (i in seq_len(nrow(xy) - 1)) {
      line <- sf::st_sfc(sf::st_linestring(xy[i:(i + 1), ]))
      free <- sf::st_difference(line, others)
      way <- xy[i + 1, ] - xy[i, ]
      if (!length(free)) next
      for (l in only(free, "LINESTRING")) {
        a <- l[1, 1:2]
        b <- l[nrow(l), 1:2]
        if (sum((b - a) * way) < 0) { t <- a; a <- b; b <- t }
        out[[length(out) + 1]] <- list(a = a, b = b, len = sqrt(sum((b - a)^2)))
      }
    }
  }
  out
}

# Divide the free mall walls into shops. Named fronts from the config are placed
# first, at the wall nearest to where they were asked for.
place_shops <- function(areas, used, whole, cfg) {
  s <- cfg$shopfronts
  poly <- function(xy) sf::st_polygon(list(rbind(xy, xy[1, ])))
  malls <- Filter(function(a) a$shops, areas)
  if (!length(malls)) return(list())
  set.seed(s$seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  inner <- sf::st_buffer(whole, -8)
  edges <- unlist(lapply(malls, function(a) {
    others <- sf::st_buffer(sf::st_union(do.call(c, lapply(areas[names(areas) != a$name], `[[`, "own"))), 1)
    lapply(wall_edges(a$own, others), function(e) c(e, list(ceiling = a$ceiling, area = a$name)))
  }), recursive = FALSE)
  # The strip lies outside the area: on the right of a -> b
  strip_at <- function(e, from, to) {
    d <- (e$b - e$a) / e$len
    n <- c(d[2], -d[1]) * s$depth
    round(rbind(e$a + d * from + n, e$a + d * to + n, e$a + d * to, e$a + d * from))
  }
  fits <- function(xy) {
    p <- sf::st_sfc(poly(xy))
    core <- sf::st_buffer(p, -1.5)
    all(turns(xy) > 0) && !sf::st_intersects(core, used, sparse = FALSE)[1] && sf::st_covered_by(p, inner, sparse = FALSE)[1]
  }
  taken <- rep(list(list()), length(edges))
  out <- list()
  add <- function(i, from, to, extra) {
    e <- edges[[i]]
    xy <- strip_at(e, from, to)
    if (!fits(xy)) return(FALSE)
    for (o in out) if (sf::st_intersects(sf::st_buffer(sf::st_sfc(poly(xy)), -1.5), sf::st_sfc(poly(o$strip)), sparse = FALSE)[1]) return(FALSE)
    d <- (e$b - e$a) / e$len
    # Rounded corners never sit exactly on a slanted wall, which would leave a sliver
    # of wall in front of the shop. The opening therefore reaches into the mall.
    ahead <- c(-d[2], d[1]) * 3
    # Seen from the mall, left is b and right is a
    out[[length(out) + 1]] <<- c(list(strip = xy, opening = round(xy + rbind(0, 0, ahead, ahead)), at = xy[3, ], width = sqrt(sum((xy[4, ] - xy[3, ])^2)),
      angle = atan2(-d[2], -d[1]) * 180 / pi, ceiling = e$ceiling, area = e$area, depth = s$depth), extra)
    taken[[i]] <<- c(taken[[i]], list(c(from, to)))
    TRUE
  }
  for (f in cfg$fronts) {
    p <- unlist(f$at)
    gap <- vapply(edges, function(e) {
      d <- (e$b - e$a) / e$len
      t <- min(e$len, max(0, sum((p - e$a) * d)))
      sqrt(sum((e$a + d * t - p)^2)) + if (e$len < f$width) 1e6 else 0
    }, 0)
    i <- which.min(gap)
    e <- edges[[i]]
    mid <- min(e$len - f$width / 2, max(f$width / 2, sum((p - e$a) * (e$b - e$a) / e$len)))
    if (!add(i, mid - f$width / 2, mid + f$width / 2, list(text = f$text, color = f$color, style = f$style))) {
      stop("No room for the shopfront ", f$text)
    }
  }
  names_left <- sample(unlist(s$names))
  styles <- unlist(s$styles)
  for (i in seq_along(edges)) {
    e <- edges[[i]]
    cuts <- c(list(c(-1, s$corner)), taken[[i]], list(c(e$len - s$corner, e$len + 1)))
    cuts <- cuts[order(vapply(cuts, `[`, 0, 1))]
    for (j in seq_len(length(cuts) - 1)) {
      from <- cuts[[j]][2]
      room <- cuts[[j + 1]][1] - from
      n <- floor(room / s$width)
      if (n < 1) { if (room < s$narrowest) next; n <- 1 }
      w <- min(room / n, s$widest)
      from <- from + (room - n * w) / 2
      for (q in seq_len(n)) {
        named <- length(names_left) && w >= 200 && runif(1) < s$named_share
        ok <- add(i, from + (q - 1) * w, from + q * w, list(text = if (named) names_left[1], color = sample(unlist(s$colors), 1),
                                                            style = sample(styles, 1)))
        if (ok && named) names_left <- names_left[-1]
      }
    }
  }
  for (i in seq_along(out)) out[[i]]$seed <- s$seed * 1000 + i
  out
}

# Split a shape into few convex pieces: big boxes first, then what the slanted
# walls leave over.
blocks_of <- function(shape) {
  shape <- only(sf::st_make_valid(sf::st_union(shape)), "POLYGON")
  if (!length(shape)) return(list())
  xs <- ys <- numeric()
  for (p in shape) for (r in p) {
    d <- diff(r[, 1:2])
    up <- which(abs(d[, 1]) < 0.01)
    along <- which(abs(d[, 2]) < 0.01)
    xs <- c(xs, r[up, 1])
    ys <- c(ys, r[along, 2])
  }
  xs <- sort(unique(round(xs)))
  ys <- sort(unique(round(ys)))
  boxes <- list()
  if (length(xs) > 1 && length(ys) > 1) {
    nx <- length(xs) - 1
    ny <- length(ys) - 1
    cells <- expand.grid(i = seq_len(nx), j = seq_len(ny))
    shapes <- sf::st_sfc(lapply(seq_len(nrow(cells)), function(q) {
      i <- cells$i[q]; j <- cells$j[q]
      r <- rect_xy(c(xs[i] + 0.2, ys[j] + 0.2, xs[i + 1] - 0.2, ys[j + 1] - 0.2))
      sf::st_polygon(list(rbind(r, r[1, ])))
    }))
    full <- matrix(lengths(sf::st_covered_by(shapes, sf::st_union(shape))) > 0, nx, ny)
    size <- outer(diff(xs), diff(ys))
    while (any(full)) { # take the biggest box that starts at the first free cell, in either direction
      best <- NULL
      s <- which(full, arr.ind = TRUE)[1, ]
      i2 <- s[1]; while (i2 < nx && full[i2 + 1, s[2]]) i2 <- i2 + 1
      for (i in s[1]:i2) {
        j <- s[2]; while (j < ny && all(full[s[1]:i, j + 1])) j <- j + 1
        a <- sum(size[s[1]:i, s[2]:j])
        if (is.null(best) || a > best$a) best <- list(a = a, i = i, j = j)
      }
      full[s[1]:best$i, s[2]:best$j] <- FALSE
      boxes[[length(boxes) + 1]] <- rect_xy(c(xs[s[1]], ys[s[2]], xs[best$i + 1], ys[best$j + 1]))
    }
  }
  if (length(boxes)) {
    done <- sf::st_union(sf::st_sfc(lapply(boxes, function(b) sf::st_polygon(list(rbind(b, b[1, ]))))))
    shape <- sf::st_difference(sf::st_union(shape), done)
  }
  c(boxes, join_convex(convex_pieces(shape)))
}

# Join neighbouring convex pieces while the result stays convex
join_convex <- function(pieces) {
  key <- function(p) paste(p[, 1], p[, 2])
  again <- length(pieces) > 1
  while (again) {
    again <- FALSE
    i <- 1
    while (i < length(pieces)) {
      a <- pieces[[i]]
      ka <- key(a)
      for (j in seq(i + 1, length(pieces))) {
        b <- pieces[[j]]
        kb <- key(b)
        both <- which(ka %in% kb)
        if (length(both) != 2) next
        na <- nrow(a)
        if (diff(both) == 1) s <- both[1] else if (both[1] == 1 && both[2] == na) s <- na else next
        e <- s %% na + 1
        bs <- match(ka[e], kb)
        nb <- nrow(b)
        if (kb[bs %% nb + 1] != ka[s]) next
        joined <- rbind(a[((e - 1 + seq_len(na) - 1) %% na) + 1, ], if (nb > 2) b[((bs + seq_len(nb - 2)) %% nb) + 1, , drop = FALSE])
        t <- turns(joined)
        if (any(t < 0)) next
        joined <- joined[c(t[length(t)], t[-length(t)]) > 0, , drop = FALSE] # drop points in the middle of a straight side
        if (nrow(joined) < 3 || any(turns(joined) <= 0)) next
        pieces[[i]] <- joined
        pieces[[j]] <- NULL
        again <- TRUE
        break
      }
      i <- i + 1
    }
  }
  pieces
}
