# Waterside maps: flat land at one height, cut from the sea. The config's "land"
# shapes are drawn over each other (first listed wins) and share one jigsaw of
# ground; shores, houses and structures stand on it. Designs are in R/coast_fittings.R.
# Coordinates are Source units, x east and y north. Shapes with "frame" use that
# frame's own axes instead (for the pier: x out along it, y to its left).
# With no "land" at all it is open sea, and land_level is only the height things are measured from.

read_coast <- function(cfg) {
  or <- function(x, default) if (is.null(x)) default else x
  check_keys(cfg[["land"]], c("name", "kind", "shape", "rect", "line", "width", "circle", "frame", "fall"))
  check_keys(cfg$shores, c("points", "line", "width", "frame", "style", "seed", "raise", "lawn"))
  check_keys(cfg$railings, c("points", "frame"))
  check_keys(cfg$barriers, c("points", "frame", "length", "gap", "height"))
  check_keys(cfg$house_rows, c("from", "to", "count", "width", "depth", "skip", "seed", "open", "tiled", "fence", "ladders"))
  check_keys(cfg$fittings, c("name", "type", "at", "from", "to", "angle", "frame", "size", "text", "color", "style", "seed", "enabled",
                             "doors", "windows", "boats", "upper", "height", "bars", "ladders", "up", "parapet", "back", "clutter", "skip"))
  check_keys(cfg$props, c("model", "at", "z", "angle", "radius", "solid", "frame", "enabled", "on"))
  check_keys(cfg$tree_lines, c("from", "to", "every", "model", "z", "radius", "frame"))
  m <- cfg$materials
  level <- cfg$land_level
  sea <- !is.null(cfg$water)
  water <- if (sea) cfg$water$level else 0
  half <- c(cfg$width, cfg$depth) / 2
  middle <- unlist(cfg$middle)

  # Any point or list of points in the config -> map units around the map's middle
  place <- function(p, frame = NULL) {
    p <- if (is.list(p)) do.call(rbind, lapply(p, unlist)) else matrix(p, ncol = 2)
    if (!is.null(frame)) {
      f <- cfg$frames[[frame]]
      if (is.null(f)) stop("Unknown frame: ", frame)
      a <- f$angle * pi / 180
      p <- cbind(f$at[[1]] + p[, 1] * cos(a) - p[, 2] * sin(a), f$at[[2]] + p[, 1] * sin(a) + p[, 2] * cos(a))
    }
    unname(sweep(p, 2, middle))
  }
  turn <- function(x) or(x$angle, 0) + if (is.null(x$frame)) 0 else cfg$frames[[x$frame]]$angle
  poly <- function(xy) sf::st_polygon(list(rbind(xy, xy[1, ])))
  band <- function(xy, width) {
    sf::st_buffer(sf::st_linestring(xy), width / 2, endCapStyle = "FLAT", joinStyle = "MITRE", mitreLimit = 3)
  }
  shapes <- lapply(cfg[["land"]], function(l) {
    sf::st_sfc(if (!is.null(l$line)) band(place(l$line, l$frame), l$width)
      else if (!is.null(l$circle)) poly(sweep(ngon_xy(c(0, 0), l$circle[[3]], 24), 2, -place(unlist(l$circle)[1:2], l$frame)))
      else if (!is.null(l$rect)) poly(place(split(rect_xy(unlist(l$rect)), 1:4), l$frame))
      else poly(place(l$shape, l$frame)))
  })
  names(shapes) <- vapply(cfg[["land"]], `[[`, "", "name")
  if (anyDuplicated(names(shapes))) stop("Two areas of land share a name")
  ocean <- !length(cfg[["land"]])
  land <- if (ocean) sf::st_sfc(sf::st_polygon()) else sf::st_union(do.call(c, unname(shapes)))

  # Beaches fall away from the first edge of their shape
  falls <- lapply(Filter(function(l) !is.null(l$fall), cfg[["land"]]), function(l) {
    xy <- place(l$shape, l$frame)
    d <- (xy[2, ] - xy[1, ]) / sqrt(sum((xy[2, ] - xy[1, ])^2))
    n <- c(d[2], -d[1])
    if (sum((xy[3, ] - xy[2, ]) * n) < 0) n <- -n
    list(area = sf::st_buffer(shapes[[l$name]], 12), start = xy[1, ], n = n, slope = l$fall)
  })
  roomy <- sf::st_buffer(land, 14)
  inside <- function(xy, shape) lengths(sf::st_intersects(sf::st_as_sf(data.frame(x = xy[, 1], y = xy[, 2]), coords = 1:2), shape)) > 0
  cfg$ground <- function(xy) {
    xy <- matrix(xy, ncol = 2)
    z <- ifelse(inside(xy, roomy), level, 0)
    for (f in falls) {
      i <- z > 0 & inside(xy, f$area)
      z[i] <- pmax(water - 60, level - pmax(0, sweep(xy[i, , drop = FALSE], 2, f$start) %*% f$n) * f$slope)
    }
    z
  }
  if (sea) cfg$dry <- water - 20 # lower than this and you are swimming

  hx <- half[1] + cfg$margin
  hy <- half[2] + cfg$margin
  whole <- sf::st_sfc(poly(rect_xy(c(-hx, -hy, hx, hy))))
  root <- 0
  cut <- NULL
  tunnels <- NULL
  if (!is.null(cfg$underground)) {
    tunnels <- dig(cfg$underground, level, c(hx, hy), middle, m)
    root <- level - 20
    cfg$ground_base <- level - 16
    cfg$wells <- tunnels$wells
    cfg$sheet <- tunnels$sheet
    cfg$under_plan <- tunnels$plan
    cut <- sf::st_union(sf::st_sfc(lapply(seq_len(nrow(tunnels$wells)), function(i) poly(rect_xy(tunnels$wells[i, ])))))
  }
  used <- NULL
  layers <- lapply(shapes, function(s) {
    s <- sf::st_intersection(s, whole)
    if (!is.null(cut)) s <- sf::st_difference(s, cut)
    own <- if (is.null(used)) s else sf::st_difference(s, used)
    used <<- if (is.null(used)) s else sf::st_union(used, s)
    own
  })
  tiles <- if (!ocean) jigsaw(rev(layers), whole, "sea", grid = cfg$ground_grid)
  kinds <- vapply(cfg[["land"]], `[[`, "", "kind")
  cfg$surfaces <- lapply(unique(kinds), function(k) {
    if (is.null(cfg$ground_kinds[[k]])) stop("Unknown kind of ground: ", k)
    list(kind = k, material = cfg$ground_kinds[[k]], pieces = unlist(unname(tiles[names(shapes)[kinds == k]]), recursive = FALSE))
  })
  cfg$surfaces <- Filter(function(s) length(s$pieces) > 0, cfg$surfaces)

  parts <- list(); goals <- list(); props <- list(); decals <- list(); lights <- list()
  take <- function(b) {
    parts <<- c(parts, b$parts); goals <<- c(goals, b$goals); props <<- c(props, b$props)
    decals <<- c(decals, b$decals); lights <<- c(lights, b$lights)
  }
  if (!is.null(tunnels)) { parts <- tunnels$parts; lights <- tunnels$lights; goals <- tunnels$goals }
  for (s in cfg$shores) {
    xy <- if (!is.null(s$points)) place(s$points, s$frame) else around(place(s$line, s$frame), s$width)
    take(shore(xy, s, level + or(s$raise, 0), water, m))
    if (!is.null(s$lawn)) { # raised ground behind a raised shore
      lawn <- place(s$lawn, s$frame)
      parts <- c(parts, list(list(kind = "play", name = "raised lawn", xy = round(lawn), z0 = root, z1 = level + s$raise, side = m$stone, top = cfg$ground_kinds$grass)))
      goals <- c(goals, list(list(name = "raised lawn", xy = colMeans(lawn), z = level + s$raise)))
    }
  }
  # Low concrete blocks in a row just inside the water's edge (land on the left): cover from the other shore
  for (r in cfg$barriers) {
    xy <- offset_line(place(r$points, r$frame), -22)
    for (i in seq_len(nrow(xy) - 1)) {
      d <- xy[i + 1, ] - xy[i, ]; len <- sqrt(sum(d^2)); n <- max(1, floor((len + r$gap) / (r$length + r$gap)))
      k <- kit("barrier", xy[i, ], level, atan2(d[2], d[1]) * 180 / pi, m, root = root)
      for (a in (seq_len(n) - 0.5) * len / n) k$box(a - r$length / 2, -7, a + r$length / 2, 7, 0, r$height, m$stone, m$kerb)
      take(k$done())
    }
  }
  # Handrails just inside the water's edge (land on the left), open wherever a gangway starts
  gates <- do.call(rbind, lapply(Filter(function(f) f$type %in% c("gangway", "bridge") && or(f$enabled, TRUE), cfg$fittings),
                                 function(f) if (f$type == "bridge") cbind(place(list(f$from, f$to), f$frame), 85) else cbind(place(list(f$from), f$frame), 50)))
  for (r in cfg$railings) {
    xy <- offset_line(place(r$points, r$frame), -5)
    for (i in seq_len(nrow(xy) - 1)) {
      d <- xy[i + 1, ] - xy[i, ]; len <- sqrt(sum(d^2)); d <- d / len
      along <- wide <- numeric()
      if (!is.null(gates)) { # a bridge may land on a corner, so it opens the rails on both sides of it
        g <- sweep(gates[, 1:2, drop = FALSE], 2, xy[i, ]); a <- as.vector(g %*% d); off <- abs(as.vector(g %*% c(-d[2], d[1])))
        slack <- ifelse(gates[, 3] > 50, gates[, 3], 0)
        near <- which(off < 40 & a > -slack & a < len + slack); near <- near[order(a[near])]
        along <- a[near]; wide <- gates[near, 3]
      }
      k <- kit("railing", xy[i, ], level, atan2(d[2], d[1]) * 180 / pi, m, root = root)
      coast_railing(k, c(0, along + wide), c(along - wide, len))
      take(k$done())
    }
  }
  for (r in cfg$house_rows) {
    ends <- place(list(r$from, r$to))
    d <- (ends[2, ] - ends[1, ]) / sqrt(sum((ends[2, ] - ends[1, ])^2))
    pitch <- sqrt(sum((ends[2, ] - ends[1, ])^2)) / r$count
    set.seed(or(r$seed, 1), kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
    for (i in seq_len(r$count)) {
      k <- kit("house", ends[1, ] + d * pitch * (i - 0.5), level, atan2(d[2], d[1]) * 180 / pi, m, root = root)
      style <- if (isTRUE(r$tiled)) sample(c(1, 3), 1) else sample(3, 1); walls <- sample(unlist(cfg$house_walls), 2)
      if (i %in% unlist(r$skip)) next # an open lane
      draw_house(k, r$width, r$depth, style, m[[walls[1]]], m[[walls[2]]])
      if (isTRUE(r$tiled)) k$pyramid(-r$width / 2 - 14, -46, r$width / 2 + 14, r$depth + 10, 238, 318) # hipped red roof
      for (l in r$ladders) if (l[[1]] == i) { # [house, distance back from the front]: up the wall on the "from" side
        x <- -r$width / 2; y <- l[[2]]
        k$ladder(x - 6, y - 14, x, y + 14, 0, 120) # must stick out past its rails, or nobody can touch it
        for (z in seq(10, 106, 12)) k$box(x - 3, y - 14, x, y + 14, z, z + 3, m$frame) # pale metal, to stand out on a timber wall
        for (s in c(-17, 14)) k$box(x - 4, y + s, x, y + s + 3, 0, 116, m$frame)
        k$goal("roof by its ladder", x + 50, y, 116)
      }
      gap <- pitch - r$width
      # Side fences close the gaps, except beside lanes and where "open" says so
      if (i < r$count && !(i + 1) %in% unlist(r$skip) && !i %in% unlist(r$open)) {
        k$box(r$width / 2, 40, r$width / 2 + gap, 46, 0, or(r$fence, 76), m$timber)
      }
      take(k$done())
    }
  }
  for (f in Filter(function(f) or(f$enabled, TRUE), cfg$fittings)) {
    f$name <- or(f$name, f$type)
    afloat <- f$type %in% c("jetty", "boat")
    if (!is.null(f$from)) {
      ends <- place(list(f$from, f$to), f$frame)
      f$length <- sqrt(sum((ends[2, ] - ends[1, ])^2))
      at <- ends[1, ]
      angle <- atan2(ends[2, 2] - ends[1, 2], ends[2, 1] - ends[1, 1]) * 180 / pi
    } else {
      at <- place(unlist(f$at)[1:2], f$frame)[1, ]
      angle <- turn(f)
    }
    # up = stands this far above the ground, on a raised terrace. [[ ]] because f$up would also match "upper"
    k <- kit(f$name, at, (if (afloat) water else if (!ocean && is.null(f$from) && !f$type %in% c("liner", "sea_ladder", "platform")) cfg$ground(at) else level) + or(f[["up"]], 0), angle, m, hang = afloat || f$type %in% c("gangway", "ramp", "columns", "plant", "liner", "sea_ladder", "platform") || ocean, root = root)
    f$drop <- level - water
    f$z <- 400
    draw_coast(k, f)
    take(k$done())
  }

  if (identical(cfg$fence$style, "wall")) { # the edge of the map is a high wall
    xy <- place(cfg$fence$points)
    for (i in seq_len(nrow(xy) - 1)) {
      d <- xy[i + 1, ] - xy[i, ]
      k <- kit("edge wall", xy[i, ], level, atan2(d[2], d[1]) * 180 / pi, m, root = root)
      estate_wall_line(k, list(length = sqrt(sum(d^2)), height = or(cfg$fence$height, 130), bars = cfg$fence$bars))
      take(k$done())
    }
  }

  # Heights above the local ground, for the walking checks. Decks over water are walkable
  over <- c("jetty", "gangway", "bridge")
  parts <- lapply(parts, function(b) {
    base <- if (b$kind == "shore" || b$name %in% c(over, "boat")) level else cfg$ground(matrix(colMeans(b$xy), 1))
    c(b, list(low = b$z0 - base, high = b$z1 - base))
  })
  decks <- sf::st_union(sf::st_sfc(lapply(Filter(function(b) isTRUE(b$deck), parts), function(b) poly(b$xy))))
  wet <- function(xy) if (sea) !inside(xy, decks) & cfg$ground(xy) < cfg$dry else FALSE
  net <- if (is.null(cfg$fence)) whole else sf::st_sfc(poly(unique(place(cfg$fence$points))))
  cfg$walkable <- function(xy) !wet(xy) & inside(xy, net)
  cfg$blocks <- parts
  cfg$goals <- goals
  cfg$decals <- decals
  cfg$lights <- lights
  cfg$whole_climb <- TRUE

  own <- lapply(Filter(function(p) or(p$enabled, TRUE), cfg$props), function(p) {
    at <- place(unlist(p$at)[1:2], p$frame)
    base <- if (identical(p$on, "water")) water else if (is.numeric(p$on)) p$on else if (ocean) level else cfg$ground(at)
    list(model = p$model, at = c(round(at[1, ], 1), base + or(p$z, 0)), angle = turn(p) %% 360, radius = p$radius, solid = or(p$solid, 6))
  })
  lines <- unlist(lapply(seq_along(cfg$tree_lines), function(i) {
    t <- cfg$tree_lines[[i]]
    ends <- place(list(t$from, t$to), t$frame)
    n <- max(2, round(sqrt(sum((ends[2, ] - ends[1, ])^2)) / t$every) + 1)
    lapply(seq_len(n), function(j) {
      p <- ends[1, ] + (ends[2, ] - ends[1, ]) * (j - 1) / (n - 1)
      list(model = t$model, at = c(round(p, 1), cfg$ground(matrix(p, 1)) + or(t$z, 0)), angle = (i * 71 + j * 137) %% 360,
           radius = t$radius, solid = 6, scattered = TRUE)
    })
  }), recursive = FALSE)
  fence <- if (is.null(cfg$fence) || identical(cfg$fence$style, "wall")) NULL else edge_net(place(cfg$fence$points), cfg, water)
  cfg$props <- c(own, lines, fence, props)

  square <- function(z) { p <- place(unlist(z$at), z$frame)[1, ]; s <- unlist(z$size) / 2; c(p - s, p + s) }
  cfg$bomb_sites <- lapply(cfg$bomb_sites, function(s) {
    xy <- rotate_xy(rect_xy(square(s)), turn(s))
    cfg$goals[[length(cfg$goals) + 1]] <<- list(name = paste("bomb site", s$name), xy = if (is.null(s$stand)) colMeans(xy) else place(unlist(s$stand))[1, ], z = level + or(s$floor, 0))
    list(name = s$name, rect = c(apply(xy, 2, min), apply(xy, 2, max)), parts = list(xy), z0 = level + or(s$floor, 0), z1 = level + or(s$floor, 0) + 110)
  })
  cfg$buy_zones <- lapply(cfg$spawns, square)
  cfg$zone_floor <- lapply(Filter(function(s) !is.null(s$floor), cfg$spawns), function(s) level + s$floor)
  cfg$zone_tall <- lapply(Filter(function(s) !is.null(s$tall), cfg$spawns), `[[`, "tall") # how high the buy zone reaches, on decks close together
  cfg$spawn_points <- do.call(rbind, lapply(names(cfg$spawns), function(team) {
    s <- cfg$spawns[[team]]
    do.call(rbind, lapply(or(s$groups, list(s$at)), function(centre) {
    at <- place(unlist(centre))[1, ]
    g <- expand.grid(x = seq_len(s$cols), y = seq_len(s$rows))
    d <- data.frame(team = team, x = at[1] + (g$x - (s$cols + 1) / 2) * s$spacing, y = at[2] + (g$y - (s$rows + 1) / 2) * s$spacing,
                    facing = s$facing)
    d$z <- if (is.null(s$floor)) round(cfg$ground(cbind(d$x, d$y)) + 14) else level + s$floor + 14 # floor = a deck this far above the land
    d
    }))
  }))
  # People to rescue: at = [x, y] or [x, y, height of the floor above the ground]
  cfg$hostages <- lapply(cfg$hostages, function(h) {
    h$at <- lapply(h$at, function(p) { p <- unlist(p); c(place(p[1:2])[1, ], level + if (length(p) > 2) p[3] else 0) })
    for (i in seq_along(h$at)) cfg$goals[[length(cfg$goals) + 1]] <<- list(name = paste("hostage", h$name, i), xy = h$at[[i]][1:2], z = h$at[[i]][3])
    h
  })
  if (!is.null(cfg$rescue)) { cfg$rescue$rect <- square(cfg$rescue); if (!is.null(cfg$rescue$floor)) cfg$rescue$z <- level + cfg$rescue$floor }
  if (sea) cfg$water_brush <- list(rect = c(-hx, -hy, hx, hy), top = water, material = cfg$water$material,
                                   hole = if (!is.null(cfg$water$dry)) { d <- unlist(cfg$water$dry); c(d[1:2] - middle, d[3:4] - middle) }) # rooms below the waterline
  cfg
}

# The way round a strip of land (a breakwater) with the land on the left: out along
# its right side, round the end, and back
around <- function(xy, width) {
  rbind(offset_line(xy, width / 2), offset_line(xy, -width / 2)[nrow(xy):1, ])
}

# A line moved sideways to its right, with mitred corners
offset_line <- function(xy, by) {
  n <- nrow(xy)
  d <- diff(xy)
  d <- d / sqrt(rowSums(d^2))
  right <- cbind(d[, 2], -d[, 1])
  t(vapply(seq_len(n), function(i) {
    a <- right[max(1, i - 1), ]
    b <- right[min(n - 1, i), ]
    mid <- (a + b) / sqrt(sum((a + b)^2))
    xy[i, ] + mid * by / max(0.45, sum(mid * a))
  }, c(0, 0)))
}

# Edge of the land. rocks = a bank you can climb, quay = a wall, ridge = rocks down
# both sides of a line (a groyne), shelf = the hidden end of a beach
shore <- function(xy, s, level, water, m) {
  out <- list()
  props <- list()
  put <- function(xy, tops, side, top = side) {
    xy <- round(xy)
    if (sum(xy[, 1] * xy[c(2:4, 1), 2] - xy[c(2:4, 1), 1] * xy[, 2]) < 0) { xy <- xy[c(2, 1, 4, 3), ]; tops <- tops[c(2, 1, 4, 3)] }
    if (any(turns(xy) <= 0)) stop("A shore folds over itself near ", paste(round(colMeans(xy)), collapse = ", "))
    out[[length(out) + 1]] <<- list(kind = "shore", name = s$style, shape = "slope", xy = xy, tops = tops, bottoms = rep(0, 4),
                                    z0 = 0, z1 = max(tops), side = side, top = top)
  }
  bank <- function(inner, outer, high) for (i in seq_len(nrow(xy) - 1)) {
    put(rbind(inner[i, ], outer[i, ], outer[i + 1, ], inner[i + 1, ]), c(high, foot, foot, high), m$rocks)
  }
  foot <- water - 60 # below this the bottom drops away, too deep for bots to walk along
  run <- (level - foot) * 1.25 # just gentle enough to climb
  if (s$style == "quay") {
    outer <- offset_line(xy, 12)
    for (i in seq_len(nrow(xy) - 1)) put(rbind(xy[i, ], outer[i, ], outer[i + 1, ], xy[i + 1, ]), rep(level, 4), m$quay, m$kerb)
  } else if (s$style == "rocks") {
    bank(xy, offset_line(xy, run), level)
  } else if (s$style == "ridge") {
    crest <- level + 24
    a <- offset_line(xy, 40); b <- offset_line(xy, -40)
    for (i in seq_len(nrow(xy) - 1)) put(rbind(a[i, ], a[i + 1, ], b[i + 1, ], b[i, ]), rep(crest, 4), m$rocks)
    bank(a, offset_line(xy, run), crest); bank(b, offset_line(xy, -run), crest)
    d <- xy[nrow(xy), ] - xy[nrow(xy) - 1, ]
    d <- d / sqrt(sum(d^2)) * 150
    n <- nrow(xy)
    put(rbind(a[n, ], a[n, ] + d, b[n, ] + d, b[n, ]), c(crest, foot, foot, crest), m$rocks)
  } else if (s$style == "shelf") { # under water, where a beach ends
    outer <- offset_line(xy, 12)
    for (i in seq_len(nrow(xy) - 1)) put(rbind(xy[i, ], outer[i, ], outer[i + 1, ], xy[i + 1, ]), rep(foot, 4), m$ground)
  } else stop("Unknown shore: ", s$style)
  if (s$style %in% c("rocks", "ridge")) { # boulders part-way down, out of the way of walkers
    set.seed(if (is.null(s$seed)) 1 else s$seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
    line <- offset_line(xy, 85)
    models <- c("models/props_wasteland/rockgranite02a.mdl", "models/props_wasteland/rockgranite02c.mdl", "models/props_wasteland/rockgranite01a.mdl")
    for (i in seq_len(nrow(line) - 1)) {
      len <- sqrt(sum((line[i + 1, ] - line[i, ])^2))
      for (f in seq(100, max(100, len - 60), by = 210) / len) {
        p <- line[i, ] + (line[i + 1, ] - line[i, ]) * min(1, f + runif(1, -30, 30) / len)
        props[[length(props) + 1]] <- list(model = sample(models, 1), at = c(round(p, 1), level - 66 + runif(1, -4, 10)),
                                           angle = sample(0:359, 1), radius = 48, solid = 6, scattered = TRUE, fitting = TRUE, fade = 5200)
      }
    }
  }
  list(parts = out, props = props)
}

# The edge of the playable area: a wire fence on land, a shark net out at sea
edge_net <- function(xy, cfg, water) {
  out <- list()
  for (i in seq_len(nrow(xy) - 1)) {
    d <- xy[i + 1, ] - xy[i, ]
    len <- sqrt(sum(d^2))
    n <- ceiling(len / 256)
    for (j in seq_len(n)) {
      p <- xy[i, ] + d * (j - 0.5) / n
      z <- cfg$ground(rbind(p, p + d / n * 0.5, p - d / n * 0.5))
      for (base in unique(c(if (any(z > 0)) max(z), if (any(z == 0)) water - 26 - 104 * seq(0, if (is.null(cfg$fence$below)) 0 else cfg$fence$below)))) { # below = further rows, for deep water
        out[[length(out) + 1]] <- list(model = cfg$fence$model, at = c(round(p, 1), base + 54),
          angle = (atan2(d[2], d[1]) * 180 / pi - 90) %% 360, radius = 130, solid = 6, fence = TRUE)
      }
    }
  }
  out
}
