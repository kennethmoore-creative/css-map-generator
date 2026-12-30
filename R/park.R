# Turn a real-place config (config/wyndham_park.yaml) into the same structure
# read_layout() returns. Positions in the config are "park metres"; sizes of
# things people touch are Source units, so shrinking the park never shrinks them.

read_park <- function(cfg) {
  g <- cfg$geo
  or <- function(x, default) if (is.null(x)) default else x
  check_keys(cfg$obstacles, c("name", "type", "at", "size", "height", "angle", "ramp", "radius", "sides", "material", "enabled"))
  check_keys(cfg$props, c("model", "at", "z", "angle", "radius", "solid", "enabled"))
  check_keys(list(cfg$fence), c("enabled", "model", "length", "z", "extensions"))
  check_keys(cfg$playground, c("name", "type", "at", "angle", "enabled"))
  check_keys(cfg$park_buildings, c("name", "type", "at", "angle", "enabled"))
  check_keys(cfg$play_pads, c("at", "radius", "sides", "angle", "blend", "paint", "level_at"))
  check_keys(cfg$bomb_sites, c("name", "at", "size"))
  check_keys(cfg$signs, c("texture", "at", "z"))
  check_keys(cfg$fence$extensions, c("model", "length", "line"))
  check_keys(cfg$hostages, c("name", "at", "facing"))
  check_keys(list(cfg$rescue), c("at", "size"))
  fetch_osm(g$center, g$radius_m, g$raw)
  build_layers(g$raw, g$layers, g$crs)

  fetch_heights(g$center, g$radius_m, g$raw_heights)

  k <- 39.37 * g$scale
  mid <- c(g$crop[1] + g$crop[3], g$crop[2] + g$crop[4]) / 2
  pos <- function(at) round((unlist(at)[1:2] - mid) * k) # YAML makes mixed numbers a list
  cfg$width <- 32 * round((g$crop[3] - g$crop[1]) * k / 32)
  cfg$depth <- 32 * round((g$crop[4] - g$crop[2]) * k / 32)
  m <- cfg$materials

  # Height of the ground, in units, at any map position (matrix of x, y).
  # Hills keep their real height, so slopes are a little steeper than in life.
  survey <- height_lookup(g$raw_heights, g$center, g$crs, g$turn,
                          unlist(g$crop) + c(-1, -1, 1, 1) * (cfg$margin + 32) / k)
  cfg$ground <- function(xy) {
    xy <- matrix(xy, ncol = 2)
    h <- survey(cbind(xy[, 1] / k + mid[1], xy[, 2] / k + mid[2]))
    round(4 + pmax(0, h - g$lowest_m) * 39.37, 2) # whole units would make slivers steep
  }

  # Play areas are levelled into terraces, blending back into the hillside
  natural <- cfg$ground
  pads_at <- lapply(cfg$play_pads, function(p) list(xy = pos(p$at), r = p$radius + 10, z = natural(pos(or(p$level_at, p$at))),
                                                     blend = or(p$blend, cfg$terrace_blend)))
  cfg$ground <- function(xy) {
    xy <- matrix(xy, ncol = 2)
    w <- vapply(pads_at, function(p) {
      t <- pmin(1, pmax(0, (p$r + p$blend - sqrt((xy[, 1] - p$xy[1])^2 + (xy[, 2] - p$xy[2])^2)) / p$blend))
      t * t * (3 - 2 * t)
    }, numeric(nrow(xy)))
    w <- matrix(w, nrow = nrow(xy))
    own <- w # each pad's say shrinks where another pad is dominant
    for (i in seq_len(ncol(w))) for (j in seq_len(ncol(w))) if (i != j) own[, i] <- own[, i] * (1 - w[, j])
    total <- rowSums(own)
    level <- as.vector(own %*% vapply(pads_at, `[[`, 0, "z")) / ifelse(total > 0, total, 1)
    most <- apply(w, 1, max)
    round(natural(xy) * (1 - most) + level * most, 2)
  }

  box <- function(r) sf::st_polygon(list(rbind(rect_xy(r), r[1:2])))
  everything <- sf::st_sfc(box(c(-1, -1, 1, 1) * (c(cfg$width, cfg$depth) / 2 + cfg$margin)))
  layer <- function(name) {
    x <- sf::st_read(g$layers, name, quiet = TRUE)
    x <- x[!x$osm_id %in% as.character(unlist(g$exclude)), ]
    shape <- (to_park(sf::st_geometry(x), g$center, g$crs, g$turn) - mid) * k
    list(shape = shape, surface = x$surface)
  }
  clip <- function(x, area = everything) sf::st_intersection(sf::st_make_valid(sf::st_union(x)), area)

  polygon <- function(p) {
    xy <- t(vapply(p, pos, c(0, 0)))
    sf::st_polygon(list(rbind(xy, xy[1, ])))
  }
  polygons <- function(x) sf::st_sfc(lapply(x, polygon))

  # Ground coverings, lowest first
  paths <- layer("path")
  gravel <- paths$surface %in% c("fine_gravel", "earth", "gravel")
  strip <- function(x, w) sf::st_buffer(x, w / 2, nQuadSegs = 2, joinStyle = "ROUND")
  path_area <- clip(strip(paths$shape[!gravel], cfg$path_width))
  trails <- lapply(c(cfg$thicket$trails, cfg$extra_tracks), function(p) sf::st_linestring(t(vapply(p, pos, c(0, 0)))))
  track_area <- clip(strip(c(sf::st_union(paths$shape[gravel]), sf::st_sfc(trails)), cfg$track_width))
  # Real paths Ken wants gone, and new playgrounds, which also swallow old gravel tracks
  play_areas <- if (length(cfg$extra_playgrounds)) polygons(cfg$extra_playgrounds)
  if (length(cfg$remove_paths)) {
    gone <- sf::st_union(polygons(cfg$remove_paths))
    path_area <- sf::st_difference(path_area, gone)
    old_tracks <- clip(strip(paths$shape[gravel], cfg$track_width))
    new_tracks <- clip(strip(sf::st_sfc(trails), cfg$track_width))
    track_area <- sf::st_union(sf::st_difference(old_tracks, gone), new_tracks)
  }
  lawn <- clip(c(sf::st_union(layer("grass")$shape), polygons(cfg$extra_lawn))) # extra = missing from the map data
  playground <- clip(c(sf::st_union(layer("playground")$shape), play_areas))
  painted <- Filter(function(p) or(p$paint, TRUE), cfg$play_pads)
  pads <- clip(sf::st_sfc(lapply(painted, function(p) {
    xy <- ngon_xy(pos(p$at), p$radius, p$sides, or(p$angle, 0))
    sf::st_polygon(list(rbind(xy, xy[1, ])))
  })))
  cfg$blocks <- unlist(lapply(Filter(function(o) or(o$enabled, TRUE), cfg$obstacles), function(o) {
    settle(obstacle_blocks(o, pos(o$at), m), cfg$ground, pos(o$at))
  }), recursive = FALSE)
  if (isTRUE(cfg$bridge$enabled)) {
    cfg$blocks <- c(cfg$blocks, bridge_blocks(cfg$bridge, pos, cfg$ground, m))
  }
  play <- build_playground(c(cfg$playground, cfg$park_buildings), pos, cfg$ground, m)
  cfg$blocks <- c(cfg$blocks, play$parts)
  cfg$goals <- play$goals
  cfg$goals <- c(cfg$goals, lapply(cfg$check_spots, function(s) {
    list(name = s$name, xy = pos(s$at), z = cfg$ground(pos(s$at)))
  }))
  if (isTRUE(cfg$bridge$enabled) && !is.null(cfg$bridge$hole)) { # only the ladder leads here from below
    b <- cfg$bridge
    cfg$goals <- c(cfg$goals, list(list(name = "bridge end, up the ladder", z = cfg$ground(pos(b$level_with)),
                                        xy = pos(b$hole$at) - c(b$hole$size / 2 + 24, 0))))
  }
  cfg$decals <- c(play$decals, lapply(cfg$signs, function(s) {
    list(texture = s$texture, at = c(pos(s$at), cfg$ground(pos(s$at)) + s$z))
  }))
  cfg$lights <- play$lights
  # Heights above the local ground, for the route check
  above_ground <- function(blocks) lapply(blocks, function(b) {
    g0 <- cfg$ground(colMeans(b$xy))
    c(b, low = b$z0 - g0, high = b$z1 - g0)
  })
  cfg$blocks <- above_ground(cfg$blocks)

  rect_at <- function(z) { p <- pos(z$at); s <- z$size / 2; c(p - s, p + s) }
  cfg$bomb_sites <- lapply(cfg$bomb_sites, function(s) list(name = s$name, rect = rect_at(s)))
  painted_sites <- lapply(cfg$bomb_sites, `[[`, "rect")
  cfg$bomb_sites <- c(cfg$bomb_sites, play$sites) # raised sites come with their structure
  if (!is.null(cfg$rescue)) cfg$rescue$rect <- rect_at(cfg$rescue)
  cfg$hostages <- lapply(cfg$hostages, function(h) {
    list(name = h$name, facing = h$facing, at = lapply(h$at, function(p) c(pos(p), cfg$ground(pos(p)))))
  })
  # A player must be able to walk right up to every hostage
  cfg$goals <- c(cfg$goals, unlist(lapply(cfg$hostages, function(h) lapply(h$at, function(p) {
    list(name = paste("hostage,", h$name), xy = p[1:2], z = p[3])
  })), recursive = FALSE))
  zones <- c(lapply(cfg$bomb_sites, `[[`, "rect"), if (!is.null(cfg$rescue)) list(cfg$rescue$rect))
  shapes <- function(rects) sf::st_sfc(lapply(rects, box))
  # One jigsaw of ground, shaped by the survey. Stacked layers would leave dark lines at edges.
  simple <- function(x) sf::st_simplify(x, dTolerance = 4)
  tiles <- jigsaw(list(lawn = simple(lawn), mulch = playground, track = simple(track_area),
                       path = simple(path_area), play = pads,
                       site = shapes(c(painted_sites, if (!is.null(cfg$rescue)) list(cfg$rescue$rect)))), everything, "ground",
                  fine = list(clip(layer("playground")$shape), play_areas), fine_grid = c(128, 208))
  cfg$surfaces <- lapply(names(tiles), function(n) {
    list(pieces = tiles[[n]], material = m[[n]], kind = n)
  })
  # From here on, things stand on the ground as built, not as surveyed
  cfg$surface <- built_ground(unlist(tiles, recursive = FALSE, use.names = FALSE), cfg$ground)
  for (s in cfg$steps) cfg$blocks <- c(cfg$blocks, above_ground(stair_blocks(s, pos, cfg$surface, m)))
  for (r in cfg$rails) cfg$blocks <- c(cfg$blocks, above_ground(rail_blocks(r, pos, cfg$surface, m)))
  for (i in seq_along(cfg$hostages)) for (j in seq_along(cfg$hostages[[i]]$at)) {
    p <- cfg$hostages[[i]]$at[[j]]
    cfg$hostages[[i]]$at[[j]][3] <- max(p[3], cfg$surface(p[1:2]))
  }
  cfg$buy_zones <- lapply(cfg$spawns, rect_at)
  cfg$spawn_points <- do.call(rbind, lapply(names(cfg$spawns), function(team) {
    s <- cfg$spawns[[team]]
    grid <- expand.grid(x = seq_len(s$cols), y = seq_len(s$rows))
    # "groups" splits the team between several places inside its buy zone
    do.call(rbind, lapply(or(s$groups, list(s$at)), function(g) {
      p <- pos(g)
      data.frame(team = team, x = p[1] + (grid$x - (s$cols + 1) / 2) * s$spacing,
                 y = p[2] + (grid$y - (s$rows + 1) / 2) * s$spacing, facing = s$facing)
    }))
  }))
  # Stand on the highest ground under the player's feet, not half inside a slope
  corners <- list(c(-16, -16), c(16, -16), c(16, 16), c(-16, 16))
  cfg$spawn_points$z <- 4 + do.call(pmax, lapply(corners, function(d) {
    at <- cbind(cfg$spawn_points$x + d[1], cfg$spawn_points$y + d[2])
    pmax(cfg$ground(at), cfg$surface(at))
  }))

  props <- lapply(Filter(function(p) or(p$enabled, TRUE), cfg$props), function(p) {
    list(model = p$model, at = c(pos(p$at), or(p$z, 0)), angle = or(p$angle, 0),
         radius = p$radius, solid = or(p$solid, 6))
  })
  gums <- cfg$gum_trees
  props <- c(props, lapply(gums$at, function(p) {
    list(model = gums$model, at = c(pos(p), 0), angle = (round(unlist(p)[1] * 37 + unlist(p)[2] * 53)) %% 360,
         radius = gums$radius, solid = 6, gum = TRUE)
  }))
  # Fittings are placed at an exact height; the ground is added to every prop below
  props <- c(props, lapply(play$props, function(p) {
    p$at[3] <- p$at[3] - cfg$surface(p$at[1:2])
    p
  }))
  if (isTRUE(cfg$fence$enabled)) {
    props <- c(props, fence_props(clip(layer("fence")$shape), cfg$fence))
    for (e in cfg$fence$extensions) {
      line <- sf::st_sfc(sf::st_linestring(t(vapply(e$line, function(p) (unlist(p) - mid) * k, c(0, 0)))))
      props <- c(props, fence_props(line, utils::modifyList(cfg$fence, e)))
    }
  }

  # Trees grow in the real woods and tree rows, but never where they would
  # block a route.
  t <- cfg$trees
  solids <- sf::st_sfc(lapply(cfg$blocks, function(b) sf::st_polygon(list(rbind(b$xy, b$xy[1, ])))))
  placed <- sf::st_sfc(lapply(props, function(p) sf::st_point(p$at[1:2])))
  people <- unlist(lapply(cfg$hostages, `[[`, "at"), recursive = FALSE)
  people <- sf::st_sfc(lapply(people, function(p) sf::st_point(p[1:2])))
  routes <- sf::st_union(c(
    sf::st_buffer(people, 90),
    sf::st_buffer(sf::st_geometry(c(path_area, track_area)), t$path_gap),
    sf::st_buffer(shapes(c(cfg$buy_zones, zones)), t$zone_gap),
    sf::st_buffer(solids, t$zone_gap), sf::st_buffer(placed, t$path_gap)))
  keep_clear <- sf::st_union(c(routes, lawn, playground))
  rows <- sf::st_buffer(layer("tree_row")$shape, t$row_width / 2)
  woods <- clip(c(sf::st_union(layer("woods")$shape), sf::st_union(rows), polygons(cfg$extra_woods)))

  # The thicket: too dense to push through, apart from its trails and clearings
  th <- cfg$thicket
  clearings <- sf::st_sfc(lapply(th$clearings, function(p) sf::st_buffer(sf::st_point(pos(p$at)), p$radius)))
  dense <- sf::st_difference(clip(sf::st_sfc(polygon(th$area))), sf::st_union(c(routes, clearings)))
  cover <- grow_thicket(dense, th, m$leaves)
  # Hedges fill exactly the area drawn, even under the bridge, apart from paths
  walkways <- sf::st_buffer(sf::st_union(sf::st_geometry(c(path_area, track_area))), 8)
  for (h in cfg$hedges) {
    check_keys(list(h), c("area", "also_at", "seed", "spacing", "radius", "height", "max_top"))
    h$also_at <- lapply(h$also_at, pos)
    more <- grow_thicket(sf::st_difference(sf::st_sfc(polygon(h$area)), walkways), utils::modifyList(th, h), m$leaves,
                         cfg$ground)
    for (s in play$sites) more <- trim_under(more, s, cfg$ground)
    cover <- list(cores = c(cover$cores, more$cores), props = c(cover$props, more$props))
  }
  cfg$blocks <- c(cfg$blocks, lapply(cover$cores, function(b) {
    b$low <- 0
    b$high <- b$z1
    b$z1 <- b$z1 + cfg$ground(colMeans(b$xy))
    b
  }))
  inside <- sf::st_difference(sf::st_buffer(sf::st_difference(woods, sf::st_union(c(keep_clear, dense))), -10),
                              sf::st_union(clearings))
  trees <- c(scatter(inside, t$inside, t$spacing, t$seed, t$models),
             scatter(dense, th$trees, th$tree_spacing, t$seed + 1, t$models),
             scatter(inside, t$bushes, 90, t$seed + 2, t$bush_models), cover$props)
  props <- c(props, trees)
  centre <- t(vapply(props, function(p) p$at[1:2], c(0, 0)))
  base <- cfg$surface(centre)
  # On a slope, sink trunks to the lowest ground under them so no gap shows
  spread <- vapply(props, function(p) {
    if (isTRUE(p$scattered) || isTRUE(p$gum)) min(p$radius, 22) else 0
  }, 0)
  for (a in seq(0, 7) * pi / 4) base <- pmin(base, cfg$surface(cbind(centre[, 1] + spread * cos(a), centre[, 2] + spread * sin(a))))
  cfg$props <- lapply(seq_along(props), function(i) {
    p <- props[[i]]
    p$at[3] <- round(p$at[3] + base[i], 2)
    p
  })
  cfg$blocks <- c(cfg$blocks, edge_fence(cfg, m))
  cfg
}

# Fill an area with overlapping leafy mounds: a solid core you can see, wrapped
# in bushes. Bushes hidden inside a neighbouring mound are left out.
grow_thicket <- function(area, th, leaves, ground = NULL) {
  set.seed(th$seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  bb <- sf::st_bbox(area)
  s <- th$spacing
  at <- expand.grid(x = seq(bb[["xmin"]], bb[["xmax"]], by = s), y = seq(bb[["ymin"]], bb[["ymax"]], by = s * 0.87))
  at$x <- at$x + ifelse(round((at$y - bb[["ymin"]]) / (s * 0.87)) %% 2 == 1, s / 2, 0)
  at <- round(cbind(at$x + runif(nrow(at), -14, 14), at$y + runif(nrow(at), -14, 14)))
  room <- sf::st_buffer(area, -th$radius * 0.6)
  hit <- lengths(sf::st_intersects(sf::st_as_sf(as.data.frame(at), coords = 1:2), room)) > 0
  at <- rbind(at[hit, , drop = FALSE], if (length(th$also_at)) do.call(rbind, th$also_at)) # also_at: exact spots, to close gaps at edges
  r <- round(runif(nrow(at), 0.92, 1.08) * th$radius)
  h <- round(runif(nrow(at), 0.85, 1.2) * th$height)
  if (!is.null(th$max_top)) { # stay under a bridge; uneven, as level tops that overlap would flicker
    h <- floor(pmin(h, th$max_top - ground(at) - 1.5 * (seq_along(h) %% 9)))
  }
  turn <- runif(nrow(at), 0, 50)
  cores <- lapply(seq_len(nrow(at)), function(i) {
    list(kind = "thicket", name = "thicket", xy = ngon_xy(at[i, ], r[i], 7, turn[i]), z0 = 0, z1 = h[i],
         side = leaves, top = leaves)
  })
  props <- list()
  bush <- function(x, y, z) {
    props[[length(props) + 1]] <<- list(model = th$model, at = c(round(x), round(y), round(z)), angle = sample(0:359, 1),
                                        radius = 70, solid = 0, scattered = TRUE, fade = th$fade)
  }
  for (i in seq_len(nrow(at))) {
    others <- at[-i, , drop = FALSE]
    rings <- list(c(n = 5, reach = 0.92, z = 2), c(n = 4, reach = 0.85, z = 42))
    if (h[i] > 125) { # tall hedge: leafy to the top
      rings <- list(c(n = 6, reach = 0.92, z = 2), c(n = 6, reach = 0.88, z = 40),
                    c(n = 6, reach = 0.88, z = 78), c(n = 6, reach = 0.84, z = h[[i]] - 44))
    }
    for (ring in rings) {
      for (a in 2 * pi * seq_len(ring[["n"]]) / ring[["n"]] + turn[i] + ring[["z"]]) {
        p <- at[i, ] + r[i] * ring[["reach"]] * c(cos(a), sin(a))
        if (nrow(others) && min(sqrt((others[, 1] - p[1])^2 + (others[, 2] - p[2])^2)) < th$radius * 0.9) next
        bush(p[1], p[2], ring[["z"]])
      }
    }
    if (is.null(th$max_top)) bush(at[i, 1], at[i, 2], h[i] - 10)
  }
  list(cores = cores, props = props)
}

# Where a raised site sits on a hedge, take out the mounds and bushes it replaces
# and keep its neighbours below its floor.
trim_under <- function(hedge, site, ground) {
  shape <- sf::st_union(sf::st_sfc(lapply(site$parts, function(p) sf::st_polygon(list(rbind(p, p[1, ]))))))
  gap <- function(xy) as.numeric(sf::st_distance(sf::st_point(xy), shape))
  cores <- Filter(function(b) gap(colMeans(b$xy)) > 0, hedge$cores)
  list(
    cores = lapply(seq_along(cores), function(i) {
      b <- cores[[i]]
      touching <- lengths(sf::st_intersects(shape, sf::st_polygon(list(rbind(b$xy, b$xy[1, ]))))) > 0
      if (touching) b$z1 <- min(b$z1, round(site$z0 - 4 - 2 * i - ground(colMeans(b$xy)), 2)) # uneven, so tops never flicker
      b
    }),
    props = Filter(function(p) {
      d <- gap(p$at[1:2])
      d > 75 || (d > 0 && p$at[3] + 56 + ground(p$at[1:2]) < site$z0)
    }, hedge$props)
  )
}

# Move an obstacle from flat ground onto the hillside. Solids run down through
# the ground so no gap shows on the low side.
settle <- function(blocks, ground, center) {
  g0 <- ground(center)
  unlist(lapply(blocks, function(b) {
    if (b$kind != "ramp") {
      if (b$z0 > 0) b$z0 <- b$z0 + g0
      b$z1 <- b$z1 + g0
      return(list(b))
    }
    # A ramp starts flush with the ground at its low edge
    low <- ground(colMeans(b$xy[1:2, ]))
    attached <- isTRUE(b$attached)
    b$z1 <- if (attached) g0 + b$z1 else low + b$z1
    b$z0 <- low
    base <- b
    base$kind <- "obstacle"
    base$z0 <- 0
    base$z1 <- low
    list(base, b)
  }), recursive = FALSE)
}

# A strip of solid between two points; width is across the strip.
beam <- function(a, b, width, z0, z1, side, top = side, kind = "bridge", name = "bridge") {
  d <- (b - a) / sqrt(sum((b - a)^2))
  n <- c(-d[2], d[1]) * width / 2
  list(kind = kind, name = name, z0 = z0, z1 = z1, side = side, top = top,
       xy = round(rbind(a - n, b - n, b + n, a + n)))
}

# A level footbridge along a line, with girders, railings, piers and stairs.
bridge_blocks <- function(br, pos, ground, m) {
  line <- t(vapply(br$line, pos, c(0, 0)))
  deck <- ground(pos(br$level_with))
  half <- br$width / 2
  out <- list()
  hole <- br$hole
  add <- function(...) {
    part <- beam(...)
    part$z0 <- if (part$z0 == 0) 0 else part$z0 + lift
    part$z1 <- part$z1 + lift
    out[[length(out) + 1]] <<- part
  }
  stair_top <- pos(br$stairs$from)
  stair_way <- pos(br$stairs$towards) - stair_top
  for (i in seq_len(nrow(line) - 1)) {
    lift <- (i %% 2) / 2 # overlapping decks at one height would flicker
    a <- line[i, ]
    b <- line[i + 1, ]
    len <- sqrt(sum((b - a)^2))
    d <- (b - a) / len
    n <- c(-d[2], d[1])
    solid <- i <= br$solid_spans # the end that sits on an earth bank
    cuts <- seq(0, len, length.out = max(2, ceiling(len / 96) + 1))
    for (q in seq_len(length(cuts) - 1)) {
      # Overlap a little at bends so no wedge-shaped hole opens in the deck
      p <- a + d * (cuts[q] - if (q == 1) 24 else 0)
      r <- a + d * (cuts[q + 1] + if (q == length(cuts) - 1) 24 else 0)
      slab <- function(p, r, width) {
        add(p, r, width, if (solid) 0 else deck - 12, deck, if (solid) m$abutment else m$deck, m$path)
      }
      if (!is.null(hole) && i == nrow(line) - 1) { # leave a square hole in the last span
        h <- sum((pos(hole$at) - a) * d) + c(-1, 1) * hole$size / 2
        t <- c(sum((p - a) * d), sum((r - a) * d))
        t <- sort(unique(c(t, h[h > t[1] & h < t[2]])))
        for (j in seq_len(length(t) - 1)) {
          u <- a + d * t[j]
          v <- a + d * t[j + 1]
          if (mean(t[j + 0:1]) < h[1] || mean(t[j + 0:1]) > h[2]) { slab(u, v, br$width); next }
          strip <- (br$width - hole$size) / 2
          for (s in c(-1, 1)) slab(u + n * s * (half - strip / 2), v + n * s * (half - strip / 2), strip)
        }
      } else slab(p, r, br$width)
      for (s in c(-1, 1)) {
        off <- n * s * (half - 4)
        u <- a + d * cuts[q] + off
        v <- a + d * cuts[q + 1] + off
        if (!solid) add(u, v, 8, deck - 48, deck - 12, m$girder)
        if (sum(off * stair_way) > 0 && sqrt(sum(((u + v) / 2 - stair_top)^2)) < half + 34) next # way onto the stairs
        if (min(deck - ground(rbind(u, v))) < 20) next               # level with the ground
        runs <- list(c(0, sum((v - u) * d)))
        if (!is.null(br$rail_gap)) { # a break in the railing, on the side it was drawn
          to_gap <- pos(br$rail_gap$at) - (u + v) / 2
          if (sqrt(sum(((u + v) / 2 - pos(br$rail_gap$at))^2)) < 200 && abs(sum(to_gap * n)) < half) {
            h <- sum((pos(br$rail_gap$at) - u) * d) + c(-1, 1) * br$rail_gap$width / 2
            runs <- list(c(0, min(runs[[1]][2], h[1])), c(max(0, h[2]), runs[[1]][2]))
          }
        }
        for (e in runs) if (e[2] - e[1] > 6) {
          a1 <- u + d * e[1]
          b1 <- u + d * e[2]
          add(a1 - d * 2, a1 + d * 2, 4, deck, deck + 44, m$rail)
          if (e[2] < sum((v - u) * d) - 1) add(b1 - d * 2, b1 + d * 2, 4, deck, deck + 44, m$rail)
          add(a1, b1, 4, deck + 40, deck + 44, m$rail)
          add(a1, b1, 2, deck + 20, deck + 23, m$rail)
        }
      }
    }
  }
  if (!is.null(br$end_wall)) { # a concrete wall you can see, not an invisible one
    e <- line[nrow(line), ]
    d <- e - line[nrow(line) - 1, ]
    d <- d / sqrt(sum(d^2))
    out[[length(out) + 1]] <- beam(e, e + d * 24, br$width + 48, 0, deck + br$end_wall, m$abutment, name = "end wall")
  }
  if (!is.null(hole)) { # ladder down the far side of the hole, facing back along the bridge
    e <- pos(hole$at) + d * hole$size / 2
    foot <- min(ground(e))
    put <- function(a, b, width, z0, z1, mat, kind = "bridge", name = "bridge ladder") {
      out[[length(out) + 1]] <<- beam(a, b, width, z0, z1, mat, kind = kind, name = name)
    }
    across <- c(-d[2], d[1])
    for (s in c(-1, 1)) put(e + across * s * 17 - d * 4, e + across * s * 17, 4, 0, deck + 40, m$rail)
    for (z in seq(foot + 10, deck - 6, 12)) put(e - d * 3, e - d, 30, z, z + 3, m$rail)
    put(e - d * 8, e - d * 4, 30, foot, deck + 4, "tools/toolsinvisibleladder", kind = "ladder")
  }
  for (p in br$piers) {
    c0 <- pos(p)
    out[[length(out) + 1]] <- list(kind = "bridge", name = "pier", z0 = 0, z1 = deck - 12,
      side = m$abutment, top = m$abutment, xy = ngon_xy(c0, 26, 8, 22.5))
  }
  # Stairs: 8-unit steps, straight down to the ground
  to <- pos(br$stairs$towards)
  d <- (to - stair_top) / sqrt(sum((to - stair_top)^2))
  start <- stair_top + d * (half - 2)
  z <- deck
  step <- 0
  repeat {
    z <- z - 8
    a <- start + d * 12 * step
    b <- a + d * 12
    if (z <= ground((a + b) / 2) || step > 80) break
    out[[length(out) + 1]] <- beam(a, b, br$stairs$width, 0, z, m$abutment, m$path, name = "stairs")
    step <- step + 1
  }
  if (step > 80) stop("The bridge stairs never reach the ground")
  out
}

# Park steps down a slope, following a line on the ground. Each step is 8 high and
# as deep as the slope needs. Sections are mitred where the line bends.
stair_blocks <- function(st, pos, ground, m) {
  line <- t(vapply(st$line, pos, c(0, 0)))
  half <- st$width / 2
  len <- sqrt(rowSums(diff(line)^2))
  along <- c(0, cumsum(len))
  way <- diff(line) / len
  left <- function(d) c(-d[2], d[1])
  section <- function(s) { # both edges of the steps at a distance along the line
    i <- min(findInterval(s, along), nrow(way))
    p <- line[i, ] + way[i, ] * (s - along[i])
    n <- left(way[i, ])
    if (i > 1 && abs(s - along[i]) < 0.01) { # at a bend
      n <- n + left(way[i - 1, ])
      n <- n / sum(n * left(way[i, ]))
    }
    rbind(p - n * half, p + n * half)
  }
  at <- seq(0, max(along), by = 12)
  at <- at[vapply(at, function(s) min(abs(s - along)) >= 12, NA)] # keep clear of bends and ends
  at <- sort(c(at, along))
  edges <- lapply(at, section)
  high <- vapply(edges, function(e) max(ground(rbind(e, colMeans(e)))), 0)
  if (high[1] < high[length(high)]) stop("Draw steps from the top down")
  high <- rev(cummax(rev(high))) # never up again on the way down
  level <- ceiling(pmax(high[-length(high)], high[-1]) / 8) * 8
  first <- which(!duplicated(cbind(level, findInterval(at[-length(at)], along))))
  last <- c(first[-1], length(at))
  lapply(seq_along(first), function(i) {
    a <- edges[[first[i]]]
    b <- edges[[last[i]]]
    list(kind = "bridge", name = st$name, z0 = 0, z1 = level[first[i]], side = m$abutment, top = m$path,
         xy = round(rbind(a[1, ], b[1, ], b[2, ], a[2, ])))
  })
}

# Handrails with posts, following the ground along a line.
rail_blocks <- function(rail, pos, ground, m) {
  line <- t(vapply(rail$line, pos, c(0, 0)))
  pts <- line[1, , drop = FALSE]
  for (i in seq_len(nrow(line) - 1)) {
    n <- ceiling(sqrt(sum((line[i + 1, ] - line[i, ])^2)) / 110)
    for (j in seq_len(n)) pts <- rbind(pts, round(line[i, ] + (line[i + 1, ] - line[i, ]) * j / n))
  }
  z <- ground(pts)
  posts <- lapply(seq_len(nrow(pts)), function(i) {
    list(kind = "bridge", name = rail$name, z0 = 0, z1 = z[i] + 44, side = m$rail, top = m$rail,
         xy = rect_xy(c(pts[i, ] - 3, pts[i, ] + 3)))
  })
  bars <- lapply(seq_len(nrow(pts) - 1), function(i) lapply(c(22, 41), function(h) {
    b <- beam(pts[i, ], pts[i + 1, ], 3, 0, 1, m$rail, name = rail$name)
    d <- (pts[i + 1, ] - pts[i, ]) / sqrt(sum((pts[i + 1, ] - pts[i, ])^2))
    n <- c(-d[2], d[1]) * 1.5
    b$xy <- round(rbind(pts[i, ] - n, pts[i + 1, ] - n, pts[i + 1, ] + n, pts[i, ] + n), 2)
    b$shape <- "slope"
    b$tops <- z[c(i, i + 1, i + 1, i)] + h
    b$bottoms <- b$tops - 3
    b$z0 <- min(b$bottoms)
    b$z1 <- max(b$tops)
    b
  }))
  c(posts, unlist(bars, recursive = FALSE))
}

# Paling fence around the far edge of the scenery, stepping with the ground.
edge_fence <- function(cfg, m) {
  hx <- cfg$width / 2 + cfg$margin - 6
  hy <- cfg$depth / 2 + cfg$margin - 6
  corner <- rbind(c(-hx, -hy), c(hx, -hy), c(hx, hy), c(-hx, hy), c(-hx, -hy))
  unlist(lapply(1:4, function(i) {
    a <- corner[i, ]
    b <- corner[i + 1, ]
    n <- ceiling(sqrt(sum((b - a)^2)) / 200)
    lapply(seq_len(n), function(j) {
      p <- a + (b - a) * (j - 1) / n
      q <- a + (b - a) * j / n
      beam(p, q, 8, 0, max(cfg$ground(rbind(p, q))) + 124, m$boundary, kind = "edge", name = "edge fence")
    })
  }), recursive = FALSE)
}

# Typos would otherwise be ignored silently. YAML also turns "on" into TRUE.
check_keys <- function(items, allowed) {
  bad <- setdiff(unlist(lapply(items, names)), allowed)
  if (length(bad)) stop("Unknown setting in config: ", paste(bad, collapse = ", "), call. = FALSE)
}

# Seeded so the same config always gives the same trees.
scatter <- function(area, n, spacing, seed, models) {
  if (n == 0 || all(sf::st_is_empty(area))) return(list())
  set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  bb <- sf::st_bbox(area)
  tries <- 60 * n
  xy <- round(cbind(runif(tries, bb[["xmin"]], bb[["xmax"]]), runif(tries, bb[["ymin"]], bb[["ymax"]])))
  pts <- sf::st_as_sf(data.frame(x = xy[, 1], y = xy[, 2]), coords = c("x", "y"))
  xy <- xy[lengths(sf::st_intersects(pts, sf::st_union(area))) > 0, , drop = FALSE]
  keep <- integer()
  for (i in seq_len(nrow(xy))) {
    if (length(keep) == n) break
    d <- sweep(xy[keep, , drop = FALSE], 2, xy[i, ])
    if (!length(keep) || min(rowSums(d^2)) >= spacing^2) keep <- c(keep, i)
  }
  weight <- vapply(models, `[[`, 0, "share")
  pick <- sample(length(models), length(keep), TRUE, weight)
  turn <- sample(0:359, length(keep), TRUE)
  lapply(seq_along(keep), function(i) {
    mod <- models[[pick[i]]]
    list(model = mod$model, at = c(xy[keep[i], ], mod$z), angle = turn[i],
         radius = mod$radius, solid = mod$solid, scattered = TRUE)
  })
}

# Repeat a straight fence model along a line.
fence_props <- function(lines, fence) {
  lines <- only(lines, "LINESTRING")
  out <- list()
  for (l in lines) {
    xy <- l[, 1:2, drop = FALSE]
    along <- c(0, cumsum(sqrt(rowSums(diff(xy)^2))))
    at <- function(d) c(approx(along, xy[, 1], d)$y, approx(along, xy[, 2], d)$y)
    last <- max(along) - fence$length # the final panel overlaps, so no gap is left
    if (last < 1) last <- 0 # one panel fills it
    for (d in unique(c(seq(0, last, by = fence$length), last))) {
      a <- at(d)
      b <- at(d + fence$length)
      out <- c(out, list(list(model = fence$model, at = c(round((a + b) / 2), fence$z),
        angle = round(atan2(b[2] - a[2], b[1] - a[1]) * 180 / pi - 90), radius = fence$length / 2,
        solid = 6, fence = TRUE)))
    }
  }
  out
}

# Expand one obstacle from the config into solid blocks. p = position in units.
obstacle_blocks <- function(o, p, m) {
  or <- function(x, default) if (is.null(x)) default else x
  angle <- or(o$angle, 0)
  a <- angle * pi / 180
  mat <- function(k) m[[or(o$material, k)]]
  # dx, dy = offset from the obstacle centre before turning
  part <- function(kind, dx, dy, w, d, z0, z1, side, top = side) {
    c0 <- p + c(dx * cos(a) - dy * sin(a), dx * sin(a) + dy * cos(a))
    s <- c(w, d) / 2
    list(kind = kind, name = o$name, z0 = z0, z1 = z1, side = side, top = top,
         xy = round(rotate_xy(rect_xy(c(c0 - s, c0 + s)), angle)))
  }
  posts <- function(w, d, z0, z1, side) lapply(list(c(-1, -1), c(1, -1), c(1, 1), c(-1, 1)), function(q) {
    part("obstacle", q[1] * (w / 2 - 6), q[2] * (d / 2 - 6), 12, 12, z0, z1, side)
  })
  w <- o$size[1]
  d <- o$size[2]
  switch(o$type,
    box = list(part("obstacle", 0, 0, w, d, 0, o$height, mat("wall"))),
    ramp = list(part("ramp", 0, 0, w, d, 0, o$height, mat("ramp"))),
    column = list(list(kind = "obstacle", name = o$name, z0 = 0, z1 = o$height, side = mat("tower"),
                       top = mat("tower"), xy = ngon_xy(p, o$radius, o$sides, angle))),
    shelter = c(posts(w, d, 0, o$height, m$post),
                list(part("obstacle", 0, 0, w + 32, d + 32, o$height, o$height + 10, m$roof))),
    # A solid platform with a roof, reached by a ramp on its south side
    tower = c(list(part("obstacle", 0, 0, w, d, 0, o$height, mat("tower"), m$deck)),
              posts(w, d, o$height, o$height + 104, m$post),
              list(part("obstacle", 0, 0, w, d, o$height + 104, o$height + 114, m$roof),
                   c(part("ramp", 0, -(d + o$ramp) / 2, 72, o$ramp, 0, o$height, m$ramp), attached = TRUE))),
    stop("Unknown obstacle type: ", o$type))
}
