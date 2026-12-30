# Can a player really get onto every platform and into every crawl space?
# Simulates a 32-wide player who can step up 18, walk where there is 45 of
# headroom (crouching), climb ladders and jump 40 onto blocks marked "jump", on an 8-unit grid around the playground.

# Goals far apart are checked as separate areas, each entered from the ground on
# the side facing the nearest spawn.
climb_report <- function(cfg, step = 8) {
  if (!length(cfg$goals)) return(data.frame())
  if (!is.null(cfg$sheet)) return(level_report(cfg)) # storeys and tunnels: see R/levels.R
  if (isTRUE(cfg$whole_climb)) return(climb_area(cfg, cfg$goals, 16)) # one walk over the whole map
  at <- t(vapply(cfg$goals, function(g) g$xy, c(0, 0)))
  area <- if (nrow(at) > 1) stats::cutree(stats::hclust(stats::dist(at), "single"), h = 700) else 1
  do.call(rbind, lapply(unique(area), function(a) climb_area(cfg, cfg$goals[area == a], step)))
}

climb_area <- function(cfg, goals, step) {
  at <- t(vapply(goals, function(g) c(g$xy, g$z), c(0, 0, 0)))
  half <- c(cfg$width, cfg$depth) / 2 - 32 # stay inside the edge fence
  lo <- pmax(apply(at[, 1:2, drop = FALSE], 2, min) - 420, -half)
  hi <- pmin(apply(at[, 1:2, drop = FALSE], 2, max) + 420, half)
  if (isTRUE(cfg$whole_climb)) { lo <- -half; hi <- half }
  gx <- seq(lo[1], hi[1], by = step)
  gy <- seq(lo[2], hi[2], by = step)
  nx <- length(gx)
  xy <- cbind(rep(gx, times = length(gy)), rep(gy, each = nx))
  ground <- cfg$ground(xy)

  # Every solid, grown by half a player, as a floor-to-ceiling interval per cell
  cell <- list(); bottom <- list(); top <- list(); leap <- list(); ladders <- list()
  for (b in cfg$blocks) {
    if (max(b$xy[, 1]) < lo[1] - 16 || min(b$xy[, 1]) > hi[1] + 16 ||
        max(b$xy[, 2]) < lo[2] - 16 || min(b$xy[, 2]) > hi[2] + 16) next
    near <- which(xy[, 1] > min(b$xy[, 1]) - 22 & xy[, 1] < max(b$xy[, 1]) + 22 &
                  xy[, 2] > min(b$xy[, 2]) - 22 & xy[, 2] < max(b$xy[, 2]) + 22)
    if (!length(near)) next
    p <- xy[near, , drop = FALSE]
    inside <- rep(TRUE, nrow(p))
    reach <- if (b$kind == "ladder") 22 else 16 # ladders: touching, allowing for the grid
    for (i in seq_len(nrow(b$xy))) {
      a <- b$xy[i, ]
      d <- b$xy[i %% nrow(b$xy) + 1, ] - a
      n <- c(d[2], -d[1]) / sqrt(sum(d^2)) # outward; a square player reaches further at an angle
      inside <- inside & (p[, 1] - a[1]) * n[1] + (p[, 2] - a[2]) * n[2] < reach * sum(abs(n)) - 0.01
    }
    near <- near[inside]
    if (!length(near)) next
    if (b$kind == "ladder") { ladders[[length(ladders) + 1]] <- list(cells = near, z0 = b$z0, z1 = b$z1); next }
    z0 <- rep(b$z0, length(near))
    z1 <- rep(b$z1, length(near))
    if (identical(b$shape, "slope") || b$kind == "ramp") {
      tops <- if (b$kind == "ramp") c(b$z0, b$z0, b$z1, b$z1) else b$tops
      run <- if (b$kind == "ramp") b$xy[4, ] - b$xy[1, ] else b$xy[2, ] - b$xy[1, ]
      rise <- if (b$kind == "ramp") tops[4] - tops[1] else tops[2] - tops[1]
      len <- sum(run^2)
      f <- ((xy[near, 1] - b$xy[1, 1]) * run[1] + (xy[near, 2] - b$xy[1, 2]) * run[2]) / len
      # The uphill edge of the player rests on the slope
      f <- pmin(1, pmax(0, f + sign(rise) * 16 * sum(abs(run)) / len))
      z1 <- tops[1] + f * rise
      if (b$kind != "ramp") {
        g <- pmin(1, pmax(0, f - sign(rise) * 32 * sum(abs(run)) / len))
        z0 <- b$bottoms[1] + g * rise
      }
    }
    cell[[length(cell) + 1]] <- near
    bottom[[length(bottom) + 1]] <- z0
    top[[length(top) + 1]] <- z1
    leap[[length(leap) + 1]] <- rep(isTRUE(b$jump), length(near))
  }
  cell <- unlist(cell); bottom <- unlist(bottom); top <- unlist(top); leap <- unlist(leap)
  by_cell <- split(seq_along(cell), factor(cell, levels = seq_len(nrow(xy))))

  dry <- if (is.null(cfg$dry)) -Inf else cfg$dry # don't count wading
  # Standing places: the ground and every top with room above it
  spots <- lapply(seq_len(nrow(xy)), function(i) {
    s <- by_cell[[i]]
    z <- unique(c(ground[i], top[s][top[s] > ground[i]]))
    if (!length(s)) return(if (z >= dry) cbind(i, z, Inf, 18))
    room <- vapply(z, function(h) {
      if (any(bottom[s] < h - 0.01 & top[s] > h + 0.01)) return(-1)
      above <- bottom[s][bottom[s] >= h - 0.01 & top[s] > h + 0.01]
      if (length(above)) min(above) - h else Inf
    }, 0)
    keep <- room >= 45 & (is.null(cfg$dry) | z >= dry)
    cbind(rep(i, sum(keep)), z[keep], room[keep], ifelse(z[keep] %in% top[s][leap[s]], 40, 18)) # last: highest way up
  })
  spots <- do.call(rbind, spots)
  index <- split(seq_len(nrow(spots)), factor(spots[, 1], levels = seq_len(nrow(xy))))

  # Breadth-first walk from open ground on the area's edge
  seen <- rep(FALSE, nrow(spots))
  at_edge <- xy[spots[, 1], 1] < lo[1] + step | xy[spots[, 1], 2] < lo[2] + step |
    xy[spots[, 1], 1] > hi[1] - step | xy[spots[, 1], 2] > hi[2] - step
  start <- which(at_edge & spots[, 2] == ground[spots[, 1]] & is.infinite(spots[, 3]))
  gap <- matrix(apply(as.matrix(cfg$spawn_points[, c("x", "y")]), 1, function(p) {
    (xy[spots[start, 1], 1] - p[1])^2 + (xy[spots[start, 1], 2] - p[2])^2
  }), nrow = length(start))
  queue <- if (length(start)) start[which.min(apply(gap, 1, min))] else integer()
  if (!is.null(cfg$indoors)) { # walls all round: start from open floor away from the goals
    from <- xy[spots[, 1], , drop = FALSE]
    far <- apply(at, 1, function(g) (from[, 1] - g[1])^2 + (from[, 2] - g[2])^2 > 200^2)
    queue <- which(rowSums(far) == ncol(far) & spots[, 2] == 0 & cfg$indoors(from))
  }
  if (isTRUE(cfg$whole_climb)) { # start where the first Ts stand
    p <- cfg$spawn_points[cfg$spawn_points$team == "t", ]
    queue <- which((xy[spots[, 1], 1] - p$x[1])^2 + (xy[spots[, 1], 2] - p$y[1])^2 < 40^2 & abs(spots[, 2] - ground[spots[, 1]]) < 1)
  }
  seen[queue] <- TRUE
  while (length(queue)) {
    from <- spots[queue, , drop = FALSE]
    nxt <- integer()
    col <- (from[, 1] - 1) %% nx
    for (s in list(c(1, 0), c(-1, 0), c(0, 1), c(0, -1))) {
      ok <- col + s[1] >= 0 & col + s[1] < nx
      to <- from[, 1] + s[1] + s[2] * nx
      ok <- ok & to >= 1 & to <= nrow(xy)
      for (q in which(ok)) {
        j <- index[[to[q]]]
        j <- j[!seen[j]]
        if (!length(j)) next
        rise <- spots[j, 2] - from[q, 2]
        # Head must clear both cells while stepping up or dropping down
        fits <- rise <= spots[j, 4] & from[q, 2] + from[q, 3] - pmax(spots[j, 2], from[q, 2]) >= 45 &
          spots[j, 2] + spots[j, 3] - pmax(spots[j, 2], from[q, 2]) >= 45
        j <- j[fits]
        seen[j] <- TRUE
        nxt <- c(nxt, j)
      }
    }
    for (l in ladders) {
      if (any(from[, 1] %in% l$cells & abs(from[, 2] - l$z0) <= 18)) {
        # Step off at the top onto any floor within reach
        reach <- sqrt((xy[spots[, 1], 1] - mean(xy[l$cells, 1]))^2 + (xy[spots[, 1], 2] - mean(xy[l$cells, 2]))^2)
        j <- which(!seen & reach < 56 & abs(spots[, 2] - l$z1) <= 18)
        seen[j] <- TRUE
        nxt <- c(nxt, j)
      }
    }
    queue <- unique(nxt)
  }
  do.call(rbind, lapply(goals, function(g) {
    d <- sqrt((xy[spots[, 1], 1] - g$xy[1])^2 + (xy[spots[, 1], 2] - g$xy[2])^2)
    here <- d < 24 & abs(spots[, 2] - g$z) < 14
    data.frame(place = g$name, exists = any(here), reachable = any(here & seen),
               headroom = if (any(here)) round(min(max(spots[here, 3]), 999)) else NA)
  }))
}
