# Can players walk where they need to, how long does it take, and how far can
# they see? Flat-ground approximation on a 16-unit grid.

route_report <- function(cfg, step = 16) {
  gx <- seq(-cfg$width / 2 + step, cfg$width / 2 - step, by = step)
  gy <- seq(-cfg$depth / 2 + step, cfg$depth / 2 - step, by = step)
  xy <- cbind(rep(gx, times = length(gy)), rep(gy, each = length(gx)))
  blocked <- rep(FALSE, nrow(xy))
  within <- function(poly, gap) { # inside a convex anticlockwise polygon grown by gap
    ok <- rep(TRUE, nrow(xy))
    for (i in seq_len(nrow(poly))) {
      a <- poly[i, ]
      d <- poly[i %% nrow(poly) + 1, ] - a
      ok <- ok & (d[1] * (xy[, 2] - a[2]) - d[2] * (xy[, 1] - a[1])) / sqrt(sum(d^2)) > -gap
    }
    ok
  }
  if (!is.null(cfg$walkable)) blocked <- !cfg$walkable(xy) # the sea
  for (w in seq_len(NROW(cfg$wells))) { # ways down to the tunnels
    r <- cfg$wells[w, ]
    blocked[xy[, 1] > r[1] - 16 & xy[, 1] < r[3] + 16 & xy[, 2] > r[2] - 16 & xy[, 2] < r[4] + 16] <- TRUE
  }
  open <- !blocked # where someone could stand to look; trees and furniture don't matter
  tall <- rep(FALSE, nrow(xy)) # also blocks a standing player's view
  every <- xy
  for (b in cfg$blocks) {
    low <- if (is.null(b$low)) b$z0 else b$low # height above the local ground
    high <- if (is.null(b$high)) b$z1 else b$high
    if (b$kind %in% c("edge", "shore") || isTRUE(b$deck) || low >= 72 || high <= 18) next # walk under it or step onto it
    near <- which(every[, 1] > min(b$xy[, 1]) - 40 & every[, 1] < max(b$xy[, 1]) + 40 &
                    every[, 2] > min(b$xy[, 2]) - 40 & every[, 2] < max(b$xy[, 2]) + 40)
    if (!length(near)) next
    xy <- every[near, , drop = FALSE] # only the cells around this solid
    blocked[near] <- blocked[near] | within(b$xy, 16)
    if (low <= 48 && high >= 64 && b$kind != "pane") tall[near] <- tall[near] | within(b$xy, 0)
  }
  xy <- every
  for (p in cfg$props) {
    if (identical(as.numeric(p$solid), 0)) next
    d2 <- (xy[, 1] - p$at[1])^2 + (xy[, 2] - p$at[2])^2
    blocked <- blocked | d2 < (p$radius + 16)^2
  }
  nx <- length(gx)
  col <- rep(seq_along(gx), times = length(gy))
  row <- rep(seq_along(gy), each = nx)
  id <- seq_len(nrow(xy))
  edges <- do.call(rbind, lapply(list(c(1, 0), c(0, 1), c(1, 1), c(-1, 1)), function(s) {
    ok <- col + s[1] >= 1 & col + s[1] <= nx & row + s[2] <= length(gy)
    from <- id[ok]
    to <- from + s[1] + s[2] * nx
    good <- !blocked[from] & !blocked[to]
    cbind(from[good], to[good], step * sqrt(sum(s^2)))
  }))
  graph <- igraph::make_graph(t(edges[, 1:2]), n = nrow(xy), directed = FALSE)
  nearest <- function(p) {
    d <- (xy[, 1] - p[1])^2 + (xy[, 2] - p[2])^2
    d[blocked] <- Inf
    which.min(d)
  }
  centre <- function(r) c(mean(r[c(1, 3)]), mean(r[c(2, 4)]))
  sites <- lapply(cfg$bomb_sites, function(s) centre(s$rect))
  names(sites) <- vapply(cfg$bomb_sites, `[[`, "", "name")
  for (h in cfg$hostages) sites[[h$name]] <- Reduce(`+`, h$at)[1:2] / length(h$at)
  starts <- lapply(split(cfg$spawn_points, cfg$spawn_points$team), function(s) c(mean(s$x), mean(s$y)))
  dist <- igraph::distances(graph, vapply(starts, nearest, 1L), vapply(sites, nearest, 1L),
                            weights = edges[, 3])
  dimnames(dist) <- list(names(starts), names(sites))
  if (!is.null(cfg$rescue)) { # the walk back with the hostages
    back <- igraph::distances(graph, nearest(centre(cfg$rescue$rect)), vapply(sites, nearest, 1L), weights = edges[, 3])
    dist <- rbind(dist, rescue = as.vector(back))
  }

  # Longest straight view, sampling open spots every 128 units (trees ignored)
  see <- which(!tall & open & col %% 8 == 0 & row %% 8 == 0)
  best <- 0
  ends <- NULL
  for (i in see) {
    d <- sqrt((xy[see, 1] - xy[i, 1])^2 + (xy[see, 2] - xy[i, 2])^2)
    for (j in see[order(-d)][sort(-d) < -best]) {
      len <- sqrt(sum((xy[j, ] - xy[i, ])^2))
      f <- seq(0, 1, length.out = ceiling(len / step))
      cx <- round((xy[i, 1] + f * (xy[j, 1] - xy[i, 1]) - gx[1]) / step) + 1
      cy <- round((xy[i, 2] + f * (xy[j, 2] - xy[i, 2]) - gy[1]) / step)
      if (!any(tall[cy * nx + cx])) { best <- len; ends <- rbind(xy[i, ], xy[j, ]); break }
    }
  }
  list(seconds = dist / 250, longest_view_m = best * 0.0254, view = ends)
}
