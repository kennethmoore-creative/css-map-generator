# Walking check for maps with storeys and tunnels: every place a player can stand is a
# node, on a 16-unit grid with as many levels as there are floors. Uses the same rules
# as R/climb.R (step 18, jump 40 where marked, crouch under 45, ladders).

# climb and drop: how far up it may go anywhere, and how far down. The game's own walking map,
# which leads the hostages, climbs about 64 and drops 200.
walk_levels <- function(cfg, step = 16, climb = 18, drop = 230) {
  half <- c(cfg$width, cfg$depth) / 2 - 24
  gx <- seq(-half[1], half[1], by = step); gy <- seq(-half[2], half[2], by = step)
  nx <- length(gx); n <- nx * length(gy)
  xy <- cbind(rep(gx, times = length(gy)), rep(gy, each = nx))
  cell <- list(); bottom <- list(); top <- list(); leap <- list(); ladders <- list()
  add <- function(i, z0, z1, jump = FALSE) {
    k <- length(cell) + 1
    cell[[k]] <<- i; bottom[[k]] <<- rep_len(z0, length(i)); top[[k]] <<- rep_len(z1, length(i)); leap[[k]] <<- rep(jump, length(i))
  }
  solid_ground <- if (is.null(cfg$dry)) rep(TRUE, n) else cfg$ground(xy) > cfg$dry # the ground is a slab with holes where the ways down are
  for (w in seq_len(NROW(cfg$wells))) {
    r <- cfg$wells[w, ]
    solid_ground[xy[, 1] > r[1] + 15.9 & xy[, 1] < r[3] - 15.9 & xy[, 2] > r[2] + 15.9 & xy[, 2] < r[4] - 15.9] <- FALSE
  }
  add(which(solid_ground), cfg$land_level - 32, cfg$land_level)
  for (b in cfg$blocks) {
    if (b$kind == "water") next # waded through
    grow <- if (b$kind == "ladder") 30 else 16
    ix <- which(gx > min(b$xy[, 1]) - 32 & gx < max(b$xy[, 1]) + 32)
    iy <- which(gy > min(b$xy[, 2]) - 32 & gy < max(b$xy[, 2]) + 32)
    if (!length(ix) || !length(iy)) next
    near <- as.vector(outer(ix, (iy - 1) * nx, `+`))
    p <- xy[near, , drop = FALSE]
    inside <- rep(TRUE, nrow(p))
    for (i in seq_len(nrow(b$xy))) {
      a <- b$xy[i, ]
      d <- b$xy[i %% nrow(b$xy) + 1, ] - a
      nn <- c(d[2], -d[1]) / sqrt(sum(d^2))
      inside <- inside & (p[, 1] - a[1]) * nn[1] + (p[, 2] - a[2]) * nn[2] < grow * sum(abs(nn)) - 0.01
    }
    near <- near[inside]
    if (!length(near)) next
    if (b$kind == "ladder") { ladders[[length(ladders) + 1]] <- list(cells = near, z0 = b$z0, z1 = b$z1); next }
    z0 <- b$z0; z1 <- b$z1
    if (identical(b$shape, "slope")) {
      run <- b$xy[2, ] - b$xy[1, ]; rise <- b$tops[2] - b$tops[1]; len <- sum(run^2)
      f <- ((xy[near, 1] - b$xy[1, 1]) * run[1] + (xy[near, 2] - b$xy[1, 2]) * run[2]) / len
      f <- pmin(1, pmax(0, f + sign(rise) * 16 * sum(abs(run)) / len))
      z1 <- b$tops[1] + f * rise
      g <- pmin(1, pmax(0, f - sign(rise) * 32 * sum(abs(run)) / len))
      z0 <- b$bottoms[1] + g * (b$bottoms[2] - b$bottoms[1])
    }
    if (identical(b$shape, "pyramid")) { # four faces up to the tip (square to the map)
      lo <- apply(b$xy, 2, min); hi <- apply(b$xy, 2, max); mid <- (lo + hi) / 2
      out <- pmax(pmax(0, abs(xy[near, 1] - mid[1]) - 16) / (hi[1] - mid[1]), pmax(0, abs(xy[near, 2] - mid[2]) - 16) / (hi[2] - mid[2]))
      z1 <- b$z0 + (1 - pmin(1, out)) * (b$z1 - b$z0)
    }
    add(near, z0, z1, isTRUE(b$jump))
  }
  cell <- unlist(cell); bottom <- unlist(bottom); top <- unlist(top); leap <- unlist(leap)
  o <- order(cell); cell <- cell[o]; bottom <- bottom[o]; top <- top[o]; leap <- leap[o]
  first <- match(seq_len(n), cell); count <- tabulate(cell, n)
  pick <- function(i, k) ifelse(k <= count[i], first[i] + k - 1, NA) # the k-th solid in a cell
  # Each solid's top, tested against every solid in the same cell
  spot <- which(!duplicated(cbind(cell, top)))
  room <- rep(Inf, length(spot)); inside <- rep(FALSE, length(spot))
  z <- top[spot]
  for (k in seq_len(max(count))) {
    s <- pick(cell[spot], k)
    has <- !is.na(s)
    inside[has] <- inside[has] | (bottom[s[has]] < z[has] - 0.01 & top[s[has]] > z[has] + 0.01)
    over <- has; over[has] <- bottom[s[has]] >= z[has] - 0.01 & top[s[has]] > z[has] + 0.01
    room[over] <- pmin(room[over], bottom[s[over]] - z[over])
  }
  keep <- !inside & room >= 45 & cfg$walkable(xy[cell[spot], , drop = FALSE])
  spot <- spot[keep]
  spots <- data.frame(cell = cell[spot], z = top[spot], room = room[keep], up = ifelse(leap[spot], pmax(40, climb), climb))
  spots <- spots[order(spots$cell), ]
  first <- match(seq_len(n), spots$cell); count <- tabulate(spots$cell, n)
  col <- (spots$cell - 1) %% nx + 1; row <- (spots$cell - 1) %/% nx + 1
  edges <- list()
  for (s in list(c(1, 0), c(-1, 0), c(0, 1), c(0, -1), c(1, 1), c(-1, 1), c(1, -1), c(-1, -1))) {
    ok <- which(col + s[1] >= 1 & col + s[1] <= nx & row + s[2] >= 1 & row + s[2] <= length(gy))
    to <- spots$cell[ok] + s[1] + s[2] * nx
    for (k in seq_len(max(count))) {
      j <- pick(to, k); a <- ok[!is.na(j)]; j <- j[!is.na(j)]
      hi <- pmax(spots$z[a], spots$z[j])
      go <- spots$z[j] - spots$z[a] <= spots$up[j] & spots$z[a] - spots$z[j] < drop &
        spots$z[a] + spots$room[a] - hi >= 45 & spots$z[j] + spots$room[j] - hi >= 45
      if (sum(abs(s)) == 2) go <- go & abs(spots$z[a] - spots$z[j]) < 18 # no cutting corners between levels
      edges[[length(edges) + 1]] <- cbind(a[go], j[go], step * sqrt(sum(s^2)) * ifelse(pmin(spots$room[a[go]], spots$room[j[go]]) < 62, 3, 1))
    }
  }
  for (l in ladders) {
    here <- spots$cell %in% l$cells
    foot <- which(here & abs(spots$z - l$z0) <= 18)
    head <- which(sqrt((xy[spots$cell, 1] - mean(xy[l$cells, 1]))^2 + (xy[spots$cell, 2] - mean(xy[l$cells, 2]))^2) < 56 & abs(spots$z - l$z1) <= 18)
    if (length(foot) && length(head)) {
      e <- as.matrix(expand.grid(foot, head))
      edges[[length(edges) + 1]] <- cbind(rbind(e, e[, 2:1]), (l$z1 - l$z0) * 1.6)
    }
  }
  edges <- do.call(rbind, edges)
  graph <- igraph::make_graph(t(edges[, 1:2]), n = nrow(spots), directed = TRUE)
  list(xy = xy, spots = spots, graph = graph, length = edges[, 3])
}

# The standing place nearest to a point (z = feet height)
level_spot <- function(w, p) {
  d <- (w$xy[w$spots$cell, 1] - p[1])^2 + (w$xy[w$spots$cell, 2] - p[2])^2 + 9 * (w$spots$z - p[3])^2
  if (min(d) > 60^2) NA_integer_ else which.min(d)
}

# Seconds from each team's spawn to every goal, by the quickest way (Inf = no way)
level_report <- function(cfg, goals = cfg$goals, w = walk_levels(cfg)) {
  sp <- cfg$spawn_points
  from <- vapply(c(ct = "ct", t = "t"), function(team) {
    s <- sp[sp$team == team, ]
    i <- which.min((s$x - mean(s$x))^2 + (s$y - mean(s$y))^2)
    level_spot(w, c(s$x[i], s$y[i], s$z[i] - 10))
  }, 1L)
  if (anyNA(from)) stop("A team's spawn is not on walkable ground")
  to <- vapply(goals, function(g) level_spot(w, c(g$xy, g$z)), 1L)
  secs <- matrix(Inf, length(goals), 2)
  if (any(!is.na(to))) secs[!is.na(to), ] <- t(igraph::distances(w$graph, from, to[!is.na(to)], mode = "out", weights = w$length)) / 250
  data.frame(place = vapply(goals, `[[`, "", "name"), exists = !is.na(to), reachable = is.finite(secs[, 2]) & is.finite(secs[, 1]),
             ct = round(secs[, 1], 1), t = round(secs[, 2], 1))
}

# The same summary as route_report(), for maps where people move between decks: seconds from
# each start to each bomb site, or to each pair of hostages and for the walk back to the rescue zone (no ladders)
level_routes <- function(cfg, w = walk_levels(cfg)) {
  sp <- cfg$spawn_points
  from <- lapply(split(sp, sp$team), function(s) { i <- which.min((s$x - mean(s$x))^2 + (s$y - mean(s$y))^2); c(s$x[i], s$y[i], s$z[i] - 10) })
  spot <- function(p) { i <- level_spot(w, p); if (is.na(i)) stop("Nowhere to stand at ", paste(round(p), collapse = ", ")); i }
  way <- function(a, b, w) igraph::distances(w$graph, a, b, mode = "out", weights = w$length)[1, 1] / 250
  if (!length(cfg$hostages)) {
    sites <- Filter(function(g) startsWith(g$name, "bomb site"), cfg$goals)
    out <- vapply(sites, function(g) c(ct = way(spot(from$ct), spot(c(g$xy, g$z)), w), t = way(spot(from$t), spot(c(g$xy, g$z)), w)), c(0, 0))
    colnames(out) <- vapply(sites, `[[`, "", "name")
    return(list(seconds = out, longest_view_m = NA))
  }
  on_foot <- cfg; on_foot$blocks <- Filter(function(b) b$kind != "ladder", cfg$blocks)
  f <- walk_levels(on_foot)
  r <- cfg$rescue$rect
  out <- vapply(cfg$hostages, function(h) c(ct = way(spot(from$ct), spot(h$at[[1]]), w), t = way(spot(from$t), spot(h$at[[1]]), w),
    rescue = way(level_spot(f, h$at[[1]]), level_spot(f, c(mean(r[c(1, 3)]), mean(r[c(2, 4)]), if (is.null(cfg$rescue$z)) cfg$land_level else cfg$rescue$z)), f)), c(0, 0, 0))
  colnames(out) <- vapply(cfg$hostages, `[[`, "", "name")
  list(seconds = out, longest_view_m = NA)
}
