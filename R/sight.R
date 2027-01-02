# What can someone see from one spot? Straight lines from an eye to points (x, y, z),
# tested against every solid in three dimensions. Glass doesn't block; tree crowns do
# if trees = TRUE (players can hide behind them, bots can't tell).

in_view <- function(cfg, eye, points, skip = character(), trees = FALSE) {
  clear <- rep(TRUE, nrow(points))
  dir <- sweep(points, 2, eye)
  solids <- Filter(function(b) !b$kind %in% c("pane", "ladder", "water") && !b$name %in% skip, cfg$blocks)
  if (!is.null(cfg$land_level)) { # the ground itself
    half <- c(cfg$width, cfg$depth) / 2 + cfg$margin
    solids <- c(solids, list(list(kind = "ground", xy = rect_xy(c(-half, half)), z0 = cfg$land_level - 16, z1 = cfg$land_level - 0.1)))
  }
  if (trees) solids <- c(solids, lapply(Filter(function(p) grepl("tree_small", p$model), cfg$props), function(p) {
    list(kind = "crown", xy = ngon_xy(p$at[1:2], 105, 8), z0 = p$at[3] + 150, z1 = p$at[3] + 370)
  }))
  lo <- pmin(eye[1:2], apply(points[, 1:2, drop = FALSE], 2, min)); hi <- pmax(eye[1:2], apply(points[, 1:2, drop = FALSE], 2, max))
  for (b in solids) {
    if (max(b$xy[, 1]) < lo[1] || min(b$xy[, 1]) > hi[1] || max(b$xy[, 2]) < lo[2] || min(b$xy[, 2]) > hi[2]) next
    i <- which(clear)
    if (!length(i)) break
    enter <- rep(0, length(i)); leave <- rep(0.999, length(i))
    cut <- function(from, along) { # keep the part of each line where from + t * along <= 0
      t <- -from / along
      enter <<- ifelse(along < 0, pmax(enter, t), enter); leave <<- ifelse(along > 0, pmin(leave, t), leave)
      leave[along == 0 & from > 0] <<- -1
    }
    n <- nrow(b$xy)
    for (e in seq_len(n)) {
      a <- b$xy[e, ]; d <- b$xy[e %% n + 1, ] - a
      cut((eye[1] - a[1]) * d[2] - (eye[2] - a[2]) * d[1], dir[i, 1] * d[2] - dir[i, 2] * d[1])
    }
    cut(b$z0 - eye[3], -dir[i, 3])
    if (identical(b$shape, "pyramid")) { # four sloping faces up to the tip
      tip <- c(colMeans(b$xy), b$z1)
      for (e in seq_len(n)) {
        p <- c(b$xy[e, ], b$z0); u <- c(b$xy[e %% n + 1, ], b$z0) - p; v <- tip - p
        m <- c(u[2] * v[3] - u[3] * v[2], u[3] * v[1] - u[1] * v[3], u[1] * v[2] - u[2] * v[1])
        cut(sum((eye - p) * m), as.vector(dir[i, ] %*% m))
      }
    } else if (identical(b$shape, "slope")) {
      p <- c(b$xy[1, ], b$tops[1]); u <- c(b$xy[2, ], b$tops[2]) - p; v <- c(b$xy[4, ], b$tops[4]) - p
      m <- c(u[2] * v[3] - u[3] * v[2], u[3] * v[1] - u[1] * v[3], u[1] * v[2] - u[2] * v[1])
      cut(sum((eye - p) * m), as.vector(dir[i, , drop = FALSE] %*% m))
    } else cut(eye[3] - b$z1, dir[i, 3])
    clear[i[enter < leave - 1e-6]] <- FALSE
  }
  clear
}
