# Two surfaces in the same place flicker in the game, and look half transparent: Ken found it in
# tunnels and stairwells. This lists upright boxes with faces in one plane, facing the same way and
# overlapping where someone could see them. Sloping parts aren't checked.
flicker <- function(cfg, least = 2) {
  flat <- Filter(function(b) is.null(b$shape) && !b$kind %in% c("ladder", "water", "pane") && nrow(b$xy) == 4 &&
                   all(apply(b$xy, 2, function(v) length(unique(round(v, 2)))) == 2), cfg$blocks)
  box <- t(vapply(flat, function(b) c(min(b$xy[, 1]), min(b$xy[, 2]), b$z0, max(b$xy[, 1]), max(b$xy[, 2]), b$z1), numeric(6)))
  text <- function(what) vapply(flat, function(b) as.character(b[[what]]), "")
  side <- text("side"); top <- text("top"); name <- text("name")
  hidden <- function(p) any(box[, 1] < p[1] & box[, 4] > p[1] & box[, 2] < p[2] & box[, 5] > p[2] & box[, 3] < p[3] & box[, 6] > p[3])
  tries <- as.matrix(expand.grid(seq(0.1, 0.9, 0.2), seq(0.1, 0.9, 0.2)))
  out <- list()
  for (axis in 1:3) for (way in c(-1, 1)) {
    col <- if (way < 0) axis else axis + 3; o <- setdiff(1:3, axis); skin <- if (axis == 3 && way > 0) top else side
    for (g in split(seq_len(nrow(box)), round(box[, col], 2))) for (a in seq_len(length(g) - 1)) {
      i <- g[a]; rest <- g[(a + 1):length(g)]
      wide <- function(e) pmin(box[rest, e + 3], box[i, e + 3]) - pmax(box[rest, e], box[i, e])
      for (j in rest[wide(o[1]) >= least & wide(o[2]) >= least]) {
        lo <- pmax(box[i, o], box[j, o]); hi <- pmin(box[i, o + 3], box[j, o + 3])
        seen <- any(apply(tries, 1, function(u) { p <- numeric(3); p[o] <- lo + (hi - lo) * u; p[axis] <- box[i, col] + way * 0.3; !hidden(p) }))
        if (seen) out[[length(out) + 1]] <- data.frame(name = name[i], faces = paste0(if (way < 0) "-" else "+", c("x", "y", "z")[axis]), at = box[i, col],
                                                       from1 = lo[1], from2 = lo[2], to1 = hi[1], to2 = hi[2], area = prod(hi - lo), same = skin[i] == skin[j])
      }
    }
  }
  if (length(out)) do.call(rbind, out) else data.frame(area = numeric(), same = logical())
}
