# Low-level VMF writer: convex prisms and entities as text.

new_ids <- function() {
  i <- 1L # id 1 is worldspawn
  function() { i <<- i + 1L; i }
}

rect_xy <- function(r, angle = 0) {
  xy <- cbind(c(r[1], r[3], r[3], r[1]), c(r[2], r[2], r[4], r[4]))
  rotate_xy(xy, angle)
}

ngon_xy <- function(center, radius, sides, angle = 0) {
  a <- 2 * pi * (seq_len(sides) - 1) / sides + angle * pi / 180
  round(cbind(center[1] + radius * cos(a), center[2] + radius * sin(a)))
}

rotate_xy <- function(xy, angle) {
  if (angle == 0) return(xy)
  a <- angle * pi / 180
  mid <- colMeans(xy)
  d <- sweep(xy, 2, mid)
  round(cbind(mid[1] + d[, 1] * cos(a) - d[, 2] * sin(a),
              mid[2] + d[, 1] * sin(a) + d[, 2] * cos(a)))
}

# z-component of the turn at each vertex; all > 0 means convex and anticlockwise
turns <- function(xy) {
  n <- nrow(xy)
  a <- xy
  b <- xy[c(2:n, 1), ]
  c <- xy[c(3:n, 1, 2), ]
  (b[, 1] - a[, 1]) * (c[, 2] - b[, 2]) - (b[, 2] - a[, 2]) * (c[, 1] - b[, 1])
}

# One face of a solid. pts = three points, clockwise as seen from outside.
side_text <- function(id, pts, mat, u, v, shift = c(0, 0), scale = c(0.25, 0.25), lightmap = 32,
                      smooth = 0) {
  if (length(mat) != 1) stop("A surface has no material; is a name missing from the config's materials?")
  axis <- function(a, k) {
    sprintf("[%.6f %.6f %.6f %.4f] %.6f", a[1], a[2], a[3], shift[k], scale[k])
  }
  plane <- paste(vapply(pts, function(p) {
    sprintf("(%s)", paste(format(p, scientific = FALSE, trim = TRUE), collapse = " "))
  }, ""), collapse = " ")
  sprintf('side\n{\n"id" "%d"\n"plane" "%s"\n"material" "%s"\n"uaxis" "%s"\n"vaxis" "%s"\n"rotation" "0"\n"lightmapscale" "%d"\n"smoothing_groups" "%d"\n}\n',
          id(), plane, mat, axis(u, 1), axis(v, 2), lightmap, smooth)
}

solid_text <- function(id, sides) {
  sprintf('solid\n{\n"id" "%d"\n%s}\n', id(), paste(sides, collapse = ""))
}

# Extrude an anticlockwise convex footprint. Source reads each side's three
# points clockwise as seen from outside the solid.
# fit = TRUE stretches a 512px texture exactly once over each face (crates).
prism <- function(id, xy, z0, z1, side, top = side, bottom = side,
                  fit = FALSE, lightmap = 32, tile = NULL) {
  if (nrow(xy) < 3 || any(turns(xy) <= 0)) {
    stop("Footprint must be convex, anticlockwise and have no collinear points")
  }
  if (z1 <= z0) stop("Solid must have positive height")
  n <- nrow(xy)
  pt <- function(i, z) c(xy[i, ], z)
  corners <- rbind(cbind(xy, z0), cbind(xy, z1))

  face <- function(pts, mat, u, v, use) {
    scale <- if (is.null(tile)) c(0.25, 0.25) else tile
    shift <- c(0, 0)
    if (fit) {
      p <- cbind(corners[use, ] %*% u, corners[use, ] %*% v)
      lo <- apply(p, 2, min)
      scale <- (apply(p, 2, max) - lo) / 512
      shift <- -lo / scale
    }
    side_text(id, pts, mat, u, v, shift, scale, lightmap)
  }

  flat_u <- c(1, 0, 0)
  flat_v <- c(0, -1, 0)
  if (fit) { # line the lid up with a rotated crate
    d <- xy[2, ] - xy[1, ]
    d <- d / sqrt(sum(d^2))
    flat_u <- c(d, 0)
    flat_v <- c(d[2], -d[1], 0)
  }
  out <- c(
    face(list(pt(3, z1), pt(2, z1), pt(1, z1)), top, flat_u, flat_v, n + 1:n),
    face(list(pt(1, z0), pt(2, z0), pt(3, z0)), bottom, flat_u, flat_v, 1:n)
  )
  for (i in seq_len(n)) {
    j <- i %% n + 1
    d <- xy[j, ] - xy[i, ]
    d <- d / sqrt(sum(d^2))
    out <- c(out, face(list(pt(i, z0), pt(i, z1), pt(j, z1)), side,
                       c(d, 0), c(0, 0, -1), c(i, j, n + i, n + j)))
  }
  solid_text(id, out)
}

# A triangular column of ground from z = base up to its own height at each corner.
ground_piece <- function(id, xy, z, side, top, base = 0) {
  stopifnot(nrow(xy) == 3, all(z > base), all(turns(xy) > 0))
  pt <- function(i, h) c(xy[i, ], h)
  flat <- list(c(1, 0, 0), c(0, -1, 0))
  walls <- vapply(1:3, function(i) {
    j <- i %% 3 + 1
    d <- xy[j, ] - xy[i, ]
    side_text(id, list(pt(i, base), pt(i, z[i]), pt(j, z[j])), side, c(d / sqrt(sum(d^2)), 0), c(0, 0, -1))
  }, "")
  solid_text(id, c(
    side_text(id, list(pt(3, z[3]), pt(2, z[2]), pt(1, z[1])), top, flat[[1]], flat[[2]], smooth = 1),
    side_text(id, list(pt(1, base), pt(2, base), pt(3, base)), side, flat[[1]], flat[[2]]), walls))
}

# A ramp. xy = four anticlockwise corners; it rises from edge 1-2 up to edge 3-4.
wedge <- function(id, xy, z0, z1, side, top = side) {
  stopifnot(nrow(xy) == 4, z1 > z0, all(turns(xy) > 0))
  pt <- function(i, z) c(xy[i, ], z)
  along <- function(i, j) {
    d <- xy[j, ] - xy[i, ]
    c(d / sqrt(sum(d^2)), 0)
  }
  down <- c(0, 0, -1)
  solid_text(id, c(
    side_text(id, list(pt(4, z1), pt(3, z1), pt(2, z0)), top, along(1, 2), -along(2, 3)),
    side_text(id, list(pt(1, z0), pt(2, z0), pt(3, z0)), side, c(1, 0, 0), c(0, -1, 0)),
    side_text(id, list(pt(3, z0), pt(3, z1), pt(4, z1)), side, along(3, 4), down),
    side_text(id, list(pt(2, z0), pt(3, z1), pt(3, z0)), side, along(2, 3), down),
    side_text(id, list(pt(4, z0), pt(4, z1), pt(1, z0)), side, along(4, 1), down)
  ))
}

# Four-cornered solid whose top and bottom may slope.
sloped_solid <- function(id, xy, bottoms, tops, side, top = side) {
  stopifnot(nrow(xy) == 4, all(turns(xy) > 0), all(tops > bottoms))
  lo <- function(i) c(xy[i, ], bottoms[i])
  hi <- function(i) c(xy[i, ], tops[i])
  along <- function(i, j) { d <- xy[j, ] - xy[i, ]; c(d / sqrt(sum(d^2)), 0) }
  solid_text(id, c(
    side_text(id, list(hi(3), hi(2), hi(1)), top, along(1, 2), -along(2, 3)),
    side_text(id, list(lo(1), lo(2), lo(3)), side, along(1, 2), -along(2, 3)),
    vapply(1:4, function(i) {
      j <- i %% 4 + 1
      side_text(id, list(lo(i), hi(i), hi(j)), side, along(i, j), c(0, 0, -1))
    }, "")))
}

pyramid <- function(id, xy, z0, z1, side) {
  stopifnot(nrow(xy) == 4, all(turns(xy) > 0), z1 > z0)
  tip <- c(colMeans(xy), z1)
  pt <- function(i) c(xy[i, ], z0)
  solid_text(id, c(
    side_text(id, list(pt(1), pt(2), pt(3)), side, c(1, 0, 0), c(0, -1, 0)),
    vapply(1:4, function(i) {
      j <- i %% 4 + 1
      d <- xy[j, ] - xy[i, ]
      side_text(id, list(pt(i), tip, pt(j)), side, c(d / sqrt(sum(d^2)), 0), c(0, 0, -1))
    }, "")))
}

entity <- function(id, classname, ..., brush = "") {
  kv <- c(classname = classname, ...)
  sprintf('entity\n{\n"id" "%d"\n%s%s}\n', id(),
          paste0('"', names(kv), '" "', kv, '"\n', collapse = ""), brush)
}

# A solid between two level outlines with the same number of corners: ship's bows, funnels.
# Sides that aren't flat are split along whichever diagonal bulges outwards.
loft <- function(id, bottom, top_xy, z0, z1, side, top = side) {
  n <- nrow(bottom)
  stopifnot(n == nrow(top_xy), z1 > z0, all(turns(bottom) > 0), all(turns(top_xy) > 0))
  lo <- function(i) c(bottom[i, ], z0)
  hi <- function(i) c(top_xy[i, ], z1)
  cross <- function(a, b) c(a[2] * b[3] - a[3] * b[2], a[3] * b[1] - a[1] * b[3], a[1] * b[2] - a[2] * b[1])
  walls <- unlist(lapply(seq_len(n), function(i) {
    j <- i %% n + 1
    d <- top_xy[j, ] - top_xy[i, ]
    face <- function(...) side_text(id, list(...), side, c(d / sqrt(sum(d^2)), 0), c(0, 0, -1))
    out <- cross(hi(j) - lo(i), hi(i) - lo(i))
    above <- sum(out * (lo(j) - lo(i))) / sqrt(sum(out^2)) # how far the fourth corner is off the plane of the others
    if (abs(above) < 0.01) face(lo(i), hi(i), hi(j))
    else if (above < 0) c(face(lo(i), hi(i), hi(j)), face(lo(i), hi(j), lo(j)))
    else c(face(lo(i), hi(i), lo(j)), face(hi(i), hi(j), lo(j)))
  }))
  solid_text(id, c(side_text(id, list(hi(3), hi(2), hi(1)), top, c(1, 0, 0), c(0, -1, 0)),
                   side_text(id, list(lo(1), lo(2), lo(3)), side, c(1, 0, 0), c(0, -1, 0)), walls))
}
