# Real-world map data: download once, tidy into editable layers, put in map units.

# The untouched OpenStreetMap reply is kept so builds work offline.
fetch_osm <- function(center, radius_m, raw_path) {
  if (file.exists(raw_path)) return(invisible(raw_path))
  lat <- radius_m / 110990
  lon <- radius_m / (111320 * cos(center[1] * pi / 180))
  box <- paste(sprintf("%.5f", c(center[1] - lat, center[2] - lon, center[1] + lat, center[2] + lon)),
               collapse = ",")
  query <- sprintf("[out:json][timeout:25];way(%s);out tags geom;", box)
  dir.create(dirname(raw_path), showWarnings = FALSE, recursive = TRUE)
  part <- paste0(raw_path, ".part")
  on.exit(unlink(part))
  for (host in c("overpass-api.de", "overpass.kumi.systems")) {
    url <- sprintf("https://%s/api/interpreter?data=%s", host, utils::URLencode(query, reserved = TRUE))
    ok <- tryCatch(utils::download.file(url, part, quiet = TRUE, mode = "wb",
                                        headers = c("User-Agent" = "map-generator/0.1")) == 0,
                   error = function(e) FALSE, warning = function(w) FALSE)
    if (ok && length(jsonlite::read_json(part)$elements)) {
      file.rename(part, raw_path)
      return(invisible(raw_path))
    }
  }
  stop("Could not download map data from OpenStreetMap")
}

# Surveyed bare-earth heights (5 m grid) from Geoscience Australia.
fetch_heights <- function(center, radius_m, raw_path) {
  if (file.exists(raw_path)) return(invisible(raw_path))
  lat <- radius_m / 110990
  lon <- radius_m / (111320 * cos(center[1] * pi / 180))
  url <- sprintf(paste0(
    "https://services.ga.gov.au/gis/services/DEM_LiDAR_5m_2025/MapServer/WCSServer?SERVICE=WCS",
    "&VERSION=1.0.0&REQUEST=GetCoverage&COVERAGE=1&CRS=EPSG:4283&BBOX=%.5f,%.5f,%.5f,%.5f",
    "&WIDTH=%d&HEIGHT=%d&FORMAT=GeoTIFF"),
    center[2] - lon, center[1] - lat, center[2] + lon, center[1] + lat,
    as.integer(2 * radius_m / 5), as.integer(2 * radius_m / 5))
  part <- paste0(raw_path, ".part.tif")
  on.exit(unlink(part))
  utils::download.file(url, part, quiet = TRUE, mode = "wb", headers = c("User-Agent" = "map-generator/0.1"))
  terra::rast(part) # fails here if the server sent an error page instead
  file.copy(part, raw_path)
  invisible(raw_path)
}

# A function giving surveyed height in metres at any park-metre position within
# reach = c(west, south, east, north). The survey is read once onto a 2.5 m grid.
height_lookup <- function(raw_path, center, crs, turn, reach) {
  o <- sf::st_coordinates(sf::st_transform(sf::st_sfc(sf::st_point(rev(center)), crs = 4326), crs))
  a <- turn * pi / 180
  gx <- seq(reach[1] - 5, reach[3] + 5, by = 2.5)
  gy <- seq(reach[2] - 5, reach[4] + 5, by = 2.5)
  xy <- expand.grid(x = gx, y = gy)
  en <- data.frame(e = o[1, 1] + xy$x * cos(a) + xy$y * sin(a), n = o[1, 2] - xy$x * sin(a) + xy$y * cos(a))
  ll <- sf::st_coordinates(sf::st_transform(sf::st_as_sf(en, coords = 1:2, crs = crs), 4283))
  h <- matrix(terra::extract(terra::rast(raw_path), ll, method = "bilinear")[, 1], length(gx))
  if (anyNA(h)) stop("The height data does not cover the whole map")
  function(p) {
    fx <- (p[, 1] - gx[1]) / 2.5
    fy <- (p[, 2] - gy[1]) / 2.5
    i <- floor(fx)
    j <- floor(fy)
    if (any(i < 0 | j < 0 | i > length(gx) - 2 | j > length(gy) - 2)) stop("Height asked for outside the map")
    u <- fx - i
    v <- fy - j
    at <- function(di, dj) h[cbind(i + di + 1, j + dj + 1)]
    (1 - v) * ((1 - u) * at(0, 0) + u * at(1, 0)) + v * ((1 - u) * at(0, 1) + u * at(1, 1))
  }
}

# Sort raw ways into the layers the generator understands. Existing layers are
# never overwritten, so hand edits to the GeoPackage survive.
build_layers <- function(raw_path, gpkg_path, crs) {
  if (file.exists(gpkg_path)) return(invisible(gpkg_path))
  ways <- jsonlite::read_json(raw_path)$elements
  tag <- function(w, k) if (is.null(w$tags[[k]])) "" else w$tags[[k]]
  layer_of <- function(w) {
    if (tag(w, "landuse") == "grass") "grass"
    else if (tag(w, "landuse") == "forest") "woods"
    else if (tag(w, "leisure") == "playground") "playground"
    else if (tag(w, "natural") == "tree_row") "tree_row"
    else if (tag(w, "barrier") == "fence" && tag(w, "fence_type") == "chain_link") "fence"
    else if (tag(w, "highway") %in% c("footway", "cycleway", "steps")) "path"
    else ""
  }
  layers <- vapply(ways, layer_of, "")
  for (l in setdiff(unique(layers), "")) {
    keep <- ways[layers == l]
    geom <- lapply(keep, function(w) {
      xy <- cbind(vapply(w$geometry, `[[`, 0, "lon"), vapply(w$geometry, `[[`, 0, "lat"))
      closed <- nrow(xy) > 3 && all(xy[1, ] == xy[nrow(xy), ])
      if (l %in% c("grass", "woods", "playground") && closed) sf::st_polygon(list(xy))
      else sf::st_linestring(xy)
    })
    x <- sf::st_sf(osm_id = vapply(keep, function(w) format(w$id, scientific = FALSE), ""),
                   name = vapply(keep, tag, "", "name"), surface = vapply(keep, tag, "", "surface"),
                   geometry = sf::st_sfc(geom, crs = 4326))
    sf::st_write(sf::st_transform(x, crs), gpkg_path, layer = l, quiet = TRUE, append = FALSE)
  }
  invisible(gpkg_path)
}

# Metres on the ground -> "park metres": centred on the chosen point, turned so
# the reference screenshot's up is +y.
to_park <- function(geom, center, crs, turn) {
  o <- sf::st_coordinates(sf::st_transform(sf::st_sfc(sf::st_point(rev(center)), crs = 4326), crs))
  a <- turn * pi / 180
  rot <- matrix(c(cos(a), -sin(a), sin(a), cos(a)), 2, 2)
  sf::st_set_crs((sf::st_set_crs(geom, NA) - c(o[1, 1:2])) * rot, NA)
}

# Keep only one geometry type, without a warning when that is all there is.
only <- function(geom, type) {
  parts <- function(g) {
    if (inherits(g, "GEOMETRYCOLLECTION")) unlist(lapply(g, parts), recursive = FALSE)
    else if (inherits(g, "MULTIPOLYGON")) lapply(g, sf::st_polygon)
    else if (inherits(g, "MULTILINESTRING")) lapply(g, sf::st_linestring)
    else list(g)
  }
  all <- unlist(lapply(geom, parts), recursive = FALSE)
  all <- Filter(function(g) inherits(g, type) && !sf::st_is_empty(g), all)
  if (length(all)) sf::st_sfc(all) else sf::st_sfc()
}

# Split any polygon (holes allowed) into convex, whole-unit, anticlockwise pieces.
convex_pieces <- function(geom, min_area = 2) {
  geom <- only(sf::st_make_valid(sf::st_union(geom)), "POLYGON")
  if (!length(geom)) return(list())
  tri <- only(sf::st_triangulate_constrained(geom), "POLYGON")
  out <- lapply(tri, function(p) {
    xy <- unname(round(p[[1]][1:3, 1:2]))
    twice <- turns(xy)[1]
    if (abs(twice) / 2 < min_area) NULL else if (twice < 0) xy[3:1, ] else xy
  })
  Filter(Negate(is.null), out)
}

# Cut an area into a jigsaw with no gaps or overlaps. layers = named list of
# shapes, lowest priority first; anything uncovered is called "rest".
# A grid is cut in too, so the pieces are small enough to follow hills.
# Everything is snapped to a lattice together so neighbours share exact edges.
jigsaw <- function(layers, area, rest, grid = 256, fine = NULL, fine_grid = 128, snap = 4) {
  # Simplified outlines can cross themselves, which would mislabel whole tiles
  layers <- lapply(Filter(length, lapply(layers, function(l) only(sf::st_make_valid(l), "POLYGON"))), sf::st_union)
  outline <- function(g) sf::st_boundary(sf::st_union(g))
  bb <- sf::st_bbox(area)
  cuts <- function(lo, hi) { at <- seq(ceiling(lo / grid) * grid, hi, by = grid); at[at > lo & at < hi] }
  mesh <- sf::st_sfc(c(
    lapply(cuts(bb[["xmin"]], bb[["xmax"]]), function(x) sf::st_linestring(rbind(c(x, bb[["ymin"]]), c(x, bb[["ymax"]])))),
    lapply(cuts(bb[["ymin"]], bb[["ymax"]]), function(y) sf::st_linestring(rbind(c(bb[["xmin"]], y), c(bb[["xmax"]], y))))))
  if (!is.null(fine)) { # smaller pieces where the ground has been shaped by hand
    for (i in seq_along(fine)) for (f in only(fine[[i]], "POLYGON")) {
      by <- fine_grid[i]
      fb <- sf::st_bbox(f)
      mesh <- c(mesh, sf::st_sfc(c(
        lapply(seq(fb[["xmin"]], fb[["xmax"]], by = by), function(x) sf::st_linestring(rbind(c(x, fb[["ymin"]]), c(x, fb[["ymax"]])))),
        lapply(seq(fb[["ymin"]], fb[["ymax"]], by = by), function(y) sf::st_linestring(rbind(c(fb[["xmin"]], y), c(fb[["xmax"]], y)))))))
    }
  }
  lines <- do.call(c, c(list(outline(area), mesh), unname(lapply(layers, outline))))
  # Snapping to whole units can make lines cross again, so join them up once more
  lines <- sf::st_union(sf::st_set_precision(lines, 1 / snap))
  lines <- sf::st_union(sf::st_set_precision(lines, 0))
  tiles <- only(sf::st_polygonize(lines), "POLYGON")
  middle <- sf::st_point_on_surface(tiles)
  kind <- rep(rest, length(tiles))
  for (n in names(layers)) kind[lengths(sf::st_intersects(middle, layers[[n]])) > 0] <- n
  pieces <- lapply(split(seq_along(tiles), kind), function(i) {
    unlist(lapply(i, function(k) convex_pieces(tiles[k])), recursive = FALSE)
  })
  merge_corners(pieces, bb, grid)
}

# Move ground corners that nearly touch onto one shared corner, everywhere at once
# so neighbours still fit. Otherwise vbsp rejects the needle-thin slivers between them.
# Corners on the map edge stay on it, and grid corners win over others.
merge_corners <- function(pieces, bb, grid, within = 8) {
  all <- unique(do.call(rbind, unlist(pieces, recursive = FALSE)))
  edge <- (all[, 1] %in% bb[c("xmin", "xmax")]) + (all[, 2] %in% bb[c("ymin", "ymax")])
  rank <- edge * 10 + (all[, 1] %% grid == 0) + (all[, 2] %% grid == 0)
  all <- all[order(-rank), , drop = FALSE]
  goes_to <- seq_len(nrow(all))
  near <- sf::st_is_within_distance(sf::st_as_sf(data.frame(x = all[, 1], y = all[, 2]), coords = 1:2), dist = within)
  for (i in seq_along(near)) {
    if (goes_to[i] != i) next
    j <- near[[i]]
    j <- j[j > i & goes_to[j] == j]
    goes_to[j] <- i
  }
  key <- function(xy) paste(xy[, 1], xy[, 2])
  keys <- key(all)
  pieces <- lapply(pieces, function(set) {
    moved <- lapply(set, function(p) all[goes_to[match(key(p), keys)], , drop = FALSE])
    Filter(function(p) turns(p)[1] > 4, moved) # collapsed ones have no area left
  })
  swap_slivers(pieces)
}

# Height of the ground as built: flat triangles between the surveyed corners. On
# steep banks this differs from the survey by a metre, enough to leave trees floating.
built_ground <- function(pieces, ground) {
  shape <- sf::st_sfc(lapply(pieces, function(p) sf::st_polygon(list(rbind(p, p[1, ])))))
  tilt <- vapply(pieces, function(p) solve(cbind(p, 1), ground(p)), c(0, 0, 0))
  function(xy) {
    xy <- matrix(xy, ncol = 2)
    hit <- sf::st_intersects(sf::st_as_sf(data.frame(x = xy[, 1], y = xy[, 2]), coords = 1:2), shape)
    i <- vapply(hit, function(h) if (length(h)) h[1] else NA_integer_, 1L)
    z <- tilt[1, i] * xy[, 1] + tilt[2, i] * xy[, 2] + tilt[3, i]
    ifelse(is.na(i), ground(xy), z)
  }
}

# A sliver has one corner almost on its opposite edge. Give its area to the
# neighbour across that edge by splitting the neighbour at that corner.
swap_slivers <- function(pieces, thinnest = 1.5) {
  kind <- rep(names(pieces), lengths(pieces))
  p <- unlist(pieces, recursive = FALSE, use.names = FALSE)
  width <- function(t) turns(t)[1] / max(stats::dist(t))
  side <- function(a, b) paste(a[1], a[2], b[1], b[2])
  for (round in 1:3) {
    thin <- which(vapply(p, width, 0) < thinnest)
    if (!length(thin)) break
    edges <- unlist(lapply(p, function(t) c(side(t[1, ], t[2, ]), side(t[2, ], t[3, ]), side(t[3, ], t[1, ]))))
    drop <- integer()
    for (i in thin) {
      t <- p[[i]]
      e <- which.max(sqrt(rowSums((t[c(2, 3, 1), ] - t)^2)))
      a <- t[e, ]; b <- t[e %% 3 + 1, ]; c <- t[(e + 1) %% 3 + 1, ]
      at <- match(side(b, a), edges)
      if (is.na(at)) next
      j <- (at - 1) %/% 3 + 1
      if (j %in% c(drop, thin)) next
      d <- p[[j]][((at - 1) %% 3 + 2) %% 3 + 1, ]
      new <- list(rbind(a, c, d), rbind(c, b, d))
      if (any(vapply(new, function(n) turns(n)[1], 0) <= 4)) next
      p[[i]] <- unname(new[[1]]); p[[j]] <- unname(new[[2]])
      kind[i] <- kind[j]
      drop <- c(drop, i, j)
    }
  }
  split(p, kind)
}
