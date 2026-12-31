# Run from the repo root: Rscript -e 'testthat::test_file("tests/test-park.R")'
root <- normalizePath(testthat::test_path(".."), "/")
for (f in list.files(file.path(root, "R"), full.names = TRUE)) source(f)
old <- setwd(root) # config paths are relative to the repo
withr::defer(setwd(old), teardown_env())
cfg <- read_layout("config/wyndham_park.yaml")
trees <- Filter(function(p) isTRUE(p$scattered), cfg$props)

at <- function(x, y) { # ground height at a park-metre position
  g <- cfg$geo
  mid <- c(g$crop[1] + g$crop[3], g$crop[2] + g$crop[4]) / 2
  cfg$ground((c(x, y) - mid) * 39.37 * g$scale)
}

area <- function(xy) {
  n <- nrow(xy)
  j <- c(2:n, 1)
  sum(xy[, 1] * xy[j, 2] - xy[j, 1] * xy[, 2]) / 2
}

test_that("splitting keeps the area, handles holes and gives convex pieces", {
  ring <- function(r) rbind(c(-r, -r), c(r, -r), c(r, r), c(-r, r), c(-r, -r))
  l_shape <- rbind(c(0, 0), c(400, 0), c(400, 200), c(200, 200), c(200, 400), c(0, 400), c(0, 0)) + 2000
  shape <- sf::st_sfc(sf::st_polygon(list(ring(500), ring(200))), sf::st_polygon(list(l_shape)))
  pieces <- convex_pieces(shape)
  expect_true(all(vapply(pieces, function(xy) all(turns(xy) > 0), NA)))
  expect_equal(sum(vapply(pieces, area, 0)), 1000^2 - 400^2 + 120000)
})

test_that("ground pieces cover the whole map with no gaps or overlaps", {
  size <- c(cfg$width, cfg$depth) + 2 * cfg$margin
  pieces <- unlist(lapply(cfg$surfaces, `[[`, "pieces"), recursive = FALSE)
  covered <- sum(vapply(pieces, area, 0))
  expect_equal(covered / prod(size), 1, tolerance = 1e-5)
  expect_true(all(c("ground", "lawn", "mulch", "track", "path", "play", "site") %in%
                    vapply(cfg$surfaces, `[[`, "", "kind")))
  # Equal areas could hide a gap balanced by an overlap, so check the union too
  shape <- sf::st_sfc(lapply(pieces, function(p) sf::st_polygon(list(rbind(p, p[1, ])))))
  expect_equal(as.numeric(sf::st_area(sf::st_union(shape))) / prod(size), 1, tolerance = 1e-5)
})

test_that("every ramp face points outwards", {
  for (turn in c(0, 40, 200)) {
    xy <- rect_xy(c(0, 0, 96, 120), turn)
    s <- wedge(new_ids(), xy, 0, 48, "x")
    planes <- regmatches(s, gregexpr('"plane" "[^"]+"', s))[[1]]
    expect_length(planes, 5)
    # Centroid of the triangular cross-section swept across the ramp
    mid <- c(colMeans(xy[1:2, ]) / 3 + colMeans(xy[3:4, ]) * 2 / 3, 16)
    for (p in planes) {
      p <- matrix(as.numeric(regmatches(p, gregexpr("-?[0-9.]+", p))[[1]]), 3, byrow = TRUE)
      a <- p[1, ] - p[2, ]; b <- p[3, ] - p[2, ]
      n <- c(a[2]*b[3] - a[3]*b[2], a[3]*b[1] - a[1]*b[3], a[1]*b[2] - a[2]*b[1])
      expect_gt(sum(n * (p[1, ] - mid)), 0)
    }
  }
})

test_that("park layout is valid, and both teams can reach both bomb sites", {
  expect_identical(check_layout(cfg), character())
  s <- route_report(cfg)$seconds
  expect_identical(dimnames(s), list(c("ct", "t"), c("A", "B")))
  expect_true(all(is.finite(s)))
})

test_that("it is a bomb map with its sites and spawns in place", {
  vmf <- layout_to_vmf(cfg)
  count <- function(x) lengths(regmatches(vmf, gregexpr(x, vmf, fixed = TRUE)))
  expect_match(cfg$name, "^de_")
  expect_equal(count('"func_bomb_target"'), 2)
  expect_equal(count('"hostage_entity"') + count('"func_hostage_rescue"'), 0)
  expect_equal(count('"info_player_terrorist"'), 16)
  expect_equal(count('"info_player_counterterrorist"'), 16)
  park <- function(xy) xy / (39.37 * cfg$geo$scale) + c(10.5, 36.5)
  near <- function(xy, x, y) expect_lt(sqrt(sum((park(xy) - c(x, y))^2)), 5)
  sp <- cfg$spawn_points
  near(colMeans(sp[sp$team == "t", c("x", "y")]), 71, 25)
  near(colMeans(sp[sp$team == "ct", c("x", "y")]), -21.6, 60.5)
  mid <- function(r) c(mean(r[c(1, 3)]), mean(r[c(2, 4)]))
  near(mid(cfg$bomb_sites[[1]]$rect), -4.5, -34.5)
  near(mid(cfg$bomb_sites[[2]]$rect), 16.7, 139.4)
})

test_that("the defenders reach both sites first, by a little, and nobody sees the enemy at the start", {
  s <- route_report(cfg)$seconds
  lead <- s["t", ] - s["ct", ]
  expect_true(all(lead > 1.5 & lead < 4))
  expect_lt(diff(range(s["t", ])), 4) # neither site is the obvious one to attack
  sp <- cfg$spawn_points
  ts <- as.matrix(sp[sp$team == "t", c("x", "y", "z")]) + rep(c(0, 0, 50), each = 16)
  for (i in which(sp$team == "ct")) expect_false(any(in_view(cfg, c(sp$x[i], sp$y[i], sp$z[i] + 60), ts)))
})

test_that("the hedges hide the whole T start from the CTs' hill", {
  sp <- cfg$spawn_points[cfg$spawn_points$team == "t", ]
  heads <- cbind(sp$x, sp$y, sp$z + 64)
  mid <- c(cfg$geo$crop[1] + cfg$geo$crop[3], cfg$geo$crop[2] + cfg$geo$crop[4]) / 2
  hill <- as.matrix(expand.grid(x = c(-31, -22, -13, -7), y = seq(15, 105, 10)))
  eyes <- sweep(hill, 2, mid) * 39.37 * cfg$geo$scale
  up <- cfg$surface(eyes) + 64
  seen <- vapply(seq_len(nrow(eyes)), function(i) any(in_view(cfg, c(eyes[i, ], up[i]), heads)), TRUE)
  expect_false(any(seen), info = paste(hill[seen, 1], hill[seen, 2], collapse = "; "))
})

test_that("bomb site A is close to level, and open enough to plant in", {
  r <- cfg$bomb_sites[[1]]$rect
  xy <- as.matrix(expand.grid(seq(r[1] + 2, r[3] - 2, length.out = 15), seq(r[2] + 2, r[4] - 2, length.out = 15)))
  z <- cfg$surface(xy)
  expect_lt(diff(range(z)), 32)
  solid <- sf::st_union(sf::st_sfc(lapply(Filter(function(b) b$low < 72 && b$high > 18, cfg$blocks), function(b) sf::st_polygon(list(rbind(b$xy, b$xy[1, ]))))))
  free <- as.numeric(sf::st_distance(sf::st_as_sf(as.data.frame(xy), coords = 1:2), solid)) > 16
  expect_gt(mean(free), 0.6)
})

test_that("bomb site B is a level top beside the bridge, reached by jumps and by the broken railing", {
  b <- Filter(function(s) s$name == "B", cfg$bomb_sites)[[1]]
  floor <- b$z0 + 6
  deck <- at(-27, 168)
  expect_gt(deck - floor, 58)  # one way: down from the bridge, never back up
  expect_lt(deck - floor, 120) # and no injury from the drop
  expect_lt(b$z1, deck)        # nobody plants from the bridge
  steps <- Filter(function(p) isTRUE(p$jump), cfg$blocks)
  expect_true(all(abs(diff(sort(unique(round(vapply(steps, `[[`, 0, "z1"), 2)))) - 38) < 0.1))
  # Nothing sticks up through the floor, and no girder is low enough to walk under
  site <- sf::st_union(sf::st_sfc(lapply(b$parts, function(p) sf::st_polygon(list(rbind(p, p[1, ]))))))
  for (m in Filter(function(m) m$kind == "thicket", cfg$blocks)) {
    if (as.numeric(sf::st_distance(sf::st_polygon(list(rbind(m$xy, m$xy[1, ]))), site)) == 0) expect_lt(m$z1, floor)
  }
  # Overlapping mounds never share a top height, which would flicker
  hedge <- Filter(function(m) m$kind == "thicket" && mean(m$xy[, 2]) > 2000, cfg$blocks)
  shape <- lapply(hedge, function(m) sf::st_polygon(list(rbind(m$xy, m$xy[1, ]))))
  for (i in seq_along(hedge)) for (j in seq_len(i - 1)) {
    if (as.numeric(sf::st_distance(shape[[i]], shape[[j]])) == 0) expect_gt(abs(hedge[[i]]$z1 - hedge[[j]]$z1), 0.4)
  }
  # The railing beside the site has a gap wide enough to walk through
  gap <- sf::st_point((c(17.3, 134.5) - c(10.5, 36.5)) * 39.37 * cfg$geo$scale)
  rail <- Filter(function(p) p$kind == "bridge" && p$z0 > deck + 10 && p$z1 < deck + 50, cfg$blocks)
  d <- vapply(rail, function(p) as.numeric(sf::st_distance(gap, sf::st_polygon(list(rbind(p$xy, p$xy[1, ]))))), 0)
  expect_gt(min(d), 40)
  expect_lt(min(d), 60)
})

test_that("the fence extension closes the way behind the maintenance building", {
  fences <- Filter(function(p) isTRUE(p$fence) && p$radius == 67, cfg$props)
  expect_length(fences, 1)
  p <- fences[[1]]
  a <- (p$angle + 90) * pi / 180
  ends <- rbind(p$at[1:2] - 67 * c(cos(a), sin(a)), p$at[1:2] + 67 * c(cos(a), sin(a)))
  ends <- ends[order(ends[, 1]), ]
  wall <- Filter(function(b) b$name == "maintenance" && b$low < 72, cfg$blocks)
  near <- min(vapply(wall, function(b) as.numeric(sf::st_distance(sf::st_point(ends[2, ]), sf::st_polygon(list(rbind(b$xy, b$xy[1, ]))))), 0))
  expect_lt(near, 8)
  others <- Filter(function(q) isTRUE(q$fence) && q$radius == 130, cfg$props)
  near <- min(vapply(others, function(q) {
    w <- (q$angle + 90) * pi / 180
    l <- sf::st_linestring(rbind(q$at[1:2] - 130 * c(cos(w), sin(w)), q$at[1:2] + 130 * c(cos(w), sin(w))))
    as.numeric(sf::st_distance(sf::st_point(ends[1, ]), l))
  }, 0))
  expect_lt(near, 8)
})

test_that("trees stay off paths, spawns and the bomb sites", {
  solid <- Filter(function(p) p$solid != 0, trees)
  expect_gt(length(solid), 60)
  xy <- t(vapply(solid, function(p) p$at[1:2], c(0, 0)))
  hit <- function(r) any(xy[, 1] > r[1] & xy[, 1] < r[3] & xy[, 2] > r[2] & xy[, 2] < r[4])
  for (r in c(cfg$buy_zones, lapply(cfg$bomb_sites, `[[`, "rect"))) expect_false(hit(r))
  playable <- abs(xy[, 1]) < cfg$width / 2 & abs(xy[, 2]) < cfg$depth / 2
  pts <- sf::st_as_sf(as.data.frame(xy[playable, ]), coords = 1:2)
  paths <- Filter(function(s) s$material %in% unlist(cfg$materials[c("path", "track")]), cfg$surfaces)
  expect_length(paths, 2)
  for (s in paths) {
    shape <- sf::st_sfc(lapply(s$pieces, function(p) sf::st_polygon(list(rbind(p, p[1, ])))))
    expect_false(any(lengths(sf::st_intersects(pts, shape)) > 0))
  }
})

test_that("the same config gives the same map", {
  expect_identical(layout_to_vmf(read_layout("config/wyndham_park.yaml")), layout_to_vmf(cfg))
})

test_that("features can be switched off and typos are rejected", {
  raw <- yaml::read_yaml("config/wyndham_park.yaml")
  raw$fence$enabled <- FALSE
  raw$playground[[1]]$enabled <- FALSE
  off <- read_park(raw)
  is_fence <- function(p) isTRUE(p$fence)
  expect_gt(length(Filter(is_fence, cfg$props)), 10)
  expect_length(Filter(is_fence, off$props), 0)
  expect_true("castle" %in% vapply(cfg$blocks, `[[`, "", "name"))
  expect_false("castle" %in% vapply(off$blocks, `[[`, "", "name"))
  raw$obstacles[[1]]$hieght <- 5
  expect_error(read_park(raw), "hieght")
})

test_that("the hills match the real place", {
  north_path <- mean(vapply(seq(-90, 130, 20), function(y) at(-26, y), 0))
  lawn <- at(18, 70)
  expect_gt(north_path - lawn, 150)               # about 5 m up to the high path
  expect_gt(at(-5, -90), lawn + 60)               # rises towards the west end
  expect_gt(at(-20, 10), at(8, 10) + 60)          # playground falls to the south-east
  expect_lte(min(at(13, 172), at(20, 172)), lawn) # the train is on some of the lowest ground
})

test_that("all playable ground is gentle enough to walk on", {
  steep <- unlist(lapply(cfg$surfaces, function(s) vapply(s$pieces, function(xy) {
    if (any(t(abs(xy)) > c(cfg$width, cfg$depth) / 2) ) return(0)
    slope <- solve(cbind(xy, 1), cfg$ground(xy))[1:2]
    slope <- sqrt(sum(slope^2))
    # Needle-thin slivers can be steep, but only matter if too high to step over
    width <- 2 * area(xy) / max(dist(xy))
    if (slope * width <= 18) 0 else slope
  }, 0)))
  expect_lt(max(steep), 1) # the game lets players walk up to about 45 degrees
})

test_that("spawns are above the ground and players fit under the bridge", {
  sp <- cfg$spawn_points
  expect_true(all(sp$z > cfg$ground(cbind(sp$x, sp$y))))
  expect_true(all(sp$z < cfg$ground(cbind(sp$x, sp$y)) + 40))
  bridge <- Filter(function(b) b$name == "bridge", cfg$blocks)
  deck <- max(vapply(Filter(function(b) b$z1 - b$z0 == 12, bridge), `[[`, 0, "z1"))
  expect_equal(deck, at(-27, 168), tolerance = 0.01)
  expect_gt(deck - 48 - at(5, 142), 90)
  stairs <- Filter(function(b) b$name == "stairs", cfg$blocks)
  expect_gt(length(stairs), 10)
  foot <- stairs[[length(stairs)]]
  expect_lt(foot$high, 18) # last step is within one stride of the ground
})

test_that("every playground level and crawl space can be reached", {
  r <- climb_report(cfg)
  expect_gt(nrow(r), 48)
  expect_identical(r$place[!r$reachable], character())
  # Crawl spaces must force a crouch: 45 to 61 of headroom
  crawl <- r$headroom[grepl("crawl|warren.*maze|tunnel", r$place)]
  expect_true(all(crawl >= 45 & crawl < 62))
  expect_true(all(r$headroom[grepl("deck|hut|turret|lookout|top|underneath", r$place)] >= 62))
})

test_that("the climb check notices missing stairs and ladders", {
  broken <- cfg
  no_ladder <- cfg
  no_ladder$blocks <- Filter(function(b) b$kind != "ladder", cfg$blocks)
  r <- climb_report(no_ladder)
  expect_setequal(r$place[!r$reachable], c("castle lookout", "carriage 1 roof", "carriage 2 roof", "bridge end, up the ladder"))
  # Without the frame's stairs its top is out of reach
  broken$blocks <- Filter(function(b) !(b$name == "gym frame" && b$z0 == 0 && b$high < 72), cfg$blocks)
  r <- climb_report(broken)
  expect_true("gym frame top" %in% r$place[!r$reachable])
})

test_that("nothing invisible limits play, and the edge is fenced all round", {
  expect_no_match(layout_to_vmf(cfg), "toolsplayerclip")
  edge <- Filter(function(b) b$kind == "edge", cfg$blocks)
  len <- sum(vapply(edge, function(b) max(dist(b$xy)), 0))
  expect_gt(len, 2 * (cfg$width + cfg$depth) - 100)
  expect_true(all(vapply(edge, function(b) b$z1 - max(cfg$ground(b$xy)), 0) > 100))
  expect_true("end wall" %in% vapply(cfg$blocks, `[[`, "", "name"))
})

test_that("the south path is clear from the bridge to the west end, and the thicket is solid", {
  k <- 39.37 * cfg$geo$scale
  mid <- c(cfg$geo$crop[1] + cfg$geo$crop[3], cfg$geo$crop[2] + cfg$geo$crop[4]) / 2
  # The nature walk and Ken's side trails, sampled every few steps
  walk <- rbind(c(43, 100), c(47, 96), c(53, 86), c(57, 74), c(57, 48), c(51, 25), c(49, 18), c(48, 11), c(50, 6),
                c(54, 1), c(66, 1), c(68, -3), c(69, -10), c(60, -59), c(59, -62), c(54, -65), c(45, -76), c(42, -87))
  lines <- c(list(walk), lapply(c(cfg$thicket$trails, cfg$extra_tracks), function(t) do.call(rbind, lapply(t, unlist))))
  mounds <- Filter(function(b) b$kind == "thicket", cfg$blocks)
  expect_gt(length(mounds), 40)
  shape <- sf::st_union(sf::st_sfc(lapply(mounds, function(b) sf::st_polygon(list(rbind(b$xy, b$xy[1, ]))))))
  solid <- Filter(function(p) p$solid != 0 && !isTRUE(p$fence), cfg$props)
  trunks <- sf::st_union(sf::st_sfc(lapply(solid, function(p) sf::st_buffer(sf::st_point(p$at[1:2]), p$radius))))
  for (l in lines) {
    route <- sf::st_sfc(sf::st_linestring(sweep(l, 2, mid) * k))
    expect_gt(as.numeric(sf::st_distance(route, shape)), 30)
    expect_gt(as.numeric(sf::st_distance(route, trunks)), 16)
  }
  expect_true(all(vapply(mounds, `[[`, 0, "high") > 66)) # too tall to jump onto
})

test_that("paths are not broken up by mislabelled ground", {
  labelled <- function(kind) {
    s <- Filter(function(s) s$kind == kind, cfg$surfaces)[[1]]
    sf::st_union(sf::st_sfc(lapply(s$pieces, function(p) sf::st_polygon(list(rbind(p, p[1, ]))))))
  }
  path <- labelled("path")
  for (p in list(c(39, 55), c(30.5, 36.7), c(14, -25), c(-26, 44), c(5, 104))) { # points on real paths
    k <- 39.37 * cfg$geo$scale
    mid <- c(cfg$geo$crop[1] + cfg$geo$crop[3], cfg$geo$crop[2] + cfg$geo$crop[4]) / 2
    expect_lt(as.numeric(sf::st_distance(sf::st_point((p - mid) * k), path)), 1)
  }
})

test_that("the walkway Ken removed is gone and the main path beside it is whole", {
  k <- 39.37 * cfg$geo$scale
  mid <- c(cfg$geo$crop[1] + cfg$geo$crop[3], cfg$geo$crop[2] + cfg$geo$crop[4]) / 2
  s <- Filter(function(s) s$kind == "path", cfg$surfaces)[[1]]
  path <- sf::st_union(sf::st_sfc(lapply(s$pieces, function(p) sf::st_polygon(list(rbind(p, p[1, ]))))))
  away <- function(x, y) as.numeric(sf::st_distance(sf::st_point((c(x, y) - mid) * k), path))
  for (y in c(40, 60, 80, 100)) expect_gt(away(-19, y), 40)
  for (y in c(30, 50, 70, 90)) expect_lt(away(-26, y), 1)
})

test_that("ground has no gaps and no needle-thin pieces", {
  p <- unlist(lapply(cfg$surfaces, `[[`, "pieces"), recursive = FALSE)
  area <- vapply(p, function(xy) turns(xy)[1] / 2, 0)
  longest <- vapply(p, function(xy) max(dist(xy)), 0)
  # vbsp rejects long needles (1 by 256 failed); the build itself checks that
  # every piece survived, so a few short thin ones are fine
  thin <- 2 * area / longest < 1.1
  expect_lt(sum(thin), 5)
  expect_true(all(longest[thin] < 100))
  expect_equal(sum(area), cfg$width * cfg$depth, tolerance = 1e-5)
})

test_that("the north buildings stand between the two paths and leave both open", {
  s <- Filter(function(s) s$kind == "path", cfg$surfaces)[[1]]
  path <- sf::st_union(sf::st_sfc(lapply(s$pieces, function(p) sf::st_polygon(list(rbind(p, p[1, ]))))))
  for (n in c("east toilets", "maintenance", "west toilets", "south-west maintenance")) {
    parts <- Filter(function(b) b$name == n && b$low < 72, cfg$blocks) # the eaves may overhang
    expect_gt(length(parts), 10)
    shape <- sf::st_union(sf::st_sfc(lapply(parts, function(b) sf::st_polygon(list(rbind(b$xy, b$xy[1, ]))))))
    covered <- sf::st_area(sf::st_intersection(shape, path))
    expect_lt(sum(as.numeric(covered)), 0.04 * as.numeric(sf::st_area(shape)))
  }
  expect_match(layout_to_vmf(cfg), "decals/offrestrooms")
  expect_length(cfg$lights, 4)
  expect_true("materials/decals/nosuch.vmt" %in% missing_assets('"texture" "decals/nosuch"\n"material" "x"\n"model" "y"\n"skyname" "z"'))
})

test_that("no tree floats: every trunk reaches the ground as built", {
  plants <- Filter(function(p) isTRUE(p$scattered) || isTRUE(p$gum), cfg$props)
  plants <- Filter(function(p) p$solid != 0, plants) # bushes sit on thickets too
  expect_gt(length(plants), 150)
  for (a in c(0, 1, 2, 3) * pi / 2) {
    xy <- t(vapply(plants, function(p) p$at[1:2] + 12 * c(cos(a), sin(a)), c(0, 0)))
    expect_lt(max(vapply(plants, function(p) p$at[3], 0) - cfg$surface(xy)), 2)
  }
})

test_that("Ken's gum trees are all there and off the paths", {
  gums <- Filter(function(p) isTRUE(p$gum), cfg$props)
  expect_length(gums, 17)
  s <- Filter(function(s) s$kind %in% c("path", "track"), cfg$surfaces)
  walk <- sf::st_union(sf::st_sfc(lapply(unlist(lapply(s, `[[`, "pieces"), recursive = FALSE),
                                         function(p) sf::st_polygon(list(rbind(p, p[1, ]))))))
  for (g in gums) expect_gt(as.numeric(sf::st_distance(sf::st_point(g$at[1:2]), walk)), 12)
})

test_that("the hill steps are climbable, level across and never buried", {
  steps <- Filter(function(b) b$name == "hill steps", cfg$blocks)
  expect_gt(length(steps), 12)
  tops <- vapply(steps, `[[`, 0, "z1")
  expect_true(all(diff(tops) <= 0 & diff(tops) >= -18))
  for (b in steps) expect_gte(b$z1 + 0.01, max(cfg$surface(rbind(b$xy, colMeans(b$xy)))) - 3)
  bottom <- steps[[length(steps)]]
  expect_lt(bottom$z1 - min(cfg$surface(bottom$xy)), 18)
})

test_that("the hedge and site B fill the drawn area under the bridge without touching it", {
  k <- 39.37 * cfg$geo$scale
  mid <- c(cfg$geo$crop[1] + cfg$geo$crop[3], cfg$geo$crop[2] + cfg$geo$crop[4]) / 2
  drawn <- sweep(do.call(rbind, lapply(cfg$hedges[[1]]$area, unlist)), 2, mid) * k
  drawn <- sf::st_polygon(list(rbind(drawn, drawn[1, ])))
  mounds <- Filter(function(b) b$kind == "thicket" || isTRUE(b$jump), cfg$blocks)
  shape <- lapply(mounds, function(b) sf::st_polygon(list(rbind(b$xy, b$xy[1, ]))))
  here <- lengths(sf::st_intersects(sf::st_sfc(shape), sf::st_sfc(drawn))) > 0
  expect_gt(as.numeric(sf::st_area(sf::st_intersection(sf::st_union(sf::st_sfc(shape[here])), drawn))) /
              as.numeric(sf::st_area(drawn)), 0.7) # it stops short of the paths
  tall <- vapply(mounds[here], `[[`, 0, "z1")
  expect_true(all(tall > 85 & tall < 232))
})

test_that("nobody can squeeze past the two south thickets except along the path", {
  k <- 39.37 * cfg$geo$scale
  mid <- c(cfg$geo$crop[1] + cfg$geo$crop[3], cfg$geo$crop[2] + cfg$geo$crop[4]) / 2
  shapes <- function(x) sf::st_union(sf::st_sfc(lapply(x, function(p) sf::st_polygon(list(rbind(p, p[1, ]))))))
  mounds <- Filter(function(b) b$kind == "thicket", cfg$blocks)
  walk <- shapes(unlist(lapply(Filter(function(s) s$kind == "track", cfg$surfaces), `[[`, "pieces"), recursive = FALSE))
  for (h in cfg$hedges[2:3]) {
    area <- sweep(do.call(rbind, lapply(h$area, unlist)), 2, mid) * k
    y <- range(area[, 2])
    # Where a crouching player's middle could be, away from the path, out to the map's edge
    band <- sf::st_as_sfc(sf::st_bbox(c(xmin = min(area[, 1]), xmax = cfg$width / 2, ymin = y[1] - 60, ymax = y[2] + 60)))
    free <- sf::st_difference(band, sf::st_union(sf::st_buffer(shapes(lapply(mounds, `[[`, "xy")), 15), sf::st_buffer(walk, 60)))
    free <- sf::st_cast(sf::st_cast(free, "MULTIPOLYGON"), "POLYGON")
    through <- vapply(free, function(p) {
      b <- sf::st_bbox(p)
      b[["ymin"]] < y[1] - 50 && b[["ymax"]] > y[2] + 50
    }, TRUE)
    expect_false(any(through))
    here <- Filter(function(b) all(colMeans(b$xy) > c(min(area[, 1]), y[1]) & colMeans(b$xy) < c(max(area[, 1]), y[2])), mounds)
    expect_gt(length(here), 10)
    # Too tall to jump onto, even from the uphill side
    expect_true(all(vapply(here, function(b) b$z1 - max(cfg$surface(b$xy)), 0) > 66))
    expect_lt(max(vapply(here, function(b) max(b$xy[, 1]), 0)), cfg$width / 2 + 16)
  }
})

test_that("the bridge has a hole a player fits through, with a ladder to the ground", {
  ladder <- Filter(function(b) b$kind == "ladder" && b$name == "bridge ladder", cfg$blocks)
  expect_length(ladder, 1)
  deck <- cfg$ground(c(-27 - 10.5, 168 - 36.5) * 39.37 * cfg$geo$scale)
  expect_gt(ladder[[1]]$z1, deck)
  expect_lt(ladder[[1]]$z0, cfg$ground(colMeans(ladder[[1]]$xy)) + 2)
  p <- sf::st_point((c(70.2, 98) - c(10.5, 36.5)) * 39.37 * cfg$geo$scale)
  slabs <- Filter(function(b) b$kind == "bridge" && b$z1 > deck - 2 && b$z0 < deck, cfg$blocks)
  gap <- min(vapply(slabs, function(b) as.numeric(sf::st_distance(p, sf::st_polygon(list(rbind(b$xy, b$xy[1, ]))))), 0))
  expect_gt(gap, 20)
})
