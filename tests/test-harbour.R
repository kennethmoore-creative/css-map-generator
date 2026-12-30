library(testthat)
root <- normalizePath(if (file.exists("config")) "." else "..", "/")
for (f in list.files(file.path(root, "R"), full.names = TRUE)) source(f)
file <- file.path(root, "config/wyndham_harbour.yaml")
cfg <- read_layout(file)

# Config coordinates to map coordinates, and pier measurements to config coordinates
on_map <- function(xy) sweep(xy, 2, unlist(cfg$middle))
pier <- function(xy) {
  a <- cfg$frames$pier$angle * pi / 180
  sweep(xy %*% rbind(c(cos(a), sin(a)), c(-sin(a), cos(a))), 2, unlist(cfg$frames$pier$at), "+")
}
box <- function(x0, y0, x1, y1) cbind(c(x0, x1, x1, x0), c(y0, y0, y1, y1))
# The same map with roadblocks (anticlockwise outlines in config coordinates)
closed <- function(...) {
  shut <- cfg
  shut$blocks <- c(cfg$blocks, lapply(list(...), function(xy) {
    list(kind = "play", name = "roadblock", xy = on_map(xy), low = 0, high = 100, z0 = 0, z1 = 100)
  }))
  route_report(shut)$seconds
}
open <- route_report(cfg)

test_that("the layout is valid", expect_length(check_layout(cfg), 0))

test_that("bombs can be planted, and the defenders get there first but not by much", {
  expect_true(all(is.finite(open$seconds)))
  lead <- open$seconds["t", ] - open$seconds["ct", ]
  expect_true(all(lead > 1 & lead < 8))
  expect_lt(open$longest_view_m, 190) # across the open water
})

test_that("the breakwater bridge is a second way to the pier", {
  neck <- pier(box(150, -400, 200, 1100))
  small_gangway <- box(-430, -870, -350, -740)
  long_jetty <- box(-330, -1950, -270, -1700)
  bridge <- box(660, -3220, 870, -3140)
  only_bridge <- closed(neck, small_gangway, long_jetty)
  expect_true(all(is.finite(only_bridge[, "B"])))
  expect_gt(only_bridge["ct", "B"], open$seconds["ct", "B"])
  expect_true(all(is.infinite(closed(neck, small_gangway, long_jetty, bridge)[, "B"])))
})

test_that("both teams have more than one way through the houses", {
  slower <- function(team, site, block) closed(block)[team, site] / open$seconds[team, site]
  expect_lt(slower("t", "A", box(-1850, -1050, -1590, -950)), 1.25)  # Duncans Road shut
  expect_lt(slower("t", "A", box(-1230, -1050, -1060, -950)), 1.25)  # Slipway Road shut
  expect_lt(slower("ct", "A", box(150, 1650, 350, 1900)), 1.25)      # Starboard Way shut
  expect_lt(slower("ct", "A", box(-300, 2150, -100, 2400)), 1.25)    # Masthead Way shut
})

test_that("raised, enclosed and floating spots can all be reached", {
  reached <- climb_report(cfg)
  expect_gte(nrow(reached), 18)
  expect_true(all(reached$reachable))
})

test_that("the same config gives the same map, from stock parts, with no invisible barriers", {
  vmf <- layout_to_vmf(cfg)
  expect_identical(vmf, layout_to_vmf(read_layout(file)))
  expect_length(missing_assets(vmf), 0)
  count <- function(what) sum(gregexpr(what, paste(vmf, collapse = "\n"), fixed = TRUE)[[1]] > 0)
  expect_equal(count("\"func_bomb_target\""), 2)
  expect_equal(count("\"info_player_terrorist\""), sum(cfg$spawn_points$team == "t"))
  expect_equal(count("\"info_player_counterterrorist\""), sum(cfg$spawn_points$team == "ct"))
  expect_false(grepl("toolsplayerclip", paste(vmf, collapse = ""), ignore.case = TRUE))
})

test_that("cars on the pier are parked in the bays, clear of both lanes and the gangways", {
  a <- cfg$frames$pier$angle * pi / 180
  cars <- Filter(function(p) grepl("car_nuke|van", p$model), cfg$props)
  at <- t(vapply(cars, function(p) p$at[1:2], c(0, 0)))
  at <- sweep(at, 2, unlist(cfg$middle), "+")
  at <- sweep(at, 2, unlist(cfg$frames$pier$at)) %*% rbind(c(cos(a), -sin(a)), c(sin(a), cos(a))) # along, across
  on <- at[at[, 1] > 0 & at[, 1] < 2230 & abs(at[, 2]) < 270, , drop = FALSE]
  expect_gt(nrow(on), 5)
  expect_true(all(on[, 2] < -150))
  gangways <- c(450, 1000, 1550)
  expect_true(all(abs(outer(on[, 1], gangways, "-")) > 46 + 42))
})

test_that("a rail runs along the marina, low enough to jump, open only at the gangways", {
  rails <- Filter(function(b) b$name == "railing", cfg$blocks)
  expect_true(all(vapply(rails, `[[`, 0, "high") <= 40))
  top <- Filter(function(b) b$high > 34 && b$low > 30, rails)
  solid <- sf::st_buffer(sf::st_union(sf::st_sfc(lapply(top, function(b) sf::st_polygon(list(rbind(b$xy, b$xy[1, ])))))), 6)
  line <- offset_line(on_map(do.call(rbind, lapply(cfg$railings[[1]]$points, unlist))), -5)
  at <- do.call(rbind, lapply(seq_len(nrow(line) - 1), function(i) {
    t <- seq(0, 1, length.out = ceiling(sqrt(sum((line[i + 1, ] - line[i, ])^2)) / 10))
    cbind(line[i, 1] + t * (line[i + 1, 1] - line[i, 1]), line[i, 2] + t * (line[i + 1, 2] - line[i, 2]))
  }))
  open <- lengths(sf::st_intersects(sf::st_as_sf(data.frame(x = at[, 1], y = at[, 2]), coords = 1:2), solid)) == 0
  gates <- on_map(rbind(pier(cbind(c(450, 1000, 1550), -286)), c(-456, -806), c(-722, -1755)))
  near <- apply(at, 1, function(p) which.min(colSums((t(gates) - p)^2)))
  far <- sqrt(rowSums((at - gates[near, ])^2))
  expect_true(all(far[open] < 62))
  expect_true(all(seq_len(nrow(gates)) %in% near[open])) # every gangway has its opening
})

test_that("every room can be walked into, and the cafe has its upper floors on top, not in the air", {
  r <- climb_report(cfg)
  rooms <- grepl("inside$", r$place)
  expect_equal(sum(rooms), sum(vapply(cfg$fittings, function(f) f$type == "hall", NA)))
  expect_true(all(r$reachable[rooms]))
  cafe <- Filter(function(b) b$name == "cafe", cfg$blocks)
  expect_equal(max(vapply(cafe, `[[`, 0, "high")), 366, tolerance = 0.05)
})

test_that("the lookout roof has low cover you can duck behind", {
  low <- Filter(function(b) b$name %in% c("lookout", "apartments") && b$low == 484, cfg$blocks)
  expect_equal(length(low), 12)
  expect_true(all(vapply(low, `[[`, 0, "high") - 484 == 46)) # ducking is 45, standing eyes 64
})

test_that("the lookout roof is reached by its ladder and no other way", {
  roof <- function(c) { r <- climb_report(c); r$reachable[r$place == "lookout roof"] }
  shut <- cfg
  shut$blocks <- Filter(function(b) b$kind != "ladder", cfg$blocks)
  expect_true(roof(cfg)); expect_false(roof(shut))
})

test_that("nobody on the lookout roof can see the T start, even by jumping", {
  roofs <- Filter(function(b) b$kind != "ladder" && b$name %in% c("lookout", "apartments") && b$high %in% c(366, 484), cfg$blocks)
  eyes <- do.call(rbind, lapply(roofs, function(b) cbind(rbind(b$xy, colMeans(b$xy)), b$z1 + 64)))
  eyes <- rbind(eyes, sweep(eyes, 2, c(0, 0, 56), "+"))
  t <- cfg$spawn_points[cfg$spawn_points$team == "t", ]
  seen <- apply(eyes, 1, function(e) any(in_view(cfg, e, cbind(t$x, t$y, cfg$land_level + 72))))
  expect_gt(length(seen), 30)
  expect_false(any(seen))
})

test_that("boats have a clear channel between the breakwaters and under the bridge", {
  course <- on_map(rbind(c(1720, -2600), c(1230, -2790), c(960, -3100), c(850, -3178), c(680, -3178), c(560, -3130), c(330, -2900)))
  channel <- sf::st_buffer(sf::st_sfc(sf::st_linestring(course)), 60) # a moored boat is about 60 wide
  shape <- function(xy) sf::st_polygon(list(rbind(xy, xy[1, ])))
  low <- Filter(function(b) b$z0 < cfg$water$level + 90 && b$z1 > cfg$water$level - 60, cfg$blocks)
  hit <- lengths(sf::st_intersects(sf::st_sfc(lapply(low, function(b) shape(b$xy))), channel)) > 0
  expect_equal(unique(vapply(low[hit], `[[`, "", "name")), character(0))
  rocks <- Filter(function(p) grepl("rockgranite", p$model), cfg$props)
  at <- sf::st_as_sf(as.data.frame(t(vapply(rocks, function(p) p$at[1:2], c(0, 0)))), coords = 1:2)
  expect_true(all(as.numeric(sf::st_distance(at, channel)) > 60))
})

test_that("a car can drive from Quay Boulevard to the end of the pier", {
  way <- on_map(rbind(c(-500, 645), c(-60, 570), c(110, 500), c(215, 350), pier(cbind(c(60, 300, 2150), c(-50, -55, -55)))))
  lane <- sf::st_buffer(sf::st_sfc(sf::st_linestring(way)), 45)
  shape <- function(xy) sf::st_polygon(list(rbind(xy, xy[1, ])))
  solid <- Filter(function(b) b$low < 70 && b$high > 10, cfg$blocks)
  hit <- lengths(sf::st_intersects(sf::st_sfc(lapply(solid, function(b) shape(b$xy))), lane)) > 0
  expect_equal(unique(vapply(solid[hit], `[[`, "", "name")), character(0))
  posts <- Filter(function(p) grepl("palm|tree", p$model), cfg$props)
  at <- sf::st_as_sf(as.data.frame(t(vapply(posts, function(p) p$at[1:2], c(0, 0)))), coords = 1:2)
  expect_true(all(as.numeric(sf::st_distance(at, lane)) > 14))
})

test_that("the restaurant stands on a terrace a metre or two up, with steps on three sides", {
  deck <- Filter(function(b) b$name == "restaurant terrace", cfg$blocks)
  high <- max(vapply(Filter(function(b) diff(range(b$xy[, 1])) > 400, deck), `[[`, 0, "high"))
  expect_true(high / 39.37 > 1 && high / 39.37 < 2)
  tables <- Filter(function(p) grepl("restaurant_table", p$model), cfg$props)
  expect_true(all(vapply(tables, function(p) p$at[3], 0) == cfg$land_level + high))
  spots <- climb_report(cfg)
  expect_true(all(spots$reachable[grepl("restaurant terrace", spots$place)]))
})
