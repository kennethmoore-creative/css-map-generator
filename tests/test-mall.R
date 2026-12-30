library(testthat)
root <- normalizePath(if (file.exists("config")) "." else "..", "/")
for (f in list.files(file.path(root, "R"), full.names = TRUE)) source(f)
file <- file.path(root, "config/pacific_werribee.yaml")
cfg <- read_layout(file)
poly <- function(xy) sf::st_polygon(list(rbind(xy, xy[1, ])))
kinds <- vapply(cfg$blocks, `[[`, "", "kind")

test_that("the layout is valid and 150 x 100 m", {
  expect_length(check_layout(cfg), 0)
  expect_equal(c(cfg$width, cfg$depth) / 39.37, c(150, 100), tolerance = 0.01)
})

test_that("bombs can be planted, and the defenders get there first but not by much", {
  r <- route_report(cfg)
  expect_true(all(is.finite(r$seconds)))
  lead <- r$seconds["t", ] - r$seconds["ct", ]
  expect_true(all(lead > 3 & lead < 12))
  expect_lt(r$longest_view_m, 110)
})

test_that("every corridor and big store can be walked to", {
  every <- cfg
  every$bomb_sites <- lapply(cfg$areas, function(a) {
    p <- sf::st_coordinates(sf::st_point_on_surface(a$own))[1, 1:2]
    list(name = a$name, rect = c(p, p))
  })
  expect_true(all(is.finite(route_report(every)$seconds)))
})

test_that("raised spots and bomb sites can be reached", {
  reached <- climb_report(cfg)
  expect_gte(nrow(reached), 9)
  expect_true(all(reached$reachable))
})

test_that("small shops are sealed across their whole front", {
  expect_gt(length(cfg$shops), 60)
  tall <- Filter(function(b) b$kind == "play" && b$name == "shop" && b$z0 <= 10 && b$z1 >= 110, cfg$blocks)
  shapes <- sf::st_sfc(lapply(tall, function(b) poly(b$xy)))
  gaps <- vapply(cfg$shops, function(s) {
    a <- s$angle * pi / 180
    across <- cbind(seq(2, s$width - 2, by = 2), 13.5)
    at <- across %*% rbind(c(cos(a), sin(a)), c(-sin(a), cos(a)))
    pts <- sf::st_as_sf(data.frame(x = at[, 1] + s$at[1], y = at[, 2] + s$at[2]), coords = 1:2)
    sum(lengths(sf::st_intersects(sf::st_buffer(pts, 0.5), shapes)) == 0)
  }, 0L)
  expect_equal(sum(gaps), 0)
})

test_that("no sliver of wall hides a shopfront", {
  walls <- sf::st_sfc(lapply(cfg$blocks[kinds == "building"], function(b) poly(b$xy)))
  hidden <- vapply(cfg$shops, function(s) {
    front <- sf::st_buffer(sf::st_sfc(poly(s$opening)), -1.5)
    any(lengths(sf::st_intersects(front, walls)) > 0)
  }, NA)
  expect_false(any(hidden))
})

test_that("the same config gives the same map, from stock parts, with no invisible barriers", {
  vmf <- layout_to_vmf(cfg)
  expect_identical(vmf, layout_to_vmf(read_layout(file)))
  expect_length(missing_assets(vmf), 0)
  count <- function(what) sum(gregexpr(what, paste(vmf, collapse = "\n"), fixed = TRUE)[[1]] > 0)
  expect_equal(count("\"func_bomb_target\""), 2)
  expect_equal(count("\"info_player_terrorist\""), nrow(cfg$spawn_points[cfg$spawn_points$team == "t", ]))
  expect_equal(count("\"info_player_counterterrorist\""), nrow(cfg$spawn_points[cfg$spawn_points$team == "ct", ]))
  expect_false(grepl("toolsplayerclip", paste(vmf, collapse = ""), ignore.case = TRUE))
})

test_that("each new store has at least three ways in, none of them blocked", {
  own <- lapply(cfg$areas, `[[`, "own")
  solid <- Filter(function(b) b$kind %in% c("play", "building") && b$z0 < 45 && b$z1 > 18, cfg$blocks)
  solids <- sf::st_sfc(lapply(solid, function(b) poly(b$xy)))
  doors <- names(cfg$areas)[vapply(cfg$areas, function(a) a$kind == "passage", NA)]
  for (store in c("rebel", "salon", "uniqlo")) {
    near <- Filter(function(d) as.numeric(sf::st_distance(own[[d]], own[[store]])) < 1, doors)
    expect_gte(length(near), 3)
    for (d in near[!grepl("bridge", near)]) {
      middle <- sf::st_buffer(sf::st_centroid(own[[d]]), 20)
      expect_false(any(sf::st_intersects(middle, solids, sparse = FALSE)), label = paste(d, "blocked"))
    }
  }
  reached <- climb_report(cfg)
  expect_true(reached$reachable[reached$place == "bridge middle"])
})
