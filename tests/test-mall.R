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
  expect_gte(nrow(reached), 18)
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
  expect_equal(sum(grepl("bridge middle$", reached$place) & reached$reachable), 3)
})

test_that("the skybridges join up: from Rebel to Uniqlo, and from Coles to Kmart, without coming down", {
  floor_at <- function(x, y) any(vapply(cfg$blocks, function(b) b$kind == "play" && b$z1 == 128 && lengths(
    sf::st_intersects(sf::st_sfc(poly(b$xy)), sf::st_sfc(sf::st_point(c(x, y))))) > 0, NA))
  walk <- function(pts) {
    for (i in seq_len(nrow(pts) - 1)) for (f in seq(0, 1, by = 0.05)) {
      at <- round(pts[i, ] + f * (pts[i + 1, ] - pts[i, ])) + 0.5
      tall <- Filter(function(b) b$z0 < 190 && b$z1 > 146 && b$kind != "ceiling" && lengths(
        sf::st_intersects(sf::st_sfc(poly(b$xy)), sf::st_sfc(sf::st_point(at)))) > 0, cfg$blocks)
      if (!floor_at(at[1], at[2]) || length(tall)) return(FALSE)
    }
    TRUE
  }
  expect_true(walk(rbind(c(-680, -430), c(-70, -430), c(-70, -575), c(850, -575))))
  expect_true(walk(rbind(c(-740, 1130), c(40, 1130))))
})

test_that("corridors are wide and tall, Big W is only a front, and each big store has its own colour", {
  main <- c("west mall", "north mall west", "north mall east", "coles mall", "rebel mall", "middle mall", "bank mall")
  for (n in main) {
    b <- sf::st_bbox(cfg$areas[[n]]$shape)
    expect_gte(min(b[["xmax"]] - b[["xmin"]], b[["ymax"]] - b[["ymin"]]), 300)
    expect_gte(cfg$areas[[n]]$ceiling, 360)
  }
  expect_false("big w" %in% names(cfg$areas))
  expect_equal(sum(vapply(cfg$shops, function(s) identical(s$text, "BIG W"), NA)), 2)
  brands <- unlist(lapply(Filter(function(a) a$kind == "store" && a$name != "rebel court", cfg$areas), `[[`, "brand"))
  expect_length(brands, 6)
  expect_false(anyDuplicated(brands) > 0)
})
