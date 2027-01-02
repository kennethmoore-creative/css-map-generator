library(testthat)
root <- normalizePath(if (file.exists("config")) "." else "..", "/")
for (f in list.files(file.path(root, "R"), full.names = TRUE)) source(f)
file <- file.path(root, "config/ferry.yaml")
cfg <- read_layout(file)
L <- cfg$land_level; mid <- unlist(cfg$middle)
here <- function(x, y, z) c(c(x, y) - mid, L + z) # ship coordinates to the map's

# The stock vehicles and crates as obstacles, by their measured size, so times and ways are honest
size <- list(truck_nuke = c(114, 334), van = c(98, 232), car_nuke = c(84, 196), car_nuke_red = c(84, 196), car_nuke_black = c(84, 196), car_militia = c(84, 196),
             truck = c(242, 94), utility_truck = c(210, 102), forklift = c(56, 162), crate_small = c(66, 66), crate_large = c(96, 96), pallet_barrels = c(60, 60))
cargo <- list()
for (p in cfg$props) {
  n <- sub(".mdl", "", basename(p$model), fixed = TRUE); s <- size[[n, exact = TRUE]]
  if (!is.null(s)) cargo[[length(cargo) + 1]] <- list(kind = "play", name = n, xy = sweep(rotate_xy(rect_xy(c(-s / 2, s / 2)), p$angle), 2, -p$at[1:2]), z0 = p$at[3] - 5, z1 = p$at[3] + 62)
}
full <- cfg; full$blocks <- c(cfg$blocks, cargo)
walk <- walk_levels(full)
sp <- cfg$spawn_points
boats <- split(sp[sp$team == "t", ], rep(c("bow south", "door south", "bow north", "door north"), each = 4))
ct <- sp[sp$team == "ct", ]
spots <- list("site a" = here(800, -270, 0), "site b" = here(1060, 20, -260), "forward lounge" = here(-580, 0, 320), "duty free" = here(120, 300, 320), "helipad" = here(1420, 180, 472))
seconds <- function(w, s) { # from one start place to each spot
  from <- level_spot(w, c(s$x, s$y, s$z - 10)); to <- vapply(spots, function(p) level_spot(w, p), 1L)
  setNames(igraph::distances(w$graph, from, to, mode = "out", weights = w$length)[1, ] / 250, names(spots))
}
t_times <- sapply(boats, function(b) seconds(walk, b[1, ]))
ct_time <- seconds(walk, ct[8, ])

test_that("the layout is valid, and nobody sees the enemy at the start", {
  expect_length(check_layout(cfg), 0)
  ts <- as.matrix(sp[sp$team == "t", c("x", "y", "z")]); ts[, 3] <- ts[, 3] + 48
  for (i in seq_len(nrow(ct))) expect_false(any(in_view(cfg, c(ct$x[i], ct$y[i], ct$z[i] + 48), ts)))
})

test_that("the Ts start in four boats on the water, the CTs inside the helicopter", {
  expect_equal(nrow(ct), 16); expect_equal(unname(vapply(boats, nrow, 1L)), rep(4L, 4))
  expect_length(blocked_starts(cfg), 0)
  abreast <- cfg; abreast$spawn_points$y[1] <- abreast$spawn_points$y[1] + 20 # touching the boat's side, as all 16 once did
  expect_gt(length(blocked_starts(abreast)), 0)
  expect_true(all(sp$z[sp$team == "t"] < L - 90)); expect_true(all(ct$z > L + 472))
})

test_that("every deck and room can be reached round the cargo", {
  r <- level_report(full, w = walk)
  expect_gte(nrow(r), 20); expect_true(all(r$reachable), info = paste(r$place[!r$reachable], collapse = ", "))
})

test_that("the Ts can only get aboard by the four ladders", {
  expect_true(all(is.finite(t_times)))
  none <- full
  outside <- vapply(none$blocks, function(b) b$kind == "ladder" && all(abs(b$xy[, 2] + mid[2]) > 400) && all(b$xy[, 1] + mid[1] < -600), NA)
  expect_gte(sum(outside), 4)
  none$blocks <- none$blocks[!outside]; w <- walk_levels(none)
  for (b in boats) expect_true(all(is.infinite(seconds(w, b[1, ]))))
})

test_that("both teams take about the same time to each bomb site", {
  for (s in c("site a", "site b")) {
    expect_lt(abs(min(t_times[s, ]) - ct_time[[s]]), 3)
    expect_lt(abs(mean(t_times[s, ]) - ct_time[[s]]), 3)
  }
})

test_that("the lounge is a way round for both teams", {
  expect_lt(min(t_times["forward lounge", ]), ct_time[["forward lounge"]]) # the front is the Ts' end
  expect_lt(ct_time[["duty free"]], min(t_times["duty free", ]) + 3)
  expect_true(all(is.finite(t_times["helipad", ])))
})

test_that("the upper car deck looks down on the lower one", {
  site <- as.matrix(expand.grid(x = seq(640, 940, 50), y = seq(-380, -160, 40)))
  seen <- function(x, y) mean(in_view(cfg, here(x, y, 160 + 64), t(apply(site, 1, function(p) here(p[1], p[2], 40)))))
  expect_gt(seen(830, -100), 0.3); expect_lt(seen(830, -100), 0.8) # the cargo gives some cover
  expect_gt(seen(1000, 120), 0.5)
})

test_that("the car ramp runs straight down to an open lower deck", {
  for (y in c(-380, -325, -275)) {
    from <- level_spot(walk, here(-600, y, 160)); to <- level_spot(walk, here(100, y, 0))
    expect_lt(igraph::distances(walk$graph, from, to, mode = "out", weights = walk$length)[1], 780) # 700 apart
  }
  foot <- rect_xy(c(here(-120, -404, 0)[1:2], here(140, -250, 0)[1:2]))
  for (b in full$blocks) if (b$z0 < L + 72 && b$z1 > L + 2) expect_false(min(b$xy[, 1]) < foot[2, 1] && max(b$xy[, 1]) > foot[1, 1] && min(b$xy[, 2]) < foot[3, 2] - 1 && max(b$xy[, 2]) > foot[1, 2] + 1, info = b$name)
})

test_that("a ladder leads down to the engine room at each end of it", {
  for (q in list(list(c(-330, 60), c(-230, 60), -296), list(c(1396, -260), c(1396, -150), 1396))) {
    near <- Filter(function(b) b$kind == "ladder" && b$z1 > L - 10 && b$z1 < L + 20 && abs(mean(b$xy[, 1]) + mid[1] - q[[3]]) < 30, cfg$blocks)
    expect_gte(length(near), 1)
  }
  only <- full # with the stairs and the staircase in the middle shut, the ladders still get you there
  only$blocks <- c(full$blocks, lapply(list(c(-280, -130, -262, -40), c(776, -40, 800, 40)), function(b) list(kind = "play", name = "roadblock", xy = sweep(rect_xy(b), 2, mid), z0 = L, z1 = L + 108)))
  w <- walk_levels(only); to <- level_spot(w, here(1060, 20, -260))
  for (p in list(here(-400, 60, 0), here(1500, -250, 0))) expect_lt(igraph::distances(w$graph, level_spot(w, p), to, mode = "out", weights = w$length)[1], 2600)
  across <- igraph::distances(walk$graph, level_spot(walk, here(-740, -400, 0)), level_spot(walk, here(-740, 400, 0)), mode = "out", weights = walk$length)[1]
  expect_lt(across, 1400) # the cargo leaves a way across the front
})

test_that("no surfaces flicker through each other", {
  bad <- flicker(cfg)
  bad <- bad[!(bad$faces == "-z" & bad$area < 200), ]
  expect_equal(sum(!bad$same & bad$area > 30), 0)
  expect_lt(max(c(0, bad$area[bad$same])), 2500)
})

test_that("the engine room is dry, though it lies below the sea", {
  hole <- cfg$water_brush$hole; room <- here(1080, 0, -260)
  expect_true(hole[1] < room[1] && hole[3] > room[1] && hole[2] < room[2] && hole[4] > room[2])
  expect_lt(room[3], cfg$water_brush$top)
})

test_that("the same config gives the same map, from stock parts, with no invisible barriers", {
  vmf <- layout_to_vmf(cfg)
  expect_identical(vmf, layout_to_vmf(read_layout(file)))
  expect_length(missing_assets(vmf), 0)
  count <- function(what) lengths(regmatches(vmf, gregexpr(what, vmf, fixed = TRUE)))
  expect_equal(count("\"func_bomb_target\""), 2)
  expect_equal(count("\"info_player_terrorist\""), 16); expect_equal(count("\"info_player_counterterrorist\""), 16)
  expect_false(grepl("toolsplayerclip", vmf, ignore.case = TRUE))
})
