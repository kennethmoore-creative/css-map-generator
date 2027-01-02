library(testthat)
root <- normalizePath(if (file.exists("config")) "." else "..", "/")
for (f in list.files(file.path(root, "R"), full.names = TRUE)) source(f)
file <- file.path(root, "config/cruise_ship.yaml")
cfg <- read_layout(file)
L <- cfg$land_level; mid <- unlist(cfg$middle)
walk <- walk_levels(cfg)
here <- function(x, y, z) c(c(x, y) - mid, L + z) # ship coordinates to the map's
place <- function(name, x, y, z) { p <- here(x, y, z); list(name = name, xy = p[1:2], z = p[3]) }
spots <- list(place("suite", 526, -410, 392), place("cabin", -322, 305, 240), place("lobby", 190, 150, 64),
              place("sports deck", 1390, 100, 704), place("under the bridge", -540, -150, 704), place("pool", 610, 0, 720))

# Times to those spots with some ways shut: each box is x0, y0, x1, y1, from, to
without <- function(...) {
  shut <- cfg
  shut$blocks <- c(cfg$blocks, lapply(list(...), function(b) list(kind = "play", name = "roadblock", xy = sweep(rect_xy(b[1:4]), 2, mid), z0 = L + b[5], z1 = L + b[6])))
  r <- level_report(shut, spots); rownames(r) <- r$place; r
}
gangway <- c(30, -500, 170, -420, 40, 190); stairs <- c(1600, -540, 1700, -500, 200, 380); crane <- c(1290, -1050, 1490, -880, 0, 400)
open <- without()

test_that("the layout is valid, and nobody sees the enemy at the start", {
  expect_length(check_layout(cfg), 0)
  sp <- cfg$spawn_points
  ts <- as.matrix(sp[sp$team == "t", c("x", "y", "z")]); ts[, 3] <- ts[, 3] + 48
  for (i in which(sp$team == "ct")) expect_false(any(in_view(cfg, c(sp$x[i], sp$y[i], sp$z[i] + 48), ts)))
})

test_that("every deck, room and way on board can be reached", {
  r <- level_report(cfg, w = walk)
  expect_gte(nrow(r), 80); expect_true(all(r$reachable))
  expect_true(all(climb_report(cfg)$reachable))
})

test_that("Ts can guard the hostages without racing, and CTs can come by the lobby, the crane or the stern", {
  h <- c("suite", "cabin")
  expect_true(all(open[h, "ct"] - open[h, "t"] > 4))
  lobby <- without(stairs, crane); arm <- without(gangway, stairs)
  expect_true(all(is.finite(c(lobby[h, "ct"], arm[h, "ct"]))))
  expect_true(all(abs(lobby[h, "ct"] - arm[h, "ct"]) < 11))
  expect_true(all(is.finite(without(gangway, crane)[h, "ct"]))) # a third way on, by the stern stairs
})

test_that("nobody meets in the first seconds, and the Ts reach the upper deck a little before the CTs but don't fill it", {
  expect_gt(open["lobby", "ct"], 9)
  lead <- open["sports deck", "ct"] - open["under the bridge", "t"]
  expect_gt(lead, 0); expect_lt(lead, 4)
  expect_gt(open["pool", "t"], open["sports deck", "ct"]) # no T is at the pool yet when the CTs come down
})

test_that("the bridge house has a door to the helipad and one to the pool", {
  eye <- here(-420, 0, 704 + 60)
  expect_true(any(in_view(cfg, here(-640, 0, 704 + 60), matrix(here(-560, 0, 704 + 60), 1))))
  expect_true(any(in_view(cfg, here(-180, -150, 704 + 60), matrix(here(-260, -150, 704 + 60), 1))))
  expect_false(any(in_view(cfg, here(-640, 130, 704 + 60), matrix(here(-560, 130, 704 + 60), 1))))
})

test_that("hostages are led out by stairs and doors, never over a railing or through a window", {
  on_foot <- cfg; on_foot$blocks <- Filter(function(b) b$kind != "ladder", cfg$blocks)
  nav <- walk_levels(on_foot, climb = 64, drop = 200)
  at <- nav$xy[nav$spots$cell, ]; z <- nav$spots$z - L
  to <- list(rescue = here(650, -1205, 240), quay = here(900, -700, 0), lobby = here(190, 150, 64), pool = here(470, -180, 736), bow = here(-1560, 0, 240))
  for (h in cfg$hostages) for (p in h$at) for (t in names(to)) {
    from <- level_spot(nav, p); goal <- level_spot(nav, to[[t]])
    way <- as.integer(igraph::shortest_paths(nav$graph, from, goal, mode = "out", weights = nav$length)$vpath[[1]])
    expect_gt(length(way), 5)
    hop <- which(abs(diff(z[way])) > 18 & !(pmin(z[way][-1], z[way][-length(way)]) == 704 & pmax(z[way][-1], z[way][-length(way)]) == 730)) # walking over the skylight is fine
    where <- if (length(hop)) paste(sprintf("(%.0f %.0f %.0f>%.0f)", at[way[hop], 1] + mid[1], at[way[hop], 2] + mid[2], z[way[hop]], z[way[hop + 1]]), collapse = " ") else ""
    expect_equal(where, "", info = paste("to", t))
  }
})

test_that("no surfaces flicker through each other, in the stairwells above all", {
  bad <- flicker(cfg)
  bad <- bad[!(bad$faces == "-z" & bad$at <= L + 1) & !(bad$faces == "-z" & bad$area < 200), ] # undersides on the ground
  expect_equal(sum(!bad$same & bad$area > 30), 0) # smaller than that is the top of a table leg
  expect_lt(max(c(0, bad$area[bad$same])), 2500) # corners of one material, lit alike, don't show
})

test_that("one unbroken ladder climbs the crane from the catwalk to the arm", {
  rungs <- Filter(function(b) b$kind == "ladder" && b$name == "crane" && b$z1 < L + 860 && min(b$xy[, 2]) + mid[2] < -900, cfg$blocks)
  expect_length(unique(lapply(rungs, function(b) b$xy)), 1) # all in one line
  z <- sort(c(vapply(rungs, `[[`, 0, "z0"), vapply(rungs, `[[`, 0, "z1"))) - L
  expect_equal(z, c(240, 446, 446, 650, 650, 856))
})

test_that("the roof by the crane is a painless jump down, and sees the open deck but nobody's start, hostages or rescue", {
  roof <- Filter(function(b) b$name == "east warehouse" && b$kind != "ladder", cfg$blocks)
  top <- here(0, 0, 710)[3]
  expect_true(any(vapply(roof, function(b) b$z1 == top, NA)))
  crane <- here(0, 0, 854)[3]
  expect_lt(301^2 + 2 * 800 * (crane - top), 580^2) # landing speed of a running jump, and where damage starts
  eyes <- expand.grid(x = seq(800, 1740, 94), y = c(-1300, -1400, -1500, -1600))
  sees <- function(to) sum(apply(eyes, 1, function(e) any(in_view(cfg, here(e[[1]], e[[2]], 710 + 64), to))))
  sp <- as.matrix(cfg$spawn_points[, c("x", "y", "z")]); sp[, 3] <- sp[, 3] + 48
  held <- do.call(rbind, lapply(cfg$hostages, function(h) do.call(rbind, h$at))); held[, 3] <- held[, 3] + 48
  expect_equal(sees(rbind(sp, held, here(650, -1205, 288))), 0)
  expect_gt(sees(matrix(here(610, 0, 768), 1)), 15)
})

test_that("the net goes down to the sea bed", {
  low <- vapply(Filter(function(p) isTRUE(p$fence), cfg$props), function(p) p$at[3], 0)
  expect_lt(min(low) - 54, 20)
})

test_that("nothing stands between the atrium stairs on the standard cabin deck", {
  spot <- here(-141, 105, 0)
  rail <- Filter(function(b) min(b$xy[, 1]) < spot[1] + 3 && max(b$xy[, 1]) > spot[1] - 3 && min(b$xy[, 2]) < spot[2] + 30 && max(b$xy[, 2]) > spot[2] - 30 && b$z0 > L + 236 && b$z1 < L + 330, cfg$blocks)
  expect_length(rail, 0)
})

test_that("the same config gives the same map, from stock parts, with no invisible barriers", {
  vmf <- layout_to_vmf(cfg)
  expect_identical(vmf, layout_to_vmf(read_layout(file)))
  expect_length(missing_assets(vmf), 0)
  count <- function(what) lengths(regmatches(vmf, gregexpr(what, vmf, fixed = TRUE)))
  expect_equal(count("\"hostage_entity\""), 4); expect_equal(count("\"func_hostage_rescue\""), 1)
  expect_gte(count("\"info_player_terrorist\""), 16); expect_gte(count("\"info_player_counterterrorist\""), 16)
  expect_false(grepl("toolsplayerclip", vmf, ignore.case = TRUE))
})
