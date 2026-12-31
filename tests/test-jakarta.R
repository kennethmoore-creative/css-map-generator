library(testthat)
root <- normalizePath(if (file.exists("config")) "." else "..", "/")
for (f in list.files(file.path(root, "R"), full.names = TRUE)) source(f)
file <- file.path(root, "config/tanjung_mas.yaml")
cfg <- read_layout(file)
walk <- walk_levels(cfg)
all_ways <- level_report(cfg, w = walk)
hostage <- grepl("^hostage", all_ways$place)

# Ways to the hostages with some places shut: each box is x0, y0, x1, y1, from, to (heights above the ground)
without <- function(...) {
  shut <- cfg
  shut$blocks <- c(cfg$blocks, lapply(list(...), function(b) {
    list(kind = "play", name = "roadblock", xy = rect_xy(b[1:4]), z0 = cfg$land_level + b[5], z1 = cfg$land_level + b[6])
  }))
  level_report(shut, cfg$goals[hostage])
}
tunnels <- c(1000, 1550, 1040, 1670, -160, -40) # past the last way back up
avenue <- c(740, -745, 760, -60, 0, 128)        # all lanes, level with the first side street
yard <- c(735, -60, 755, 1610, 0, 128)          # the gate in the mall's east wall
ledge <- c(700, 230, 735, 300, 150, 260)        # on the tower ledge, before anyone can jump down
escape <- c(700, 340, 812, 600, 170, 380)       # out of the sniper's window and down the fire escape
back_street <- c(500, -1210, 540, -970, 0, 128)
alley <- c(310, -1040, 440, -1000, 0, 128)

test_that("the layout is valid, and nobody sees the enemy at the start", {
  expect_length(check_layout(cfg), 0)
  sp <- cfg$spawn_points
  expect_equal(as.vector(table(sp$team)), c(16, 16))
  ts <- as.matrix(sp[sp$team == "t", c("x", "y", "z")]) + rep(c(0, 0, 48), each = 16)
  for (i in which(sp$team == "ct")) expect_false(any(in_view(cfg, c(sp$x[i], sp$y[i], sp$z[i] + 48), ts)))
})

test_that("every room, roof and tunnel can be reached, and the Ts are home first", {
  expect_gte(nrow(all_ways), 24)
  expect_true(all(all_ways$reachable))
  expect_true(all(all_ways$t[hostage] < 6))
  expect_true(all(all_ways$ct[hostage] > 14 & all_ways$ct[hostage] < 22))
})

test_that("the house is as big indoors as the one in cs_militia (about 695 square metres without its garage)", {
  house <- Filter(function(b) identical(b$name, "house"), cfg$blocks)
  slab <- function(z1) sum(vapply(Filter(function(b) abs(b$z1 - cfg$land_level - z1) < 0.1 && b$z1 - b$z0 < 13, house), function(b) {
    xy <- pmin(pmax(b$xy, rep(c(1234, 204), each = nrow(b$xy))), rep(c(1946, 976), each = nrow(b$xy)))
    prod(apply(xy, 2, function(v) diff(range(v))))
  }, 0)) / 39.37^2
  expect_gt(slab(8) + slab(148), 595) # without the stairwells and the overlook
})

test_that("the main stairs climb north, turn on a landing and go west to the upper floor", {
  goal <- all_ways[all_ways$place == "house stair landing", ]
  expect_true(goal$reachable)
  steps <- Filter(function(b) identical(b$name, "house"), cfg$blocks)
  top <- function(x, y) max(vapply(steps, function(b) if (min(b$xy[, 1]) < x && max(b$xy[, 1]) > x && min(b$xy[, 2]) < y && max(b$xy[, 2]) > y && b$z1 <= cfg$land_level + 148) b$z1 else -Inf, 0)) - cfg$land_level
  up <- c(top(1486, 601), top(1486, 653), top(1486, 706), top(1431, 706), top(1341, 706), top(1290, 706))
  expect_true(all(diff(up) > 0)); expect_equal(up[c(3, 6)], c(78, 148))
})

test_that("the house can be stormed by street, by tunnel and over the roofs", {
  only_tunnel <- without(avenue, yard, ledge, escape, back_street, alley)
  expect_true(all(only_tunnel$ct < 34))
  expect_true(all(without(avenue, yard, escape, back_street, alley, tunnels)$ct < 26)) # jumping off the tower ledge
  expect_true(all(without(avenue, yard, ledge, back_street, alley, tunnels)$ct < 30)) # dropping off the fire escape
  expect_true(all(without(avenue, tunnels, ledge, escape, back_street, alley)$ct < 26)) # behind the mall wall
  expect_true(all(without(avenue, yard, ledge, escape, tunnels)$ct < 26))               # the back street
  expect_true(all(is.infinite(without(avenue, yard, ledge, escape, back_street, alley, tunnels)$ct)))
})

test_that("every outside doorway has a real door that fits it", {
  doors <- Filter(function(p) !is.null(p$door), cfg$props)
  expect_length(doors, 8) # a pair at the front, back, east, two balconies, roof, service building
  vmf <- layout_to_vmf(cfg)
  expect_equal(lengths(regmatches(vmf, gregexpr("\"prop_door_rotating\"", vmf, fixed = TRUE))), 8)
  near <- Filter(function(b) b$name %in% c("house", "service shed"), cfg$blocks)
  for (d in doors) {
    a <- d$angle * pi / 180; along <- c(-sin(a), cos(a)); foot <- d$at[3] - 54
    probe <- function(t, z) { p <- d$at[1:2] + along * t; any(vapply(near, function(b) min(b$xy[, 1]) <= p[1] && max(b$xy[, 1]) >= p[1] && min(b$xy[, 2]) <= p[2] && max(b$xy[, 2]) >= p[2] && b$z0 < z && b$z1 > z, NA)) }
    for (t in c(3, 23, 45)) for (z in foot + c(4, 54, 104)) expect_false(probe(t, z))
    expect_true(probe(-3, foot + 54)); expect_true(probe(23, foot + 112)) # wall beside the hinge and above
    expect_equal(max(vapply(near, function(b) { p <- d$at[1:2] + along * 23; if (min(b$xy[, 1]) <= p[1] && max(b$xy[, 1]) >= p[1] && min(b$xy[, 2]) <= p[2] && max(b$xy[, 2]) >= p[2] && b$z1 <= foot + 1) b$z1 else cfg$land_level }, 0)), foot)
  }
})

# The walking map the game makes for hostages climbs up to 64 and drops up to 200. In the first
# versions that sent them through windows and over railings, where they got stuck.
test_that("hostages are led out by the stairs and doors, or over the neighbour's roof, never a window or a railing", {
  on_foot <- cfg; on_foot$blocks <- Filter(function(b) b$kind != "ladder", cfg$blocks) # hostages don't climb ladders
  nav <- walk_levels(on_foot, climb = 64, drop = 200)
  at <- nav$xy[nav$spots$cell, ]; z <- nav$spots$z - cfg$land_level
  weights <- nav$length
  to <- list(rescue = c(-1880, -400), front = c(1700, 100), back = c(1740, 1130), service = c(1800, 1610))
  for (h in cfg$hostages) for (p in h$at) for (t in names(to)) {
    from <- level_spot(nav, p); goal <- level_spot(nav, c(to[[t]], cfg$land_level))
    way <- as.integer(igraph::shortest_paths(nav$graph, from, goal, mode = "out", weights = weights)$vpath[[1]])
    expect_gt(length(way), 5)
    home <- way[at[way, 1] > 1225 & at[way, 1] < 2115 & at[way, 2] > 195 & at[way, 2] < 985]
    expect_lte(max(abs(diff(z[home]))), 18) # steps only: no hopping over or down from anything
    first <- which(at[way, 1] < 1230 | at[way, 1] > 1950 | at[way, 2] < 200 | at[way, 2] > 980)[1]
    out <- way[first]
    if (max(z[home]) < 160) {
      expect_lt(z[out], 10)
    } else { # Ken likes them led out by the roof: through the gap at the ladder, then off the neighbour's roof
      expect_equal(unname(z[out]), 288)
      expect_true(at[out, 2] > 727 && at[out, 2] < 783)
      rest <- z[way[first:length(way)]]
      expect_equal(unname(rest[which(abs(diff(rest)) > 18)]), c(288, 148)) # just two drops
      expect_lte(max(diff(rest)), 18)
    }
  }
})

test_that("the overlook is open to the study, and both sniper windows see into the courtyard", {
  L <- cfg$land_level
  expect_true(in_view(cfg, c(1390, 460, L + 148 + 62), matrix(c(1390, 250, L + 40), 1)))
  spots <- as.matrix(expand.grid(seq(1470, 2090, 40), seq(1120, 1480, 40), L + 50))
  for (x in c(1496, 1760)) {
    near <- cbind(x, seq(1110, 1180, 10), L + 50) # people coming in close to the back of the house
    expect_true(all(in_view(cfg, c(x, 966, L + 148 + 64), near)))
    share <- mean(in_view(cfg, c(x, 966, L + 148 + 64), spots))
    expect_gt(share, 0.25); expect_lt(share, 0.9) # the carport hides some of it
  }
})

test_that("the study hostages can't be seen through its windows, from the street or the neighbour's roof", {
  L <- cfg$land_level
  study <- do.call(rbind, cfg$hostages[[1]]$at)
  body <- do.call(rbind, lapply(c(8, 36, 62), function(z) do.call(rbind, lapply(c(-12, 0, 12), function(d) cbind(study[, 1] + d, study[, 2], L + z)))))
  street <- expand.grid(x = seq(1240, 1520, 20), y = seq(-40, 180, 20), z = c(46, 64))
  roof <- expand.grid(x = c(1100, 1160, 1214), y = seq(210, 440, 20), z = 148 + c(46, 64))
  eyes <- as.matrix(rbind(street, roof))
  for (i in seq_len(nrow(eyes))) expect_false(any(in_view(cfg, c(eyes[i, 1:2], L + eyes[i, 3]), body)))
})

test_that("a player can use both study hostages from one spot, on the way in", {
  people <- do.call(rbind, cfg$hostages[[1]]$at)
  spot <- c(mean(people[, 1]), 292)
  expect_true(all(sqrt((people[, 1] - spot[1])^2 + (people[, 2] - spot[2])^2) < 65)) # the game reaches about 80
  expect_gt(abs(diff(people[, 1])), 36) # side by side, not one behind the other
  eye <- c(spot, cfg$land_level + 8 + 64)
  expect_true(all(in_view(cfg, eye, people + rep(c(0, 0, 40), each = 2))))
})

test_that("the roof ladder comes up through an open gap in the parapet", {
  L <- cfg$land_level
  gap <- Filter(function(b) b$kind != "ladder" && min(b$xy[, 1]) < 1250 && max(b$xy[, 1]) > 1214 && min(b$xy[, 2]) < 782 && max(b$xy[, 2]) > 728 && b$z1 > L + 290 && b$z0 < L + 360, cfg$blocks)
  expect_length(gap, 0)
  expect_true(any(vapply(cfg$blocks, function(b) b$kind == "ladder" && max(b$xy[, 1]) <= 1231 && min(b$xy[, 2]) > 728 && max(b$xy[, 2]) < 782 && b$z1 >= L + 288, NA)))
})

test_that("nothing bridges the street between the mall and the houses", {
  over <- Filter(function(b) max(b$xy[, 1]) > 815 && min(b$xy[, 1]) < 925 && max(b$xy[, 2]) > -140 && min(b$xy[, 2]) < 1480 && b$z0 > cfg$land_level + 80, cfg$blocks)
  expect_length(over, 0)
})

test_that("the sniper's window opens onto a fire escape, a jump away from the neighbour's roof", {
  way <- function(blocks) { shut <- cfg; shut$blocks <- blocks; level_report(shut, Filter(function(g) g$name == "fire escape landing", cfg$goals))$reachable }
  expect_true(way(cfg$blocks))
  sill <- list(kind = "play", name = "shutter", xy = rect_xy(c(700, 340, 730, 450)), z0 = cfg$land_level + 262, z1 = cfg$land_level + 368)
  expect_false(way(c(cfg$blocks, list(sill)))) # only through the window, not from the street
  part <- function(name) do.call(rbind, lapply(Filter(function(b) b$name == name, cfg$blocks), `[[`, "xy"))
  gap <- min(part("neighbour")[, 1]) - max(part("fire escape")[, 1])
  expect_true(gap > 100 && gap < 150) # an ordinary running jump carries about 190
  expect_true(all_ways$reachable[all_ways$place == "house roof terrace"])
})

test_that("the back gate stands east of the back door, and the service building has one door, to the east", {
  gate <- function(x) !any(vapply(cfg$blocks, function(b) b$low < 40 && b$high > 40 && min(b$xy[, 1]) < x && max(b$xy[, 1]) > x && min(b$xy[, 2]) < 1500 && max(b$xy[, 2]) > 1500, NA))
  expect_true(gate(1980)); expect_false(gate(1740))
  shed <- Filter(function(b) b$name == "service shed" && b$low < 40 && b$high > 60, cfg$blocks)
  shut <- function(x, y) any(vapply(shed, function(b) min(b$xy[, 1]) < x && max(b$xy[, 1]) > x && min(b$xy[, 2]) < y && max(b$xy[, 2]) > y, NA))
  expect_true(shut(1718, 1534)); expect_false(shut(1756, 1610))
})

test_that("the sniper's window sees some of the house but not the hostages, the ground floor or the start", {
  at <- walk$xy[walk$spots$cell, ]; z <- walk$spots$z - cfg$land_level
  share <- function(x0, y0, x1, y1, z0, z1) {
    i <- which(at[, 1] > x0 & at[, 1] < x1 & at[, 2] > y0 & at[, 2] < y1 & z >= z0 & z <= z1)
    i <- i[round(seq(1, length(i), length.out = min(length(i), 300)))]
    mean(in_view(cfg, c(684, 395, cfg$land_level + 326), cbind(at[i, ], cfg$land_level + z[i] + 56)))
  }
  roof <- share(1230, 200, 1950, 980, 286, 292)
  expect_true(roof > 0.3 && roof < 0.95)
  upstairs <- share(1238, 208, 1942, 972, 146, 150)
  expect_true(upstairs > 0.02 && upstairs < 0.25)
  expect_equal(share(1238, 208, 1942, 972, 0, 10), 0)
  expect_equal(share(-2400, -760, -1510, 440, -1, 1), 0)
  people <- do.call(rbind, unlist(lapply(cfg$hostages, `[[`, "at"), recursive = FALSE))
  expect_false(any(in_view(cfg, c(684, 395, cfg$land_level + 326), people + rep(c(0, 0, 40), each = nrow(people)))))
})

test_that("tunnel walls never overlap, which would leave see-through slits at corners", {
  parts <- Filter(function(b) b$name == "tunnel", cfg$blocks)
  box <- t(vapply(parts, function(b) c(apply(b$xy, 2, min), b$z0, apply(b$xy, 2, max), b$z1), numeric(6)))
  for (i in seq_len(nrow(box) - 1)) {
    j <- (i + 1):nrow(box)
    shared <- pmin(box[i, 4], box[j, 4]) - pmax(box[i, 1], box[j, 1]) > 0.1 & pmin(box[i, 5], box[j, 5]) - pmax(box[i, 2], box[j, 2]) > 0.1 &
      pmin(box[i, 6], box[j, 6]) - pmax(box[i, 3], box[j, 3]) > 0.1
    expect_false(any(shared))
  }
  # Seen from the middle of every tunnel, each level line ends on a wall
  mid <- cfg$under_plan; z <- cfg$land_level - 160 + 50
  walls <- box[box[, 3] < z & box[, 6] > z, ]
  for (a in seq_len(nrow(mid))) for (turn in seq(0.003, 2 * pi, length.out = 720)) {
    p <- c(mean(mid[a, c(1, 3)]), mean(mid[a, c(2, 4)])); d <- c(cos(turn), sin(turn))
    lo <- pmin((walls[, 1] - p[1]) / d[1], (walls[, 4] - p[1]) / d[1]); hi <- pmax((walls[, 1] - p[1]) / d[1], (walls[, 4] - p[1]) / d[1])
    lo <- pmax(lo, pmin((walls[, 2] - p[2]) / d[2], (walls[, 5] - p[2]) / d[2])); hi <- pmin(hi, pmax((walls[, 2] - p[2]) / d[2], (walls[, 5] - p[2]) / d[2]))
    if (!any(hi >= pmax(lo, 0))) { fail(paste("open to the outside from tunnel", a, "at", round(turn * 180 / pi))); break }
  }
  succeed()
})

test_that("the ground is cut back into the walls of every way down, so no slit shows under the barriers", {
  under <- cfg$underground$areas; ways <- Filter(function(a) isTRUE(a$open), under)
  expect_length(ways, 3)
  poly <- function(xy) sf::st_polygon(list(rbind(xy, xy[1, ])))
  ground <- sf::st_union(sf::st_sfc(unlist(lapply(cfg$surfaces, function(s) lapply(s$pieces, function(p) poly(if (is.list(p)) p$xy[, 1:2] else p[, 1:2]))), recursive = FALSE)))
  sheet <- sf::st_union(sf::st_sfc(lapply(cfg$sheet, function(r) poly(rect_xy(r)))))
  for (a in ways) for (side in setdiff(1:4, c(north = 1, west = 2, south = 3, east = 4)[[a$down]])) for (layer in list(ground, sheet)) { # not the way in
    xy <- rect_xy(unlist(a$rect))[c(1:4, 1), ][side + 0:1, ]
    xy <- rbind(xy[1, ] * 0.9 + xy[2, ] * 0.1, xy[1, ] * 0.1 + xy[2, ] * 0.9)
    gap <- as.numeric(sf::st_distance(sf::st_sfc(sf::st_linestring(xy)), layer))
    expect_true(gap >= 2 && gap < 8) # clear of the wall's face, but buried in the wall, which is 8 thick
  }
})

test_that("the neighbour's roof leads to the roof terrace, not straight in to the hostages", {
  west <- Filter(function(b) b$name == "house" && min(b$xy[, 1]) < 1236 && max(b$xy[, 1]) > 1232 && b$z0 < cfg$land_level + 200 && b$z1 > cfg$land_level + 200, cfg$blocks)
  shut <- function(y) any(vapply(west, function(b) min(b$xy[, 2]) < y && max(b$xy[, 2]) > y, NA))
  expect_true(shut(820))
  expect_true(all_ways$reachable[all_ways$place == "neighbour roof"])
})

test_that("the same config gives the same map, from stock parts, with no invisible barriers", {
  vmf <- layout_to_vmf(cfg)
  expect_identical(vmf, layout_to_vmf(read_layout(file)))
  expect_length(missing_assets(vmf), 0)
  count <- function(what) lengths(regmatches(vmf, gregexpr(what, vmf, fixed = TRUE)))
  expect_equal(count("\"hostage_entity\""), 4)
  expect_equal(count("\"func_hostage_rescue\""), 1)
  expect_equal(count("\"func_bomb_target\""), 0)
  expect_equal(count("\"info_player_terrorist\""), 16)
  expect_equal(count("\"info_player_counterterrorist\""), 16)
  expect_false(grepl("toolsplayerclip", vmf, ignore.case = TRUE))
})

test_that("the way down is spelt out, so YAML can't read it as yes or no", {
  expect_true(all(vapply(Filter(function(a) isTRUE(a$open), cfg$underground$areas), function(a) a$down %in% c("north", "south", "east", "west"), NA)))
  expect_error(side_check(list(list(FALSE, 0, 60)), 1), "unknown side")
})
