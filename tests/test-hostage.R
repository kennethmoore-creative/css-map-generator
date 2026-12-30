# Run from the repo root: Rscript -e 'testthat::test_file("tests/test-hostage.R")'
root <- normalizePath(testthat::test_path(".."), "/")
for (f in list.files(file.path(root, "R"), full.names = TRUE)) source(f)
old <- setwd(root) # config paths are relative to the repo
withr::defer(setwd(old), teardown_env())

test_that("the hostage version still builds: two pairs in the west, rescue zone in the far east", {
  cfg <- read_layout("config/wyndham_park_hostage.yaml")
  expect_identical(check_layout(cfg), character())
  vmf <- layout_to_vmf(cfg)
  count <- function(x) lengths(regmatches(vmf, gregexpr(x, vmf, fixed = TRUE)))
  expect_match(cfg$name, "^cs_")
  expect_equal(count('"hostage_entity"'), 4)
  expect_equal(count('"func_hostage_rescue"'), 1)
  expect_equal(count('"func_bomb_target"'), 0)
  expect_equal(count('"info_player_terrorist"'), 16)
  expect_equal(count('"info_player_counterterrorist"'), 16)
  people <- do.call(rbind, unlist(lapply(cfg$hostages, `[[`, "at"), recursive = FALSE))
  expect_true(all(people[, 2] < -0.3 * cfg$depth))
  expect_gt(cfg$rescue$rect[2], 0.4 * cfg$depth)
  pair <- lapply(cfg$hostages, function(h) Reduce(`+`, h$at) / 2)
  expect_gt(sqrt(sum((pair[[1]] - pair[[2]])[1:2]^2)), 1000) # well apart
  sp <- cfg$spawn_points
  expect_true(all(sp$y[sp$team == "ct"] > 0) && all(sp$y[sp$team == "t"] < 0))
  # Nobody stands inside anyone or anything
  expect_gt(min(dist(people[, 1:2])), 40)
  for (b in cfg$blocks) if (b$kind != "edge") {
    p <- sf::st_polygon(list(rbind(b$xy, b$xy[1, ])))
    for (i in seq_len(nrow(people))) if (b$z0 < people[i, 3] + 70 && b$z1 > people[i, 3] + 2) {
      expect_gt(as.numeric(sf::st_distance(sf::st_point(people[i, 1:2]), p)), 23)
    }
  }
})
