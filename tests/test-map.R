# Run from the repo root: Rscript -e 'testthat::test_file("tests/test-map.R")'
root <- normalizePath(testthat::test_path(".."), "/")
for (f in list.files(file.path(root, "R"), full.names = TRUE)) source(f)
cfg <- read_layout(file.path(root, "config/test_arena.yaml"))

side_planes <- function(solid) {
  p <- regmatches(solid, gregexpr('"plane" "[^"]+"', solid))[[1]]
  lapply(p, function(x) matrix(as.numeric(regmatches(x, gregexpr("-?[0-9.]+", x))[[1]]), 3, byrow = TRUE))
}

test_that("every face points outwards", {
  for (xy in list(rect_xy(c(-10, -20, 30, 40)), rect_xy(c(0, 0, 64, 64), 33), ngon_xy(c(5, 5), 90, 7, 12))) {
    planes <- side_planes(prism(new_ids(), xy, 0, 50, "x"))
    expect_length(planes, nrow(xy) + 2)
    mid <- c(colMeans(xy), 25)
    for (p in planes) {
      a <- p[1, ] - p[2, ]; b <- p[3, ] - p[2, ]
      n <- c(a[2]*b[3] - a[3]*b[2], a[3]*b[1] - a[1]*b[3], a[1]*b[2] - a[2]*b[1])
      expect_gt(sum(n * (p[1, ] - mid)), 0)
    }
  }
})

test_that("bad footprints are rejected", {
  l_shape <- cbind(c(0, 4, 4, 2, 2, 0), c(0, 0, 2, 2, 4, 4))
  expect_error(prism(new_ids(), l_shape, 0, 1, "x"), "convex")
  expect_error(prism(new_ids(), rect_xy(c(0, 0, 4, 4))[4:1, ], 0, 1, "x"), "anticlockwise")
})

test_that("test arena layout is valid and has the game rules", {
  expect_identical(check_layout(cfg), character())
  vmf <- layout_to_vmf(cfg)
  count <- function(x) lengths(regmatches(vmf, gregexpr(x, vmf, fixed = TRUE)))
  expect_equal(count("{"), count("}"))
  expect_equal(count('"info_player_terrorist"'), 16)
  expect_equal(count('"info_player_counterterrorist"'), 16)
  expect_equal(count('"func_bomb_target"'), 2)
  expect_equal(count('"func_buyzone"'), 2)
  ids <- regmatches(vmf, gregexpr('"id" "[0-9]+"', vmf))[[1]]
  expect_false(anyDuplicated(ids) > 0)
})

test_that("vehicles get their glass at the same spot", {
  one <- cfg
  one$props <- list(list(model = "models/props/cs_militia/van.mdl", at = c(760, -60, 0), angle = 20))
  vmf <- layout_to_vmf(one)
  props <- regmatches(vmf, gregexpr('"classname" "prop_static"\n[^}]+', vmf))[[1]]
  expect_length(props, 2)
  expect_match(props[2], "van_glass.mdl", fixed = TRUE)
  expect_identical(sub("van_glass", "van", props[2], fixed = TRUE), props[1])
})

test_that("a blocked spawn is reported", {
  broken <- cfg
  broken$blocks[[1]]$xy <- rect_xy(c(-100, -950, 100, -800))
  expect_match(check_layout(broken), "overlaps", all = FALSE)
})

test_that("a leaking map fails the build", {
  skip_if_not(file.exists(file.path(css_dir(), "bin/x64/vbsp.exe")), "CS:S not installed")
  vmf <- layout_to_vmf(cfg)
  first <- regexpr("(?s)solid\n\\{.*?\n\\}\n\\}\n", vmf, perl = TRUE) # the floor
  expect_gt(first, 0)
  regmatches(vmf, first) <- ""
  expect_no_match(vmf, cfg$materials$ground, fixed = TRUE)
  f <- tempfile("leak", fileext = ".vmf")
  writeLines(vmf, f)
  expect_error(compile_map(f), "leaked")
})
