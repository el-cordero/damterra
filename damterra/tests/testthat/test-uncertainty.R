test_that("error surfaces have the requested spread and reach", {
  set.seed(3)
  f <- matrix(damterra:::.error_field(400, 400, 0.3, 20), 400)
  expect_equal(sd(f), 0.3, tolerance = 0.15)
  lag <- function(k) cor(c(f[1:(400 - k), ]), c(f[(1 + k):400, ]))
  expect_gt(lag(3), 0.85)
  expect_lt(abs(lag(20)), 0.2)
})

test_that("ranges behave as they should", {
  v <- example_valley()
  m <- dam_model(v$dem, v$dam, v$upstream)
  set.seed(1)
  small <- dam_uncertainty(m, 65, "MG", terrain_sd_m = 0.05, volume_cv = 0.1, runs = 25)
  set.seed(1)
  large <- dam_uncertainty(m, 65, "MG", terrain_sd_m = 0.5, volume_cv = 0.1, runs = 25)
  width <- function(u, s) with(u$summary[u$summary$source == s, ], depth_high_m - depth_low_m)
  expect_gt(width(large, "Terrain elevation"), 3 * width(small, "Terrain elevation"))
  expect_equal(width(large, "Base case"), 0)
  expect_equal(small$summary$depth_mid_m[1], stage_for_volume(m, 65, "MG")$depth_m)
  expect_equal(nrow(small$runs), 4 * 25)
  # Ten per cent on volume moves the depth by what the storage curve says.
  s <- stage_for_volume(m, 65 * (1 + c(-1, 1) * 0.1), "MG")$depth_m
  sd_depth <- sd(small$runs$depth_m[small$runs$source == "Required volume"])
  expect_equal(sd_depth, diff(s) / 2, tolerance = 0.35)
  expect_output(print(small), "simulations per source")
  expect_error(dam_uncertainty(m, 65, "MG", terrain_sd_m = 0, position_sd = 0), "at least one")
})

test_that("runs that cannot hold the volume are counted", {
  v <- example_valley()
  m <- dam_model(v$dem, v$dam, v$upstream)
  set.seed(2)
  u <- dam_uncertainty(m, 0.98 * m$capacity_m3, volume_cv = 0.2, position_sd = 0,
                       terrain_sd_m = 0, runs = 30)
  expect_lt(u$summary$holds[2], 0.9)
  expect_gt(u$summary$holds[2], 0.1)
})

test_that("a coarser working copy gives similar ranges around the same answer", {
  v <- example_valley()
  m <- dam_model(v$dem, v$dam, v$upstream)
  set.seed(5)
  a <- dam_uncertainty(m, 65, "MG", terrain_sd_m = 0.4, runs = 40, position_sd = 0)
  set.seed(5)
  b <- dam_uncertainty(m, 65, "MG", terrain_sd_m = 0.4, runs = 40, position_sd = 0,
                       coarse_cells = 8000)
  width <- function(u) u$summary$depth_high_m[2] - u$summary$depth_low_m[2]
  expect_equal(b$summary[1, ], a$summary[1, ])
  expect_equal(b$summary$depth_mid_m[2], a$summary$depth_mid_m[2], tolerance = 0.03)
  expect_equal(width(b), width(a), tolerance = 0.5)
})
