test_that("a box-shaped basin gives hand-calculated results", {
  m <- dam_model(grid_from(box()), box_dam, box_up)
  expect_equal(m$capacity_m3, 90)
  expect_equal(m$limit_m, 11)
  s <- stage_storage(m, c(1, 3, 11))
  expect_equal(s$volume_m3, c(0, 18, 90))
  expect_equal(s$area_m2, c(0, 9, 9))
  expect_equal(s$depth_m, c(0, 2, 10))
  expect_equal(s$wet_length_m[2], 3)
  a <- stage_for_volume(m, c(0, 18, 90))
  expect_equal(a$level_m, c(1, 3, 11))
  expect_equal(a$status, rep("ok", 3))
  expect_equal(sum(values_of(pool_depth(m, 3)), na.rm = TRUE), 18)
  expect_equal(terra::expanse(pool_outline(m, 3), transform = FALSE), 9)
})

test_that("results do not depend on orientation or units", {
  z <- box()
  m <- dam_model(grid_from(z), box_dam, box_up)
  expect_equal(dam_model(grid_from(z), box_dam[2:1, ], box_up)$capacity_m3, 90)
  turned <- cbind(9 - box_dam[, 2], 9 - box_dam[, 1])
  expect_equal(dam_model(grid_from(t(z)), turned, box_up)$capacity_m3, 90)
  expect_equal(dam_model(grid_from(z / 0.3048), box_dam, box_up, "ft")$capacity_m3, 90)
  f <- 1200 / 3937
  us <- dam_model(grid_from(z / f, 1 / f, "EPSG:2229"), box_dam / f, box_up / f, "us-ft")
  expect_equal(us$capacity_m3, 90, tolerance = 1e-7)
  expect_equal(us$length_m, 6, tolerance = 1e-7)
})

test_that("V-shaped valleys converge on the exact volume and area", {
  for (turn in c(0, 0.3, pi / 4, 2)) {
    err <- vapply(c(4, 2, 1), function(res) {
      v <- v_valley(res, d = 10, bed = 0.05, side = 0.2, turn = turn)
      s <- stage_storage(dam_model(v$dem, v$dam, v$upstream), v$level)
      c(s$volume_m3 / v$volume - 1, s$area_m2 / v$area - 1)
    }, numeric(2))
    # Finer cells must help, and 1 m cells must be close.
    expect_lt(abs(err[1, 3]), 0.01)
    expect_lt(abs(err[2, 3]), 0.015)
    expect_lt(abs(err[1, 3]), abs(err[1, 1]))
  }
})

test_that("solving for a volume is the exact inverse of the storage curve", {
  v <- example_valley()
  m <- dam_model(v$dem, v$dam, v$upstream)
  want <- c(1, 500, 1e4, 2.5e5, 5e5)
  a <- stage_for_volume(m, want)
  expect_equal(stage_storage(m, a$level_m)$volume_m3, want)
  expect_equal(sum(values_of(pool_depth(m, a$level_m[4])), na.rm = TRUE) * 25, want[4])
  expect_true(all(diff(stage_storage(m)$volume_m3) > 0))
})
