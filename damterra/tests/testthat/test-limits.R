test_that("hollows join only when the pool reaches them", {
  z <- box()
  z[5, 3] <- 5
  z[5, 2] <- 0
  m <- dam_model(grid_from(z), box_dam, box_up)
  expect_equal(stage_storage(m, c(3, 5, 6))$volume_m3, c(18, 36, 52))
  a <- stage_for_volume(m, 38)
  expect_equal(a$status, "side basin joins")
  expect_true(is.na(a$level_m))
})

test_that("the edge of the data and gaps are limits, not walls", {
  z <- box()
  z[5, 3] <- 5
  z[5, 1:2] <- 0
  m <- dam_model(grid_from(z), box_dam, box_up)
  expect_equal(m$limit_reason, "edge of DEM")
  expect_equal(m$limit_m, 5)
  expect_output(print(m), "Capacity is not established")
  z[5, 1] <- NA
  m <- dam_model(grid_from(z), box_dam, box_up)
  expect_equal(m$limit_reason, "gap in DEM")
  expect_equal(m$capacity_m3, 36)
})

test_that("a way round the dam stops the pool", {
  z <- matrix(11, 9, 9)
  z[4:6, 4:6] <- 1
  z[5, 7] <- 0
  z[2:4, 5] <- 4
  z[2, 5:8] <- 4
  z[2:5, 8] <- 4
  m <- dam_model(grid_from(z), rbind(c(6, 1.5), c(6, 6.5)), box_up)
  expect_equal(m$limit_reason, "bypass around dam")
  expect_equal(m$limit_m, 4)
})

test_that("volumes beyond the limit are reported, not guessed", {
  m <- dam_model(grid_from(box()), box_dam, box_up)
  a <- stage_for_volume(m, c(90, 100))
  expect_equal(a$status, c("ok", "exceeds limit"))
  expect_equal(a$short_m3, c(0, 10))
  expect_true(is.na(a$level_m[2]))
  expect_error(stage_storage(m, 11.1), "between")
})

test_that("extend_dam reaches high ground and says when it cannot", {
  v <- example_valley()
  short <- v$dam
  short[, 2] <- short[, 2] + c(80, -60)
  low <- dam_model(v$dem, short, v$upstream)
  long <- extend_dam(v$dem, short, 114)
  high <- dam_model(v$dem, long, v$upstream)
  expect_lt(low$limit_m, 114)
  expect_gte(high$limit_m, 114)
  expect_equal(long[, 1], short[, 1])
  expect_equal(extend_dam(v$dem, long, 114), long)
  expect_error(extend_dam(v$dem, short, 500), "does not reach")
})
