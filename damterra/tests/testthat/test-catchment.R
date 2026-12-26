# Valley closed by ridges on both sides and at its head, sloping west.
closed_valley <- function() {
  n <- 61
  x <- matrix(rep(1:n, each = n), n) - 0.5
  y <- matrix(rep(1:n, n), n) - n / 2
  z <- 100 + 0.02 * pmin(x, 50 - 0.5 * (x - 50)) + 0.1 * pmin(abs(y), 40 - abs(y))
  grid_from(z)
}

test_that("filling matches a textbook priority flood", {
  set.seed(42)
  for (n in 1:3) {
    z <- matrix(round(runif(15 * 18, 0, 10), if (n == 3) 0 else 3), 15, 18)
    f <- terra::as.matrix(condition_dem(grid_from(z)), wide = TRUE)
    expect_equal(unname(f), fill_reference(z))
  }
})

test_that("every cell drains off the grid without going round in circles", {
  set.seed(7)
  z <- runif(40 * 50)
  z[c(500, 501, 900)] <- NA
  f <- damterra:::.route(z, 40, 50, 1, 1)
  to <- f$to
  at <- which(!is.na(z))
  for (i in seq_len(3000)) {
    at <- to[at]
    at <- at[at > 0]
    if (!length(at)) break
  }
  expect_length(at, 0)
  expect_true(all(f$filled >= z, na.rm = TRUE))
})

test_that("a closed valley drains entirely to a dam across its mouth", {
  dem <- closed_valley()
  m <- dam_model(dem, rbind(c(5, 12), c(5, 49)), c(20, 30.5))
  a <- dam_catchment(m)
  expect_true(a$complete)
  # Between the ridges (y within 20 m) from the dam to the head at x = 50.
  expect_equal(a$area_m2, 45 * 41, tolerance = 0.03)
  expect_equal(terra::expanse(a$outline, transform = FALSE), a$area_m2)
  up <- dam_model(dem, rbind(c(25, 12), c(25, 49)), c(40, 30.5))
  expect_lt(dam_catchment(up)$area_m2, a$area_m2)
})

test_that("a drainage area cut by the data edge is flagged", {
  v <- example_valley()
  m <- dam_model(v$dem, v$dam, v$upstream)
  expect_warning(a <- dam_catchment(m), "minimum")
  expect_false(a$complete)
  expect_output(print(a), "at least")
})
