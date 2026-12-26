# These run only where the optional WhiteboxTools program is installed.
skip_without_whitebox <- function() {
  skip_on_cran()
  skip_if_not(whitebox_ready(), "WhiteboxTools is not installed")
}

test_that("the engine can be set for a session", {
  old <- options(damterra.engine = "nonsense")
  on.exit(options(old))
  m <- dam_model(grid_from(box()), box_dam, box_up)
  expect_error(stage_storage(m), "engine")
})

test_that("both engines measure the same pool", {
  skip_without_whitebox()
  v <- example_valley()
  m <- dam_model(v$dem, v$dam, v$upstream)
  h <- c(m$base_m, 105, 110, 116)
  expect_equal(stage_storage(m, h, engine = "whitebox"), stage_storage(m, h),
               tolerance = 1e-6)
  b <- locasin_case(1)
  m <- dam_model(b$dem, b$dam, b$upstream)
  expect_equal(stage_storage(m, 361, engine = "whitebox")$volume_m3,
               stage_storage(m, 361)$volume_m3, tolerance = 0.005)
})

test_that("both engines fill hollows identically", {
  skip_without_whitebox()
  b <- locasin_case(1)
  expect_equal(values_of(condition_dem(b$dem, engine = "whitebox")),
               values_of(condition_dem(b$dem, engine = "native")))
})

test_that("both engines find the same drainage area", {
  skip_without_whitebox()
  for (i in 1:2) {
    b <- locasin_case(i)
    m <- dam_model(b$dem, b$dam, b$upstream)
    a <- suppressWarnings(dam_catchment(m, engine = "native"))
    w <- suppressWarnings(dam_catchment(m, engine = "whitebox"))
    expect_equal(w$area_m2, a$area_m2, tolerance = 0.005)
  }
})

test_that("breaching opens a road embankment that filling would keep", {
  skip_without_whitebox()
  z <- matrix(rep(seq(2, 1, length.out = 40), each = 21), 21) + abs(row(diag(21))[, 1] - 11) * 0.2
  z[, 20] <- z[, 20] + 3
  r <- grid_from(z)
  fill <- condition_dem(r, "fill", engine = "whitebox")
  cut <- condition_dem(r, "breach", engine = "whitebox")
  expect_gt(max(values_of(fill - r)), 0.3)
  expect_lt(max(values_of(cut - r)), 0.1)
  expect_lt(min(values_of(cut - r)), -1)
})

test_that("dam length in the site index is a real length, not a cell count", {
  skip_without_whitebox()
  v <- example_valley()
  fine <- impoundment_index(v$dem, 200)
  coarse <- impoundment_index(terra::aggregate(v$dem, 2), 200)
  top <- function(x) max(values_of(x$dam_height_m), na.rm = TRUE)
  expect_equal(top(coarse), top(fine), tolerance = 0.1)
  expect_named(fine, c("mean_depth_m", "max_depth_m", "volume_m3", "area_m2", "dam_height_m"))
})
