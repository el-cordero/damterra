test_that("points along a straight dam change nothing", {
  v <- example_valley()
  a <- dam_model(v$dem, v$dam, v$upstream)
  line <- rbind(v$dam[1, ], c(500430, 4000601), c(500430, 4000722.3), v$dam[2, ])
  for (d in list(line, line[4:1, ])) {
    b <- dam_model(v$dem, d, v$upstream)
    expect_equal(b$capacity_m3, a$capacity_m3)
    expect_equal(b$length_m, a$length_m)
  }
  expect_equal(suppressWarnings(dam_catchment(b)$area_m2),
               suppressWarnings(dam_catchment(a)$area_m2))
})

test_that("a three-sided dam on a plane holds what geometry says", {
  # Ground rises 0.1 m per metre to the east. A U-shaped dam, open uphill, 40 m
  # wide holds a wedge: volume = width x depth^2 / (2 x slope).
  z <- matrix(rep(0.1 * (1:120), each = 80), 80)
  r <- grid_from(z)
  dam <- rbind(c(90, 20), c(10, 20), c(10, 60), c(90, 60))
  m <- dam_model(r, dam, c(50, 40))
  # The lowest cell centre is 0.05 m above the bed line at the dam.
  h <- m$base_m + 4
  s <- stage_storage(m, h)
  d <- h - 0.1 * 10.5 + 0.05
  expect_equal(s$volume_m3, 40 * d^2 / 0.2, tolerance = 0.03)
  expect_equal(s$area_m2, 40 * d / 0.1, tolerance = 0.03)
  # Facing downhill, the same dam holds nothing.
  expect_error(dam_model(r, dam, c(5, 40)), "No pool")
})

test_that("bent dams agree with WhiteboxTools", {
  skip_on_cran()
  skip_if_not(whitebox_ready(), "WhiteboxTools is not installed")
  v <- example_valley()
  bent <- rbind(v$dam[1, ], c(500470, 4000600), c(500480, 4000680), v$dam[2, ])
  m <- dam_model(v$dem, bent, v$upstream)
  h <- m$base_m + c(0.5, 0.9) * (m$limit_m - m$base_m)
  expect_equal(stage_storage(m, h, engine = "whitebox")$volume_m3,
               stage_storage(m, h)$volume_m3, tolerance = 0.001)
  expect_equal(suppressWarnings(dam_catchment(m, engine = "whitebox")$area_m2),
               suppressWarnings(dam_catchment(m)$area_m2), tolerance = 0.005)
})

test_that("impossible shapes are refused", {
  v <- example_valley()
  loop <- rbind(c(500430, 4000475), c(500430, 4000805), c(500480, 4000805), c(500400, 4000600))
  expect_error(dam_model(v$dem, loop, v$upstream), "crosses itself")
  expect_error(dam_model(v$dem, v$dam[c(1, 1), ], v$upstream), "two different points")
})

test_that("the upstream side is worked out from the valley floor", {
  v <- example_valley()
  expect_message(a <- dam_model(v$dem, v$dam), "Upstream side")
  expect_equal(a$capacity_m3, dam_model(v$dem, v$dam, v$upstream)$capacity_m3)
})

test_that("a spike that crosses a link twice does not cut it", {
  dam <- rbind(c(6, 1.5), c(6, 4.9), c(6.8, 5), c(6, 5.1), c(6, 7.5))
  m <- dam_model(grid_from(box()), dam, box_up)
  expect_equal(m$capacity_m3, 90)
  expect_equal(m$base_m, 1)
})
