# The example valley with a road embankment 8 m high across it.
with_road <- function() {
  v <- example_valley()
  x <- terra::xyFromCell(v$dem, seq_len(terra::ncell(v$dem)))[, 1]
  z <- values_of(v$dem)
  i <- x > 500600 & x < 500612
  z[i] <- pmax(z[i], min(z[i]) + 8)
  terra::values(v$dem) <- z
  v
}

test_that("a hidden culvert is found and restores the storage", {
  plain <- example_valley()
  road <- with_road()
  s <- suggest_culverts(road$dem)
  expect_equal(s$length_m[1], 15)
  expect_gt(s$hollow_m3[1], 10 * s$hollow_m3[2])
  open <- dam_model(road$dem, road$dam, road$upstream, culverts = s[1])
  shut <- dam_model(road$dem, road$dam, road$upstream)
  free <- dam_model(plain$dem, plain$dam, plain$upstream)
  h <- 112
  v <- vapply(list(free, open, shut), function(m) stage_storage(m, h)$volume_m3, 0)
  expect_lt(v[3], 0.8 * v[1])
  expect_equal(v[2], v[1], tolerance = 0.05)
  # The embankment still takes up room.
  expect_lt(v[2], v[1])
  expect_output(print(open), "Open culverts")
})

test_that("a culvert opens at the higher of its two ends", {
  z <- matrix(9, 9, 12)
  z[4:6, 6:8] <- 1
  z[4:6, 2:4] <- 2
  z[5, 9:12] <- 0
  m <- dam_model(grid_from(z), rbind(c(8, 1.5), c(8, 7.5)), c(6.5, 4.5),
                 culverts = c(5.5, 4.5, 3.5, 4.5))
  expect_equal(stage_storage(m, c(2, 3, 5))$volume_m3, c(9, 18 + 9, 36 + 27))
  # Cut into the terrain, the opening lies at the same level.
  z <- values_of(m$dem)
  burnt <- damterra:::.burn_gates(m$dem, z, m$gates)
  expect_true(any(burnt < z))
  expect_equal(unique(burnt[burnt < z]), 2)
})

test_that("culverts can be given as layers and are checked", {
  road <- with_road()
  s <- suggest_culverts(road$dem)[1]
  a <- dam_model(road$dem, road$dam, road$upstream, culverts = s)
  g <- terra::crds(s)
  b <- dam_model(road$dem, road$dam, road$upstream, culverts = matrix(c(t(g)), 1))
  expect_equal(a$capacity_m3, b$capacity_m3)
  expect_error(dam_model(road$dem, road$dam, road$upstream,
                         culverts = c(500400, 4000640, 500460, 4000640)), "through the dam")
  expect_error(dam_model(road$dem, road$dam, road$upstream, culverts = 1:3), "four-column")
})

test_that("both engines treat culverts alike", {
  skip_on_cran()
  skip_if_not(whitebox_ready(), "WhiteboxTools is not installed")
  road <- with_road()
  m <- dam_model(road$dem, road$dam, road$upstream, culverts = suggest_culverts(road$dem)[1])
  h <- c(105, 109, 113)
  expect_equal(stage_storage(m, h, engine = "whitebox"), stage_storage(m, h), tolerance = 1e-6)
})
