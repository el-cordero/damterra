# Valley with one narrow gap at x = 600, so the best dam is known beforehand.
gap_valley <- function() {
  r <- terra::rast(ncols = 240, nrows = 120, xmin = 0, xmax = 1200, ymin = 0, ymax = 600,
                   crs = "EPSG:32611")
  xy <- terra::xyFromCell(r, seq_len(terra::ncell(r)))
  side <- 0.08 + 0.5 * exp(-((xy[, 1] - 600) / 60)^2)
  terra::values(r) <- 100 + 0.02 * xy[, 1] + side * abs(xy[, 2] - 300)
  r
}

test_that("the narrow gap comes first", {
  r <- gap_valley()
  s <- find_dam_sites(r, volume = 30000, max_length = 300, spacing = 40, n = 5)
  expect_s3_class(s, "dam_sites")
  expect_equal(s$table$rank, seq_len(nrow(s$table)))
  expect_lt(abs(s$table$x[1] - 580), 45)
  expect_lt(abs(s$table$y[1] - 300), 10)
  expect_true(all(diff(s$table$storage_ratio) <= 0))
  expect_output(print(s), "crossings evaluated")
  # The listed level really holds the volume.
  m <- site_model(s, 1)
  a <- stage_for_volume(m, 30000)
  expect_equal(a$status, "ok")
  expect_equal(a$depth_m, s$table$depth_m[1], tolerance = 0.02)
  expect_equal(a$area_m2, s$table$area_m2[1], tolerance = 0.03)
})

test_that("limits, exclusions and runoff are respected", {
  r <- gap_valley()
  s <- find_dam_sites(r, volume = 30000, max_length = 200, max_depth_m = 9, spacing = 40)
  expect_true(all(s$table$length_m <= 200))
  expect_true(all(s$table$depth_m <= 9))
  house <- terra::vect(matrix(c(640, 290, 660, 290, 660, 310, 640, 310), ncol = 2, byrow = TRUE),
                       type = "polygons", crs = terra::crs(r))
  kept <- find_dam_sites(r, volume = 30000, max_length = 300, spacing = 40, avoid = house)
  for (i in kept$table$rank) {
    d <- pool_depth(site_model(kept, i), kept$table$level_m[i])
    expect_true(all(is.na(terra::extract(d, house)[, 2])))
  }
  run <- find_dam_sites(r, runoff = 50, max_length = 300, spacing = 80)
  expect_equal(run$table$storage_m3, 0.05 * run$table$catchment_m2)
  expect_warning(none <- find_dam_sites(r, volume = 1e9, max_length = 100, spacing = 80),
                 "No crossing")
  expect_error(site_model(none), "No site")
  expect_error(find_dam_sites(r, max_length = 100), "either")
})

test_that("screening on a coarser copy finds the same gap", {
  r <- terra::disagg(gap_valley(), 3, method = "bilinear")
  s <- find_dam_sites(r, volume = 30000, max_length = 300, spacing = 40, n = 3,
                      coarse_cells = 3e4)
  expect_lt(abs(s$table$x[1] - 580), 45)
  expect_equal(stage_for_volume(site_model(s, 1), 30000)$depth_m, s$table$depth_m[1],
               tolerance = 0.02)
})

test_that("flow networks can be reused and are checked", {
  v <- example_valley()
  f <- flow_network(v$dem)
  m <- dam_model(v$dem, v$dam, v$upstream)
  expect_equal(suppressWarnings(dam_catchment(m, flow = f))$area_m2,
               suppressWarnings(dam_catchment(m))$area_m2)
  # Accumulated area in the channel at the dam, plus slopes that cross beside it.
  near <- terra::crop(f$area_m2, terra::ext(500425, 500435, 4000475, 4000805))
  expect_lte(max(values_of(near)), suppressWarnings(dam_catchment(m, flow = f))$area_m2)
  expect_error(dam_catchment(dam_model(terra::crop(v$dem, terra::ext(500000, 501500, 4000200,
    4001080)), v$dam, v$upstream), flow = f), "different elevation model")
})

test_that("dams are deepest at the stream they were placed on", {
  v <- example_valley()
  s <- find_dam_sites(v$dem, volume = 65, unit = "MG", max_length = 350, spacing = 50,
                      angles = c(-30, 0, 30), separation = 0, n = 30)
  t <- s$table
  expect_gt(min(t$length_m), 100)
  ground <- values_of(v$dem)[terra::cellFromXY(v$dem, as.matrix(t[c("x", "y")]))]
  expect_true(all(ground - (t$level_m - t$depth_m) <= 0.1 * t$depth_m + 1e-6))
})

test_that("every crossing has an outcome", {
  r <- gap_valley()
  s <- find_dam_sites(r, volume = 30000, max_length = 200, max_depth_m = 9, spacing = 40, n = 3)
  expect_true(all(nzchar(s$crossings$status)))
  expect_equal(sum(s$crossings$status == "selected"), nrow(s$table))
  tight <- suppressWarnings(find_dam_sites(r, volume = 30000, max_length = 20, spacing = 80))
  expect_true(any(tight$crossings$status == "no closure within the length limit"))
  f <- open_pdf()
  expect_invisible(plot(s, "crossings"))
  grDevices::dev.off()
  unlink(f)
})

test_that("fill in the table is the embankment of that site", {
  r <- gap_valley()
  s <- find_dam_sites(r, volume = 30000, max_length = 300, spacing = 60, n = 2, design = dam_design(0.5, 4, 2, 2))
  for (i in s$table$rank) {
    e <- embankment(site_model(s, i), s$table$level_m[i], s$design)
    expect_equal(e$fill_m3, s$table$fill_m3[i], tolerance = 0.03)
    expect_equal(e$storage_ratio, s$table$storage_ratio[i], tolerance = 0.03)
  }
})

test_that("a range of volumes picks the best depth at each crossing", {
  r <- gap_valley()
  s <- find_dam_sites(r, volume = c(5000, 60000), max_length = 300, spacing = 60, n = 4)
  expect_true(all(s$table$storage_m3 >= 5000 * (1 - 1e-9) & s$table$storage_m3 <= 60000 * (1 + 1e-9)))
  # No volume within the range gives the best crossing a better ratio.
  one <- s$table[1, ]
  m <- site_model(s, 1)
  h <- stage_for_volume(m, seq(5000, one$storage_m3, length.out = 5))$level_m
  expect_gte(one$storage_ratio * 1.05, max(embankment(m, h)$storage_ratio))
  expect_error(find_dam_sites(r, volume = 1:3, max_length = 100), "range")
})

test_that("reservoirs can be kept apart", {
  v <- example_valley()
  free <- find_dam_sites(v$dem, volume = 40, unit = "MG", max_length = 350, n = 8, separation = 60,
                         spacing = 60, angles = c(-20, 0, 20))
  apart <- find_dam_sites(v$dem, volume = 40, unit = "MG", max_length = 350, n = 8, separation = 60,
                          spacing = 60, angles = c(-20, 0, 20), overlap = FALSE)
  shared <- function(s) max(terra::values(Reduce(`+`, lapply(s$table$rank, function(i)
    terra::ifel(is.na(pool_depth(site_model(s, i), s$table$level_m[i])), 0, 1)))))
  expect_gt(shared(free), 1)
  expect_equal(shared(apart), 1)
  expect_lt(nrow(apart$table), nrow(free$table))
})

test_that("land classes limit and rank sites", {
  r <- gap_valley()
  town <- terra::vect(c("POLYGON ((620 200, 760 200, 760 400, 620 400, 620 200))",
                        "POLYGON ((0 0, 620 0, 620 600, 0 600, 0 0))"), crs = terra::crs(r))
  town$use <- c("settlement", "pasture")
  ask <- function(...) find_dam_sites(r, volume = 30000, max_length = 300, spacing = 40, land = town, ...)
  s <- ask(land_limits = c(settlement = 100), suited = "pasture", unsuited = "settlement")
  expect_true(any(s$crossings$status == "restricted land flooded"))
  for (i in s$table$rank) {
    a <- flooded_land(site_model(s, i), s$table$level_m[i], town)
    expect_lte(sum(a$area_m2[a$class == "settlement"]), 100)
    expect_equal(sum(a$share[a$class == "pasture"]), s$table$suited_share[i], tolerance = 0.03)
  }
  w <- ask(suited = "pasture", rank_by = c(suited_share = 0.9, storage_ratio = 0.1))
  expect_true(all(diff(w$table$score) <= 0))
  expect_gt(w$table$suited_share[1], 0.9)
  expect_error(ask(land_limits = c(lake = 1)), "no class")
  expect_error(find_dam_sites(r, volume = 1000, max_length = 100, suited = "x"), "need a `land`")
})

test_that("drainage area can be capped", {
  r <- gap_valley()
  s <- find_dam_sites(r, volume = 5000, max_length = 300, spacing = 40, max_catchment_m2 = 3e5)
  expect_true(all(s$crossings$catchment_m2 <= 3e5))
  expect_error(find_dam_sites(r, volume = 5000, max_length = 300, max_catchment_m2 = 1), "No stream")
})
