test_that("runoff volumes match hand calculation", {
  # One acre-inch is 43,560 x 144 / 231 gallons.
  one <- storm_runoff(1, 1, 1, volume_unit = "gal")
  expect_equal(one$runoff, 43560 * 144 / 231)
  a <- storm_runoff(100, c(2, 4), 0.5, credit = 3)
  expect_equal(a$runoff, 100 * c(2, 4) * 0.5 * 43560 * 144 / 231 / 1e6)
  expect_equal(a$required, pmax(0, a$runoff - 3))
  expect_equal(a$credit, pmin(a$runoff, 3))
  # 10 mm on 1 ha is 100 cubic metres.
  expect_equal(storm_runoff(1, 10, 1, area_unit = "ha", rain_unit = "mm",
                            volume_unit = "m3")$runoff, 100)
  expect_error(storm_runoff(1, 1, 1.01), "between 0 and 1")
  expect_error(storm_runoff(-1, 1, 1), "positive")
})

test_that("unit conversion is right and refuses nonsense", {
  expect_equal(convert_units(1, "acre-ft", "gal"), 325851.4286, tolerance = 1e-8)
  expect_equal(convert_units(1, "acre-ft", "ft3"), 43560)
  expect_equal(convert_units(convert_units(5, "MG", "m3"), "m3", "MG"), 5)
  expect_error(convert_units(1, "m", "m2"), "Cannot convert")
  expect_error(convert_units(1, "furlong", "m"), "Unknown unit")
  u <- us_units(data.frame(level_m = 0.3048, area_m2 = 4046.8564224, volume_m3 = 3785.411784))
  expect_equal(unlist(u), c(level_ft = 1, area_acre = 1, volume_MG = 1))
})

test_that("bad input gives a clear message", {
  r <- grid_from(box())
  expect_error(dam_model(grid_from(box(), crs = "EPSG:4326"), box_dam, box_up), "projected")
  expect_error(dam_model(r, box_dam, c(6, 4)), "too close")
  expect_error(dam_model(r, rbind(c(6, -5), c(6, 7)), box_up), "inside")
  expect_error(dam_model(r, box_dam, box_up, z_unit = "feet"), "z_unit")
  expect_error(dam_model("no-such-file.tif", box_dam, box_up), "not found")
  expect_error(dam_model(r, box_dam, box_up, max_cells = 10), "max_cells")
  expect_error(stage_storage(list()), "dam_model")
  m <- dam_model(r, box_dam, box_up)
  expect_error(stage_storage(m, engine = "magic"), "engine")
  expect_error(condition_dem(r, "breach", engine = "native"), "whitebox")
})

test_that("line and point layers are accepted and reprojected", {
  v <- example_valley()
  crs <- terra::crs(v$dem)
  line <- terra::vect(v$dam, type = "lines", crs = crs)
  point <- terra::vect(matrix(v$upstream, 1), crs = crs)
  a <- dam_model(v$dem, v$dam, v$upstream)
  b <- dam_model(v$dem, terra::project(line, "EPSG:4326"), terra::project(point, "EPSG:4326"))
  expect_equal(b$capacity_m3, a$capacity_m3, tolerance = 1e-6)
})

test_that("models print and plot", {
  v <- example_valley()
  m <- dam_model(v$dem, v$dam, v$upstream)
  expect_output(print(m), "Maximum water surface")
  f <- open_pdf()
  on.exit(unlink(f))
  for (type in c("map", "section", "curve")) expect_no_error(plot(m, 112, type = type))
  expect_no_error(plot(m, m$base_m))
  expect_no_error(plot(find_dam_sites(v$dem, volume = 1e5, max_length = 300, spacing = 200,
                                      angles = 0)))
  set.seed(1)
  u <- dam_uncertainty(m, 1e5, runs = 5)
  for (unit in c("m", "ft")) expect_no_error(plot(u, unit))
  grDevices::dev.off()
  expect_gt(file.size(f), 1000)
})
