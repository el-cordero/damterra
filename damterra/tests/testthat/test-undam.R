# A dam of known shape is built into terrain and taken out again.
with_dam <- function(dem, x, crest, half = 3, slope = 2.5) {
  away <- abs(terra::init(dem, "x") - x)
  max(dem, crest - terra::clamp(away - half, lower = 0) / slope)
}
rmse <- function(a, b, where) sqrt(mean((values_of(a) - values_of(b))[where]^2))

channel <- function(crs = "EPSG:32611") {
  r <- terra::rast(xmin = 0, xmax = 400, ymin = 0, ymax = 300, res = 2, crs = crs)
  xy <- terra::xyFromCell(r, seq_len(terra::ncell(r)))
  terra::values(r) <- 100 - 0.01 * xy[, 1] + 0.25 * abs(xy[, 2] - 150)
  r
}

test_that("a dam across a straight valley is removed almost exactly", {
  truth <- channel()
  lidar <- with_dam(truth, 200, 118)
  dam <- rbind(c(200, 66), c(200, 234))
  inside <- values_of(lidar - truth) > 0.01
  for (m in c("slope", "valley", "surface")) {
    out <- undam(lidar, dam, m, details = TRUE)
    # A smooth surface cannot follow the sharp floor of this valley.
    smooth <- m == "surface"
    expect_lt(rmse(out$ground, truth, inside), if (smooth) 1.5 else 0.05)
    expect_equal(out$summary$removed_m3, sum(values_of(lidar - truth)) * 4, tolerance = if (smooth) 0.15 else 0.005)
    expect_equal(out$summary$method, m)
  }
  expect_lt(rmse(undam(lidar, dam, width_m = 60), truth, inside), 0.05)
  g <- undam(lidar, dam)
  a <- dam_model(g, dam, c(100, 150))
  b <- dam_model(truth, dam, c(100, 150))
  expect_equal(stage_storage(a, 99.8)$volume_m3, stage_storage(b, 99.8)$volume_m3, tolerance = 0.02)
})

test_that("nothing changes outside the footprint, and the ground is never raised", {
  truth <- channel()
  lidar <- with_dam(truth, 200, 118)
  names(lidar) <- "elevation"
  out <- undam(lidar, rbind(c(200, 66), c(200, 234)), "surface", details = TRUE)
  expect_true(terra::compareGeom(out$ground, lidar))
  expect_identical(names(out$ground), "elevation")
  hit <- !is.na(values_of(terra::rasterize(out$footprint, lidar)))
  d <- values_of(lidar - out$ground)
  expect_equal(max(abs(d[!hit])), 0)
  expect_gte(min(d), 0)
  expect_equal(out$footprint$area_m2, out$summary$area_m2)
  expect_equal(sum(terra::expanse(out$footprint, transform = FALSE)), out$summary$area_m2, tolerance = 1e-6)
  expect_named(out$section, c("distance_m", "present_m", "after"))
})

test_that("the valley method follows a stream that crosses at an angle", {
  r <- channel()
  xy <- terra::xyFromCell(r, seq_len(terra::ncell(r)))
  terra::values(r) <- 100 - 0.01 * xy[, 1] + 0.25 * abs(xy[, 2] - 150 - 0.35 * (xy[, 1] - 200))
  lidar <- with_dam(r, 200, 118)
  dam <- rbind(c(200, 66), c(200, 234))
  inside <- values_of(lidar - r) > 0.01
  a <- undam(lidar, dam, "valley", width_m = 60)
  b <- undam(lidar, dam, "slope", width_m = 60)
  expect_lt(rmse(a, r, inside), 0.5 * rmse(b, r, inside))
})

test_that("a dam with a bend and a dam drawn the other way are removed", {
  truth <- channel()
  dam <- rbind(c(200, 66), c(180, 150), c(200, 234))
  b <- .beside(dam, terra::xyFromCell(truth, seq_len(terra::ncell(truth))))
  body <- truth
  terra::values(body) <- 118 - pmax(0, b$distance - 3) / 2.5
  lidar <- max(truth, body)
  inside <- values_of(lidar - truth) > 0.01
  one <- undam(lidar, dam, width_m = c(60, 55))
  two <- undam(lidar, dam[3:1, ], width_m = c(55, 60))
  expect_lt(rmse(one, truth, inside & !b$past), 0.8)
  expect_equal(values_of(one), values_of(two), tolerance = 1e-6)
})

test_that("a survey replaces the ground, from a raster, contours or points", {
  truth <- channel()
  lidar <- with_dam(truth, 200, 118)
  dam <- rbind(c(200, 66), c(200, 234))
  inside <- values_of(lidar - truth) > 0.01
  expect_lt(rmse(undam(lidar, dam, "survey", survey = truth), truth, inside), 1e-4)
  expect_lt(rmse(undam(lidar, dam, "survey", survey = truth + 2, offset = -2), truth, inside), 1e-4)
  expect_lt(rmse(undam(lidar, dam, "survey", survey = truth + 2, offset = "fit"), truth, inside), 1e-4)
  coarse <- terra::aggregate(truth, 5)
  expect_lt(rmse(undam(lidar, dam, "survey", survey = coarse), truth, inside), 0.6)
  lines <- terra::as.contour(truth, levels = seq(98, 130, 2))
  names(lines) <- "z"
  expect_lt(rmse(undam(lidar, dam, "survey", survey = lines), truth, inside), 0.6)
  p <- terra::spatSample(truth, 1500, "regular", as.points = TRUE)
  names(p) <- "z"
  p$id <- as.numeric(seq_len(nrow(p)))
  expect_error(undam(lidar, dam, "survey", survey = p), "field")
  expect_lt(rmse(undam(lidar, dam, "survey", survey = p, field = "z"), truth, inside), 0.6)
})

test_that("elevations in feet and maps in feet give the same result", {
  truth <- channel()
  lidar <- with_dam(truth, 200, 118)
  dam <- rbind(c(200, 66), c(200, 234))
  a <- undam(lidar, dam, details = TRUE)
  b <- undam(lidar / 0.3048, dam, z_unit = "ft", details = TRUE)
  expect_equal(values_of(b$ground) * 0.3048, values_of(a$ground), tolerance = 1e-6)
  expect_equal(b$summary$removed_m3, a$summary$removed_m3, tolerance = 1e-6)
})

test_that("a footprint polygon sets the area", {
  truth <- channel()
  lidar <- with_dam(truth, 200, 118)
  dam <- rbind(c(200, 66), c(200, 234))
  box <- terra::vect("POLYGON ((140 60, 260 60, 260 240, 140 240, 140 60))", crs = terra::crs(lidar))
  inside <- values_of(lidar - truth) > 0.01
  for (m in c("slope", "surface")) {
    out <- undam(lidar, dam, m, footprint = box, details = TRUE)
    expect_equal(out$summary$area_m2, 120 * 180)
    expect_lt(rmse(out$ground, truth, inside), if (m == "surface") 1.5 else 0.05)
  }
  expect_error(undam(lidar, dam, footprint = box, width_m = 10), "not both")
})

test_that("methods can be compared and drawn", {
  v <- example_valley()
  lidar <- with_dam(v$dem, v$dam[1, 1], 114)
  x <- compare_undam(lidar, v$dam, survey = v$dem)
  expect_s3_class(x, "undam_comparison")
  expect_identical(x$summary$method, c("slope", "valley", "surface", "survey"))
  expect_identical(names(x$ground), x$summary$method)
  expect_equal(values_of(x$ground[["valley"]]), values_of(undam(lidar, v$dam, "valley")))
  expect_equal(x$summary$removed_m3[4], sum(values_of(lidar - v$dem)) * 25, tolerance = 0.01)
  expect_output(print(x), "removed with 4 methods")
  f <- open_pdf()
  expect_invisible(plot(x))
  expect_invisible(plot(x, units = "us"))
  grDevices::dev.off()
  unlink(f)
})

test_that("bad input is refused with advice", {
  truth <- channel()
  lidar <- with_dam(truth, 200, 118)
  dam <- rbind(c(200, 66), c(200, 234))
  expect_error(undam(truth, dam + 1000), "outside")
  expect_error(undam(lidar, dam, width_m = c(1, 2, 3)), "one or two")
  expect_error(undam(lidar, dam, "survey"), "needs `survey`")
  expect_error(undam(lidar, dam, "slope", survey = truth), "only")
  expect_error(undam(lidar, dam, "survey", survey = truth, offset = "x"), "offset")
  expect_error(undam(lidar, dam, width_m = 500), "ends within the dam")
  expect_error(compare_undam(lidar, dam, methods = "dig"), "must be some of")
  flat <- truth * 0 + 100
  expect_error(undam(flat, dam), "No dam was found")
})

test_that("a bench low on the face is part of the dam", {
  truth <- terra::rast(xmin = 0, xmax = 400, ymin = 0, ymax = 300, res = 2, crs = "EPSG:32611")
  xy <- terra::xyFromCell(truth, seq_len(terra::ncell(truth)))
  terra::values(truth) <- 100 + pmax(0, abs(xy[, 2] - 150) - 60) * 0.5
  # Along one half of the dam, the face has a bench 14 m wide, 3 m above the floor.
  out <- pmax(0, abs(xy[, 1] - 200) - 3)
  plain <- 120 - out / 3
  bench <- ifelse(out < 51, 120 - out / 3, ifelse(out < 65, 103, 103 - (out - 65) / 2))
  body <- truth
  terra::values(body) <- ifelse(xy[, 1] < 200 & xy[, 2] < 150, bench, plain)
  lidar <- max(truth, body)
  inside <- values_of(lidar - truth) > 0.01
  g <- undam(lidar, rbind(c(200, 50), c(200, 250)), details = TRUE)
  expect_equal(g$summary$removed_m3, sum(values_of(lidar - truth)) * 4, tolerance = 0.02)
  expect_lt(rmse(g$ground, truth, inside), 0.3)
})

test_that("the channel of a former stream is cut into the ground", {
  truth <- terra::rast(xmin = 0, xmax = 400, ymin = 0, ymax = 300, res = 1, crs = "EPSG:32611")
  xy <- terra::xyFromCell(truth, seq_len(terra::ncell(truth)))
  floor <- 100 + pmax(0, abs(xy[, 2] - 150) - 60) * 0.5
  bed <- 97 - 0.005 * xy[, 1]
  terra::values(truth) <- pmin(floor, bed + pmax(0, abs(xy[, 2] - 170) - 10) / 2)
  lidar <- with_dam(truth, 200, 118)
  # The stream has been moved away from its old course outside the dam.
  terra::values(lidar) <- ifelse(abs(xy[, 1] - 200) > 65, pmax(floor, values_of(lidar)), values_of(lidar))
  dam <- rbind(c(200, 54), c(200, 246))
  inside <- values_of(lidar - truth) > 0.01 & abs(xy[, 1] - 200) < 45
  line <- rbind(c(120, 170), c(280, 170))
  flat <- undam(lidar, dam, width_m = 66)
  cut <- undam(lidar, dam, width_m = 66, stream = line, stream_width_m = 20, stream_bed = c(96.4, 95.6), details = TRUE)
  expect_gt(rmse(flat, truth, inside), 0.8)
  expect_lt(rmse(cut$ground, truth, inside), 0.1)
  expect_equal(cut$summary$lowest_ground_m, 96, tolerance = 0.001)
  # In feet, and with the bed read from the present stream.
  ft <- undam(lidar / 0.3048, dam, width_m = 66, z_unit = "ft", stream = line, stream_width_m = 20,
              stream_bed = c(96.4, 95.6) / 0.3048)
  expect_equal(values_of(ft) * 0.3048, values_of(cut$ground), tolerance = 1e-5)
  open <- with_dam(truth, 200, 118)
  read <- undam(open, dam, width_m = 66, stream = line, stream_width_m = 20)
  expect_lt(rmse(read, truth, inside), 0.1)
  x <- compare_undam(lidar, dam, c("slope", "valley"), width_m = 66, stream = line, stream_bed = 96)
  expect_equal(x$summary$lowest_ground_m, c(96, 96), tolerance = 0.001)
  expect_error(undam(lidar, dam, width_m = 66, stream = rbind(c(200, 170), c(300, 170))), "outside the dam")
  expect_error(undam(lidar, dam, width_m = 66, stream = line, stream_bed = 1:3), "one or two")
  expect_error(undam(lidar, dam, width_m = 66, stream = rbind(c(10, 10), c(10, 90)), stream_bed = 96), "does not cross")
  expect_error(undam(lidar, dam, width_m = 66, stream = 5), "`stream`")
})
