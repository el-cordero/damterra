test_that("fill matches exact volumes in a V-shaped valley", {
  # Level bed, sides rising at 0.1. A crest H above the bed is 20 H long, and the exact
  # fill is L (H C / 2 + H^2 S / 6) with crest width C and S the sum of both slopes.
  for (turn in c(0, 0.5, pi / 4)) {
    r <- terra::rast(nrows = 300, ncols = 300, xmin = -300, xmax = 300, ymin = -300, ymax = 300,
                     crs = "EPSG:32611")
    xy <- terra::xyFromCell(r, seq_len(terra::ncell(r)))
    z <- 100 + 0.1 * abs(-xy[, 1] * sin(turn) + xy[, 2] * cos(turn))
    u <- c(-sin(turn), cos(turn))
    f <- .fill_volume(r, z, rbind(-120 * u, 120 * u), 1, c(105, 109), dam_design())
    H <- c(6, 10)
    expect_equal(f$fill_m3, 20 * H * (H * 3 / 2 + H^2 * 5.5 / 6), tolerance = 0.004)
    expect_equal(f$crest_length_m, 20 * H, tolerance = 0.005)
    expect_equal(f$footprint_m2, 20 * H * (3 + H * 5.5 / 2), tolerance = 0.006)
    # Upstream face below the water, 1 m under the crest: C / 2 beside the axis and
    # a 3:1 slope. Integrated over depth h below the water line.
    d <- H - 1
    expect_equal(f$displaced_m3, 2 / 0.1 * (d^2 / 2 * (1.5 + 3) + d^3 * 3 / 6), tolerance = 0.01)
    expect_equal(f$height_m, H, tolerance = 0.03)
    expect_true(all(f$closed))
  }
})

test_that("a vertical wall has the volume of its face", {
  v <- example_valley()
  m <- dam_model(v$dem, v$dam, v$upstream)
  a <- embankment(m, 110, dam_design(0, 1, 0, 0))
  b <- embankment(m, 110, dam_design(0, 2, 0, 0))
  expect_equal(b$fill_m3, 2 * a$fill_m3, tolerance = 0.01)
  # The wall's face is the area between the ground and the crest along the axis.
  s <- seq(0, m$length_m, by = 0.25)
  g <- .bilinear(v$dem, terra::values(v$dem, mat = FALSE), cbind(500430, 4000475 + s))
  expect_equal(a$fill_m3, sum(pmax(0, 110 - g)) * 0.25, tolerance = 0.01)
})

test_that("net storage and fill agree with every LOCASIN dam", {
  L <- locasin_dams()
  d <- L$dams
  id <- if (identical(Sys.getenv("NOT_CRAN"), "true")) d$id else seq(3, 106, 12)
  e <- do.call(rbind, lapply(id, function(i) {
    line <- locasin_dam(i)
    m <- dam_model(L$dem, line$dam, line$upstream)
    embankment(m, min(d$crest_m[i], m$limit_m), dam_design(0, 3, 2, 2))
  }))
  net <- e$net_storage_m3 / d$net_volume_m3[id] - 1
  expect_lt(max(abs(net)), 0.012)
  expect_lt(abs(median(net)), 0.003)
  # LOCASIN shapes its embankment from whole 5 m cells, so fill is looser.
  fill <- e$fill_m3 / d$fill_m3[id] - 1
  expect_lt(abs(median(fill)), 0.12)
  expect_true(all(fill > -0.06 & fill < 0.32))
})

test_that("short dams are lengthened to the crest, and gaps are reported", {
  v <- example_valley()
  short <- rbind(c(500430, 4000560), c(500430, 4000730))
  m <- dam_model(v$dem, short, v$upstream)
  long <- dam_model(v$dem, v$dam, v$upstream)
  h <- m$limit_m
  a <- embankment(m, h)
  b <- embankment(long, h)
  expect_true(a$closed)
  expect_equal(a$fill_m3, b$fill_m3, tolerance = 0.01)
  # Low ground beyond the end that closes at a lower crest is left out.
  two <- embankment(m, c(h - 6, h))
  expect_equal(two$fill_m3[1], embankment(m, h - 6)$fill_m3, tolerance = 0.01)
  plain <- grid_from(matrix(rep(100 + 0.1 * (1:60), each = 60), 60), 2)
  bowl <- terra::values(plain)
  expect_false(.fill_volume(plain, c(bowl), rbind(c(60, 40), c(60, 80)), -1, 108, dam_design())$closed)
})

test_that("feet and metres give the same embankment", {
  v <- example_valley()
  ft <- v$dem / 0.3048
  a <- embankment(dam_model(v$dem, v$dam, v$upstream), 111)
  b <- embankment(dam_model(ft, v$dam, v$upstream, z_unit = "ft"), 111)
  expect_equal(a, b, tolerance = 1e-6)
  r <- terra::rast(ncols = 360, nrows = 176, xmin = 5e6, xmax = 5e6 + 1800 / 0.3048,
                   ymin = 2e6, ymax = 2e6 + 880 / 0.3048, crs = "EPSG:2225")
  terra::values(r) <- terra::values(v$dem)
  k <- 1 / terra::linearUnits(r)
  terra::ext(r) <- terra::ext(5e6, 5e6 + 1800 * k, 2e6, 2e6 + 880 * k)
  move <- function(p) cbind(5e6 + (p[, 1] - 500000) * k, 2e6 + (p[, 2] - 4000200) * k)
  c3 <- embankment(dam_model(r, move(v$dam), move(matrix(v$upstream, 1))), 111)
  expect_equal(c3$fill_m3, a$fill_m3, tolerance = 0.002)
  expect_equal(c3$net_storage_m3, a$net_storage_m3, tolerance = 0.002)
})

test_that("designs are checked", {
  expect_error(dam_design(crest_width_m = 0, slope_up = 0, slope_down = 0), "crest width")
  expect_error(dam_design(slope_up = -1), "non-negative")
  expect_output(print(dam_design()), "3:1 upstream")
  v <- example_valley()
  m <- dam_model(v$dem, v$dam, v$upstream)
  expect_error(embankment(m, 110, list()), "dam_design")
  u <- us_units(embankment(m, 110))
  expect_equal(u$fill_yd3, embankment(m, 110)$fill_m3 / 0.9144^3)
})

test_that("each dam type has its own defaults and checks its dimensions", {
  expect_equal(unlist(dam_design()[c("crest_width_m", "slope_up", "slope_down", "embedment_m")]),
               c(crest_width_m = 3, slope_up = 3, slope_down = 2.5, embedment_m = 0))
  s <- dam_design(type = "sheet")
  expect_true(.thin_wall(s))
  expect_output(print(s), "sheet pile wall: 1 m freeboard, 0.01 m thick, vertical upstream")
  expect_output(print(dam_design(type = "wall", crest_m = 110)), "wall: crest at 110 m")
  expect_error(dam_design(type = "sheet", slope_up = 1), "vertical faces")
  expect_error(dam_design(crest_m = NA), "crest_m")
  expect_error(dam_design(embedment_m = -1), "embedment_m")
  expect_error(dam_design(type = "arch"), "should be one of")
})

test_that("walls and sheets are measured from their face", {
  v <- example_valley()
  m <- dam_model(v$dem, v$dam, v$upstream)
  z <- seq(0, m$length_m, by = 0.25)
  g <- .bilinear(v$dem, terra::values(v$dem, mat = FALSE), cbind(500430, 4000475 + z))
  face <- sum(pmax(0, 111 - g)) * 0.25
  wet <- sum(pmax(0, 110 - g)) * 0.25
  # Thinner than a cell: thickness times face. Thicker: sampled. Both agree.
  thin <- embankment(m, 110, dam_design(type = "sheet", crest_width_m = 0.02, embedment_m = 4))
  expect_equal(thin$face_m2, face, tolerance = 0.003)
  expect_equal(thin$fill_m3, 0.02 * face, tolerance = 0.003)
  expect_equal(thin$displaced_m3, 0.01 * wet, tolerance = 0.003)
  expect_equal(thin$sheet_m2, thin$face_m2 + 4 * thin$crest_length_m)
  expect_equal(thin$foundation_m3, 4 * 0.02 * thin$crest_length_m)
  one <- embankment(m, 110, dam_design(type = "wall", crest_width_m = 4.99, slope_down = 0))
  two <- embankment(m, 110, dam_design(type = "wall", crest_width_m = 5.01, slope_down = 0))
  expect_equal(one$fill_m3 / 4.99, two$fill_m3 / 5.01, tolerance = 0.03)
  expect_true(is.na(one$sheet_m2))
  # A battered wall in a V-shaped valley: L (H C / 2 + H^2 S / 6).
  for (turn in c(0, 0.5, pi / 4)) {
    r <- terra::rast(nrows = 300, ncols = 300, xmin = -300, xmax = 300, ymin = -300, ymax = 300,
                     crs = "EPSG:32611")
    xy <- terra::xyFromCell(r, seq_len(terra::ncell(r)))
    u <- c(-sin(turn), cos(turn))
    f <- .fill_volume(r, 100 + 0.1 * abs(xy %*% u)[, 1], rbind(-120 * u, 120 * u), 1, 109,
                      dam_design(type = "wall", crest_width_m = 2, slope_down = 0.75))
    expect_equal(f$fill_m3, 200 * (10 * 2 / 2 + 100 * 0.75 / 6), tolerance = 0.005)
  }
})

test_that("a fixed crest does not follow the water", {
  v <- example_valley()
  m <- dam_model(v$dem, v$dam, v$upstream)
  a <- embankment(m, c(108, 110, 112), dam_design(crest_m = 111))
  expect_equal(a$crest_m, rep(111, 3))
  expect_equal(a$freeboard_m, c(3, 1, -1))
  expect_equal(a$fill_m3, rep(embankment(m, 110)$fill_m3, 3))
  # Depths and candidate sites have no single crest, so freeboard applies there.
  expect_equal(compare_depths(m, 8, design = dam_design(crest_m = 111))$crest_m, m$base_m + 9)
})

test_that("the footprint covers the measured area", {
  v <- example_valley()
  for (dam in list(v$dam, rbind(v$dam[1, ], c(500380, 4000640), v$dam[2, ]))) {
    m <- dam_model(v$dem, dam, v$upstream)
    for (d in list(dam_design(), dam_design(type = "wall", crest_width_m = 6),
                   dam_design(type = "sheet", crest_width_m = 0.5))) {
      f <- dam_footprint(m, 112, d)
      expect_true(all(terra::is.valid(f)))
      expect_equal(sum(terra::expanse(f, transform = FALSE)), embankment(m, 112, d)$footprint_m2,
                   tolerance = 0.02)
      expect_equal(f$type, d$type)
    }
  }
  expect_equal(embankment(m, m$base_m + 0.01, dam_design(crest_m = 90))$fill_m3, 0)
  expect_error(dam_footprint(m, m$base_m + 0.01, dam_design(crest_m = 90)), "below the ground")
})

test_that("dams of different type are compared side by side", {
  v <- example_valley()
  a <- dam_model(v$dem, v$dam, v$upstream)
  b <- dam_model(v$dem, cbind(c(500560, 500560), c(4000560, 4000830)), c(500640, 4000700))
  d <- compare_dams(list(Lower = a, b), volume = 200, unit = "acre-ft",
                    design = list(dam_design(), dam_design(type = "sheet")))
  expect_equal(d$name, c("Lower", "Dam 2"))
  expect_equal(d$status, c("ok", "exceeds limit"))
  expect_equal(d$storage_m3[1], convert_units(200, "acre-ft", "m3"))
  expect_true(all(is.na(d[2, c("level_m", "fill_m3", "sheet_m2", "area_m2", "closed")])))
  expect_equal(d$capacity_m3, c(a$capacity_m3, b$capacity_m3))
  e <- compare_dams(a, level_m = 110)
  expect_equal(e$fill_m3, embankment(a, 110)$fill_m3)
  expect_error(compare_dams(list(a, b)), "either `volume` or `level_m`")
  expect_error(compare_dams(list(a, b), volume = c(1, 2, 3)), "one per dam")
  expect_error(compare_dams(list(a, 1), volume = 1), "dam_model")
  f <- tempfile(fileext = ".png")
  grDevices::png(f, 900, 600)
  expect_silent(plot(d))
  expect_silent(plot(a, 110, design = dam_design()))
  for (t in c("embankment", "wall", "sheet"))
    expect_silent(plot(a, 110, type = "profile", design = dam_design(type = t, embedment_m = 2)))
  expect_silent(plot(compare_depths(a, n = 4, design = dam_design(type = "sheet")), "us"))
  grDevices::dev.off()
  u <- us_units(e)
  expect_true(all(c("fill_yd3", "sheet_ft2") %in% names(u)))
})
