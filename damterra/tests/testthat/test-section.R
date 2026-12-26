# A straight channel with a V-shaped section, level along its axis, so that the volume of
# any section can be worked out: each metre of dam stands on level ground.
trough <- function(res = 1, floor = 100, side = 0.5) {
  r <- terra::rast(xmin = 0, xmax = 240, ymin = 0, ymax = 160, res = res, crs = "EPSG:32611")
  y <- terra::init(r, "y")
  x <- terra::init(r, "x")
  # High ground closes the valley upstream, so that the data edge is not the limit.
  max(floor + side * abs(y - 80) + 0.001 * (240 - x), 130 * (x < 4))
}
exact <- function(design, top, half) {
  h <- seq(0, half, length.out = 4001)
  a <- .section_area(design, pmax(0, top - 0.5 * h))
  2 * sum((a[-1] + a[-4001]) / 2) * h[2]
}
model <- function(r) dam_model(r, rbind(c(120, 30), c(120, 130)), c(60, 80))

test_that("points that repeat a plain slope change nothing", {
  v <- example_valley()
  m <- dam_model(v$dem, v$dam, v$upstream)
  a <- embankment(m, c(108, 112), dam_design(slope_up = 3, slope_down = 2.5))
  b <- embankment(m, c(108, 112), dam_design(slope_up = 3, slope_down = 2.5,
                                            face_up = rbind(c(6, 2), c(9, 3)), face_down = matrix(c(5, 2), 1)))
  expect_equal(a, b, tolerance = 1e-9)
  expect_equal(.section_area(dam_design(), 1:5), .section_area(dam_design(face_down = matrix(c(2.5, 1), 1)), 1:5),
               tolerance = 1e-3)
})

test_that("benched and stepped sections have the exact volume", {
  m <- model(trough())
  level <- 109
  steps <- cbind(rep(0:9, each = 2) * 1.5 + rep(c(0, 1.5), 10), rep(1:10, each = 2))
  shapes <- list(
    bench = dam_design(1, 4, 2, 2, face_down = rbind(c(8, 4), c(14, 4))),
    both = dam_design(1, 4, face_up = rbind(c(6, 3), c(10, 3.2), c(20, 8)), face_down = rbind(c(4, 2), c(16, 8))),
    stepped = dam_design(1, 3, 0, type = "wall", face_down = steps, embedment_m = 0))
  for (d in shapes) {
    q <- embankment(m, level, d)
    ground <- 100.12
    expect_equal(q$fill_m3, exact(d, 110 - ground, 25), tolerance = 0.02)
    f <- dam_footprint(m, level, d)
    expect_equal(sum(terra::expanse(f, transform = FALSE)), q$footprint_m2, tolerance = 0.03)
  }
  expect_equal(shapes$both$slope_down, 2)
  expect_equal(shapes$bench$slope_down, 2)
})

test_that("faces are measured correctly at any depth", {
  d <- dam_design(1, 4, 0, 2, face_down = rbind(c(2, 1), c(5, 1), c(5, 3), c(9, 5)))
  expect_equal(.face_drop(d, FALSE, c(0, 1, 2, 4, 5, 7, 11)), c(0, 0.5, 1, 1, 3, 4, 6))
  expect_equal(.face_line(d, FALSE, 4)[, 1], c(2, 4, 7, 7, 9))
  expect_equal(max(.face_line(d, FALSE, 6)[, 1]), 13)
  expect_equal(.section_area(dam_design(1, 2, 0, 0, face_down = rbind(c(0, 1), c(3, 1), c(3, 2))), c(1, 2)),
               c(2, 7), tolerance = 0.01)
})

test_that("a dam put back as a surface has the volume that was removed", {
  r <- trough()
  x <- terra::init(r, "x")
  lidar <- max(r, 110 - terra::clamp(abs(x - 120) - 3, lower = 0) / 2)
  out <- undam(lidar, rbind(c(120, 50), c(120, 110)), details = TRUE)
  m <- model(out$ground)
  d <- dam_design(surface = lidar)
  q <- embankment(m, 108, d)
  expect_equal(q$fill_m3, out$summary$removed_m3, tolerance = 1e-6)
  expect_equal(q$crest_m, 110, tolerance = 1e-3)
  expect_equal(q$freeboard_m, 2, tolerance = 1e-3)
  plain <- embankment(m, 108, dam_design(2, 6, 2, 2))
  expect_equal(q$fill_m3, plain$fill_m3, tolerance = 0.02)
  expect_equal(q$net_storage_m3, plain$net_storage_m3, tolerance = 0.01)
  expect_equal(sum(terra::expanse(dam_footprint(m, 108, d), transform = FALSE)), q$footprint_m2, tolerance = 1e-6)
  # A lower part of the crest limits the freeboard.
  low <- lidar
  low[terra::init(r, "y") > 78 & terra::init(r, "y") < 86] <- 107
  low <- min(low, lidar)
  low <- max(low, out$ground)
  expect_equal(embankment(m, 106, dam_design(surface = low))$freeboard_m, 1, tolerance = 0.01)
  # A finer surface, and one in feet.
  fine <- max(trough(0.25), 110 - terra::clamp(abs(terra::init(trough(0.25), "x") - 120) - 3, lower = 0) / 2)
  expect_equal(embankment(m, 108, dam_design(surface = fine))$fill_m3, q$fill_m3, tolerance = 0.01)
  m_ft <- dam_model(out$ground / 0.3048, m$dam, c(60, 80), z_unit = "ft")
  expect_equal(embankment(m_ft, 108, dam_design(surface = lidar / 0.3048))$fill_m3, q$fill_m3, tolerance = 1e-6)
  expect_error(compare_depths(m, 5, design = d), "read_dam")
  expect_error(find_dam_sites(r, volume = 1000, max_length = 60, design = d), "read_dam")
  expect_error(embankment(model(out$ground + 50), 159, d), "does not rise")
})

test_that("the section of a benched dam is read back from the terrain", {
  r <- trough(0.5)
  true <- dam_design(1, 6, 2.5, 2, face_up = rbind(c(7.5, 3)), face_down = rbind(c(8, 4), c(13, 4)), crest_m = 112)
  off <- terra::init(r, "x") - 120
  o <- terra::values(off, mat = FALSE)
  top <- r
  terra::values(top) <- 112 - ifelse(o < 0, .face_drop(true, TRUE, -o - 3), .face_drop(true, FALSE, o - 3))
  lidar <- max(r, top)
  axis <- rbind(c(120, 52), c(120, 108))
  d <- read_dam(lidar, axis, c(60, 80), ground = r)
  expect_equal(d$crest_m, 112, tolerance = 1e-3)
  expect_equal(d$crest_width_m, 6, tolerance = 0.15)
  at <- seq(0, 18, 0.5)
  expect_lt(max(abs(.face_drop(d, FALSE, at) - .face_drop(true, FALSE, at))), 0.4)
  expect_lt(max(abs(.face_drop(d, TRUE, at) - .face_drop(true, TRUE, at))), 0.3)
  m <- model(r)
  expect_equal(embankment(m, 109, d)$fill_m3, embankment(m, 109, true)$fill_m3, tolerance = 0.02)
  # Seen from the other side, the faces change places.
  e <- read_dam(lidar, axis[2:1, ], c(180, 80), ground = r)
  expect_equal(e$face_up, d$face_down, tolerance = 1e-6)
  expect_output(print(d), "bench")
  expect_error(read_dam(r, axis, c(60, 80), ground = r), "No dam")
  expect_s3_class(read_dam(lidar, axis, c(60, 80)), "dam_design")
})

test_that("shaped and surface dams are drawn and reported", {
  v <- example_valley()
  x <- terra::init(v$dem, "x")
  lidar <- max(v$dem, 114 - terra::clamp(abs(x - v$dam[1, 1]) - 3, lower = 0) / 2.5)
  m <- dam_model(v$dem, v$dam, v$upstream)
  shaped <- dam_design(face_down = rbind(c(8, 4), c(12, 4)), slope_down = 2, embedment_m = 1)
  surface <- dam_design(surface = lidar)
  f <- open_pdf()
  for (d in list(shaped, surface)) for (t in c("map", "section", "profile", "curve"))
    expect_silent(plot(m, 112, type = t, design = d))
  grDevices::dev.off()
  unlink(f)
  for (d in list(shaped, surface)) {
    file <- tempfile(fileext = ".html")
    dam_report(m, file, level_m = 112, design = d)
    expect_match(paste(readLines(file, warn = FALSE), collapse = " "), "shaped \\(")
    unlink(file)
  }
  s <- find_dam_sites(v$dem, volume = 30000, max_length = 350, n = 2, design = shaped)
  expect_gt(nrow(s$table), 0)
  expect_output(print(surface), "given as a surface")
  k <- compare_dams(list(a = m, b = m), level_m = 112, design = list(shaped, surface))
  expect_equal(nrow(k), 2)
})

test_that("faces that cannot be built are refused", {
  expect_error(dam_design(face_down = rbind(c(5, 2), c(4, 3))), "lean back")
  expect_error(dam_design(face_up = rbind(c(5, 2), c(6, 1))), "lean back")
  expect_error(dam_design(face_up = c(1, 2)), "two-column")
  expect_error(dam_design(type = "sheet", face_up = cbind(1, 1)), "vertical faces")
  expect_error(dam_design(surface = 1), "raster")
  expect_error(dam_design(surface = trough(), crest_m = 110), "already gives")
})
