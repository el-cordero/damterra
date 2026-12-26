test_that("the side of a dam is found and kept", {
  dam <- rbind(c(0, 0), c(0, 10), c(5, 20))
  for (p in list(c(3, 5), c(-3, 5), c(0, 18), c(6, 12))) {
    s <- side_of(dam, p)
    expect_equal(side_of(dam, point_beside(dam, s, 1)), s)
  }
  expect_false(side_of(dam, c(3, 5)) == side_of(dam, c(-3, 5)))
  teeth <- dam_teeth(dam, 1, "EPSG:32611")
  expect_equal(nrow(teeth), 4)
  expect_equal(nrow(dam_teeth(dam[1:2, ], -1, "EPSG:32611")), 4)
})

test_that("coordinates survive the trip to the map and back", {
  t <- example_terrain()
  expect_equal(to_terrain(to_map(t$dam, t$dem), t$dem), t$dam, tolerance = 1e-9)
})

test_that("pictures and shapes are made for the map", {
  t <- example_terrain()
  p <- terrain_picture(t, size = 200)
  expect_match(p$url, "^data:image/png;base64,")
  expect_true(p$bounds[1] < p$bounds[3] && p$bounds[2] < p$bounds[4])
  k <- terrain_contours(t, 0.3048)
  expect_match(k$json, "LineString")
  expect_equal(k$step, 20)
  expect_equal(terrain_contours(t, 1, step = 2)$step, 2)
  expect_match(terrain_contours(t, 0.3048, step = 0.1), "too small")
  expect_match(terrain_contours(t, 1, step = 5000), "larger than the relief")
  m <- damterra::dam_model(t$dem, t$dam, t$up)
  expect_match(pool_picture(m, 112)$url, "^data:image/png")
  expect_null(pool_picture(m, m$base_m))
})

test_that("longitude and latitude models are moved to a flat grid", {
  t <- example_terrain()
  f <- tempfile(fileext = ".tif")
  terra::writeRaster(terra::project(t$dem, "EPSG:4326"), f)
  a <- open_terrain(f, "m", "valley")
  expect_false(terra::is.lonlat(a$dem))
  expect_match(a$name, "UTM zone 11")
  expect_error(open_terrain(terra::rast(matrix(1:9, 3)), "m"), "coordinate reference system")
})

test_that("coordinates reach the map even when datum grids cannot be downloaded", {
  dem <- terra::rast(terra::ext(722000, 723000, 4390000, 4391000), res = 100, crs = "EPSG:26916", vals = 1)
  xy <- cbind(722764, 4390546)
  map <- to_map(xy, dem)
  expect_equal(c(map), c(-84.4042, 39.63571), tolerance = 1e-6)
  expect_equal(to_terrain(map, dem), xy, tolerance = 1e-6)
  v <- terra::vect(rbind(xy, xy + 100), "lines", crs = "EPSG:26916")
  expect_equal(unname(terra::crds(move_layer(v, "EPSG:4326"))[1, ]), c(-84.4042, 39.63571), tolerance = 1e-6)
  expect_null(plain_crs("EPSG:26716"))
})
