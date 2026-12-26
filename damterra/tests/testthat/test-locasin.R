# Independent software on real terrain. See ?locasin_case.
same_wall <- function(b) {
  dem <- b$dem
  dem[terra::cellFromXY(dem, b$wall)] <- b$crest_m
  dam_model(dem, b$dam, b$upstream)
}

test_that("both LOCASIN basins are reproduced on the same dam cells", {
  for (i in 1:2) {
    b <- locasin_case(i)
    s <- stage_storage(same_wall(b), b$crest_m)
    top <- b$curve[nrow(b$curve), ]
    expect_equal(s$volume_m3, top$volume_m3, tolerance = 5e-4)
    expect_equal(s$area_m2, top$area_m2, tolerance = 0.02)
  }
})

test_that("whole storage curves agree above 2 m of water", {
  for (i in 1:2) {
    b <- locasin_case(i)
    k <- b$curve$depth_m > 2
    s <- stage_storage(same_wall(b), b$curve$level_m[k])
    expect_lt(max(abs(s$volume_m3 / b$curve$volume_m3[k] - 1)), 0.01)
  }
})

test_that("a dam without thickness holds slightly more than a row of cells", {
  for (i in 1:2) {
    b <- locasin_case(i)
    s <- stage_storage(dam_model(b$dem, b$dam, b$upstream), b$crest_m)
    extra <- s$volume_m3 / max(b$curve$volume_m3) - 1
    expect_gt(extra, 0)
    expect_lt(extra, 0.04)
  }
})

test_that("dams tried by LOCASIN are reproduced", {
  d <- locasin_dams()$dams
  expect_equal(nrow(d), 106)
  # A spread of them on CRAN, all of them elsewhere.
  ids <- if (identical(Sys.getenv("NOT_CRAN"), "true")) d$id else seq(1, 106, 15)
  v <- vapply(ids, function(i) stage_storage(locasin_dam(i), d$crest_m[i])$volume_m3, 0)
  expect_lt(max(abs(v / d$volume_m3[ids] - 1)), 0.001)
})
