test_that("rows are read in the ways people type them", {
  a <- parse_rows("Small, 30\n65\n Big storm , 1,200.5 \n\n10 year, 2.1", "volume")
  expect_equal(a$value, c(30, 65, 1200.5, 2.1))
  expect_equal(a$label, c("Small", "Volume 2", "Big storm", "10 year"))
  expect_equal(parse_rows("1,200", "volume")$value, 1200)
  expect_error(parse_rows("Small, lots", "volume"), "Line 1")
  expect_error(parse_rows("Small, -3", "volume"), "Line 1")
  expect_error(parse_rows("  \n", "volume"), "at least one")
})

test_that("switching units back and forth returns what was typed", {
  for (v in c(30, 65, 110, 0.5, 1200, 2.1)) {
    there <- as.numeric(tidy(damterra::convert_units(v, "MG", "m3")))
    expect_equal(as.numeric(tidy(damterra::convert_units(there, "m3", "MG"))), v)
    cm <- tidy_number(damterra::convert_units(v, "ft", "m"), 4)
    expect_equal(tidy_number(damterra::convert_units(cm, "m", "ft"), 4), v)
  }
})

test_that("numbers are shown to a sensible length", {
  expect_equal(show_number(c(41.2345, 1234.5, 0.01234, 0)), c("41.2", "1,230", "0.0123", "0"))
  expect_equal(show_number(NA), "\u2013")
  expect_equal(as_given(c(90, 199.5, 1234)), c("90.0", "199.5", "1,234"))
  expect_equal(one_decimal(c(370.24, NA)), c("370.2", "\u2013"))
  expect_equal(whole(1234567), "1,234,567")
})

test_that("starting values suit the units the application opens in", {
  us <- parse_rows(start_values("us")$volumes, "volume")$value * damterra::convert_units(1, "acre-ft", "m3")
  metric <- parse_rows(start_values("metric")$volumes, "volume")$value
  expect_equal(metric / us, rep(1, 3), tolerance = 0.03)
  expect_match(as.character(studio_ui("metric")), "110000")
})
