test_that("a report is complete, self-contained and safe", {
  v <- example_valley()
  m <- dam_model(v$dem, v$dam, v$upstream)
  a <- suppressWarnings(dam_catchment(m))
  set.seed(1)
  u <- dam_uncertainty(m, 30, "MG", volume_cv = 0.1, runs = 10)
  s <- find_dam_sites(v$dem, volume = 30, unit = "MG", max_length = 300, n = 2, spacing = 150, angles = 0)
  h <- stage_for_volume(m, 30, "MG")$level_m
  land <- terra::rast(v$dem, vals = 1)
  f <- tempfile(fileext = ".html")
  expect_invisible(dam_report(m, f, volume = c(30, 900), unit = "MG", labels = c("A <b>", "B & C"),
                              catchment = a, uncertainty = u, sites = s,
                              land = flooded_land(m, h, land), title = "T <script>x</script>"))
  x <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  for (part in c("Summary", "Site plan", "Storage requirements", "Sections", "Affected land",
                 "Alternative sites", "Uncertainty", "Basis and limitations"))
    expect_match(x, paste0("<h2>", part), fixed = TRUE)
  expect_false(grepl("<script>x", x, fixed = TRUE))
  expect_match(x, "A &lt;b&gt;", fixed = TRUE)
  expect_match(x, "Short by", fixed = TRUE)
  expect_false(grepl("(src|href)=\"http", x))
  expect_false(grepl("\\bNA\\b|NaN|Inf\\b|NULL", gsub("base64,[A-Za-z0-9+/=]*", "", x)))
  expect_true(validUTF8(x))
  # Every number in the summary is the calculated one.
  expect_match(x, paste0("Water depth at dam</dt><dd>",
                         formatC((h - m$base_m) / 0.3048, format = "f", digits = 1)), fixed = TRUE)
  unlink(f)
})

test_that("a plain report works in metric units and any locale", {
  v <- example_valley()
  m <- dam_model(v$dem, v$dam, v$upstream)
  f <- tempfile(fileext = ".html")
  old <- Sys.getlocale("LC_CTYPE")
  on.exit(Sys.setlocale("LC_CTYPE", old))
  Sys.setlocale("LC_CTYPE", "C")
  dam_report(m, f, units = "metric")
  Sys.setlocale("LC_CTYPE", old)
  x <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  expect_match(x, "</html>", fixed = TRUE)
  expect_match(x, "thousand|m\u00b3")
  expect_error(dam_report(m, "report.pdf"), "html")
  expect_error(dam_report(m, f, volume = 1:2, labels = "one"), "one name per volume")
})

test_that("base64 text is standard", {
  f <- tempfile()
  for (n in 0:5) {
    writeBin(charToRaw(substr("abcde", 1, n)), f)
    if (n) expect_equal(.base64(f), c("YQ==", "YWI=", "YWJj", "YWJjZA==", "YWJjZGU=")[n])
  }
})

test_that("the report follows the dam type and lists scenarios", {
  v <- example_valley()
  m <- dam_model(v$dem, v$dam, v$upstream)
  read <- function(...) {
    f <- tempfile(fileext = ".html")
    dam_report(m, f, ...)
    paste(readLines(f, encoding = "UTF-8"), collapse = "\n")
  }
  d <- compare_dams(list("Site A & B" = m, Other = m), level_m = c(110, 112),
                    design = list(dam_design(), dam_design(type = "sheet")))
  a <- read(level_m = 112, design = dam_design(type = "sheet"), scenarios = d)
  expect_match(a, "Sheet area", fixed = TRUE)
  expect_match(a, "Site A &amp; B", fixed = TRUE)
  expect_match(a, "class=\"sheet\"", fixed = TRUE)
  expect_match(a, "Thickness 0.39 in", fixed = TRUE)
  expect_false(grepl("Embankment fill", a))
  b <- read(level_m = 112, design = dam_design(type = "wall"), units = "metric")
  expect_match(b, "Wall volume", fixed = TRUE)
  expect_match(b, "0.75:1 downstream", fixed = TRUE)
  c <- read(level_m = 112, design = dam_design(crest_m = 111.5), units = "metric")
  expect_match(c, "0.5 m above the crest", fixed = TRUE)
  expect_error(read(scenarios = data.frame(a = 1)), "compare_dams")
})
