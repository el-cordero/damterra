test_that("the guide covers every panel and its links work", {
  html <- guide_html()
  x <- guide_index(html)
  expect_false(any(duplicated(x$id)))
  page <- as.character(studio_ui("us"))
  asked <- unique(regmatches(page, gregexpr("data-help=\"[a-z]+\"", page))[[1]])
  asked <- paste0("guide_", sub("data-help=\"([a-z]+)\"", "\\1", asked))
  expect_true(all(asked %in% x$id))
  tabs <- regmatches(page, gregexpr("data-tab=\"[a-z]+\"", page))[[1]]
  expect_true(all(sub("data-tab=\"([a-z]+)\"", "guide_\\1", tabs) %in% x$id))
  # Names of controls in the guide are those on the screen.
  for (n in c("Draw alignment", "Add vertex", "Delete vertex", "Reverse upstream side", "Extend to abutments",
              "All scenarios", "Clip to map extent", "Terrain shading", "Include their reservoirs", "Compare at",
              "Save scenarios", "Delete dam", "Enter coordinates as text", "Detect candidates")) {
    expect_match(html, n, fixed = TRUE)
    expect_match(page, n, fixed = TRUE)
  }
})

test_that("the guide can be written as a page", {
  f <- studio_guide(tempfile(fileext = ".html"), open = FALSE)
  x <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  expect_match(x, "Dam types and dimensions", fixed = TRUE)
  expect_false(grepl("url(fonts", x, fixed = TRUE))
  expect_error(studio_guide("guide.txt"), "html")
})
