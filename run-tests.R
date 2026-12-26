# Runs the automated tests of both packages from the source folders.
source("load.R")
Sys.setenv(NOT_CRAN = "true")
for (p in c("damterra", "damterrastudio"))
  testthat::test_dir(file.path(p, "tests/testthat"), package = p, load_package = "none",
                     stop_on_failure = FALSE)
