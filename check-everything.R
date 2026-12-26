# Checks the packages and the published results on this computer.
# Open damterra-project.Rproj in RStudio, open this file and select Source. It takes 5 to 10 minutes.
# Nothing in the project is overwritten. A summary appears at the end and is saved as check-results.txt.
#
# To repeat the case study from the original lidar data as well, set full to TRUE. This downloads 1.8 GB from the
# U.S. Geological Survey once, into data/lidar, and takes 10 to 15 minutes more, plus the download.
if (!exists("full")) full <- FALSE

source("setup.R")
source("load.R")
library(terra)
Sys.setenv(NOT_CRAN = "true")
found <- list()
note <- function(what, ok, detail) {
  found[[length(found) + 1]] <<- data.frame(check = what, result = if (is.na(ok)) "SKIPPED" else if (ok) "OK" else "LOOK AT THIS", detail = detail)
  message(sprintf("%-46s %s  (%s)", what, found[[length(found)]]$result, detail))
}
try_note <- function(what, code) tryCatch(code, error = function(e) note(what, FALSE, conditionMessage(e)))
work <- file.path(tempdir(), "damterra-check")
dir.create(work, showWarnings = FALSE)

# 1. Automated tests of both packages
for (p in c("damterra", "damterrastudio")) try_note(paste("Tests of", p), {
  t <- as.data.frame(testthat::test_dir(file.path(p, "tests/testthat"), package = p, load_package = "none", stop_on_failure = FALSE, reporter = "silent"))
  bad <- sum(t$failed) + sum(t$error)
  note(paste("Tests of", p), bad == 0, sprintf("%d checks passed, %d failed, %d tests skipped", sum(t$passed), bad, sum(t$skipped)))
  if (bad) print(t[t$failed > 0 | t$error, c("file", "test")])
})

# 2. Germantown Dam on the 10 m terrain in the repository, compared with the published storage and the saved results
try_note("Germantown Dam, 10 m terrain", {
  g <- rast("analysis/data/germantown-ground-10m.tif")
  m <- dam_model(g, vect("analysis/data/germantown-axis.gpkg"), upstream = c(722600, 4390720))
  s <- read.csv("analysis/results/germantown-storage.csv")
  s <- s[s$cell_m == 10, ]
  # Storage without the space taken by the dam, here with a plain cross section close to the measured one
  dam <- dam_design(type = "embankment", crest_width_m = 8, slope_up = 2.9, slope_down = 2.9, crest_m = 252.26)
  now <- vapply(s$level_navd_m, function(z) embankment(m, z, dam)$net_storage_m3, 0)
  far <- max(abs(now / s$net_m3 - 1)) * 100
  note("Germantown Dam, storage at 8 levels", far < 0.3, sprintf("within %.2f%% of the saved results", far))
  note("Germantown Dam, usable level", abs(m$limit_m - 248.31) < 0.02, sprintf("%.2f m, article 248.31 m", m$limit_m))
  k <- s$date == "Spillway"
  note("Germantown Dam, published storage", abs(now[k] / s$published_m3[k] - 1) < 0.03, sprintf("%.1f million m3, published %.1f", now[k] / 1e6, s$published_m3[k] / 1e6))
})

# 3. Scripts of the analysis folder, run again and compared with the saved results
same <- function(name) try_note(name, {
  a <- read.csv(file.path(work, name)); b <- read.csv(file.path("analysis/results", name))
  n <- setdiff(names(b)[vapply(b, is.numeric, NA)], "seconds")
  far <- max(vapply(n, function(i) max(abs(a[[i]] - b[[i]]), na.rm = TRUE) / max(abs(b[[i]]), 1e-9, na.rm = TRUE), 0)) * 100
  note(name, nrow(a) == nrow(b) && far < 0.5, sprintf("%d rows, largest difference %.2g%%", nrow(a), far))
})
run <- function(script, ...) {
  message("Running ", script)
  log <- file.path(work, paste0(basename(script), ".log"))
  if (system2(file.path(R.home("bin"), "Rscript"), shQuote(c(script, ...)), stdout = log, stderr = log)) stop(paste(tail(readLines(log), 3), collapse = " "))
}
try_note("reference-dams.R", { run("analysis/reference-dams.R", work); same("reference-dams.csv") })
try_note("exact-valleys.R", { run("analysis/exact-valleys.R", work); same("exact-valleys.csv") })
if (isTRUE(full)) try_note("Germantown from lidar data", {
  tiles <- "data/lidar"; dir.create(tiles, showWarnings = FALSE, recursive = TRUE); options(timeout = 7200)
  names <- sprintf("USGS_1M_16_x%dy%d_OH_Statewide_Phase3_2021_B21.tif", rep(71:72, each = 3), rep(439:441, 2))
  from <- "https://prd-tnm.s3.amazonaws.com/StagedProducts/Elevation/1m/Projects/OH_Statewide_Phase3_2021_B21/TIFF/"
  for (f in names) if (!file.exists(file.path(tiles, f))) {
    part <- file.path(tiles, paste0(f, ".part")); download.file(paste0(from, f), part, mode = "wb"); file.rename(part, file.path(tiles, f))
  }
  run("analysis/germantown.R", tiles, work); same("germantown-storage.csv"); same("germantown-sites.csv")
  run("analysis/germantown-alternatives.R", tiles, work, file.path(work, "data")); same("germantown-alternatives.csv"); same("germantown-uncertainty.csv")
  run("analysis/germantown-survey.R", tiles, work); same("germantown-survey.csv"); same("germantown-design-fill.csv")
}) else note("Germantown from lidar data", NA, "set full to TRUE to include it")

# 4. The application
try_note("damterrastudio", {
  app <- launch_studio("analysis/data/germantown-ground-10m.tif", units = "metric", scenarios = "analysis/data/germantown-scenarios.json")
  note("damterrastudio", inherits(app, "shiny.appobj"), "application created with the Germantown terrain")
})

found <- do.call(rbind, found)
report <- c(sprintf("damterra %s and damterrastudio %s, %s", read.dcf("damterra/DESCRIPTION")[1, "Version"], read.dcf("damterrastudio/DESCRIPTION")[1, "Version"], format(Sys.time(), "%Y-%m-%d %H:%M")),
            sprintf("%s, %s, terra %s", R.version.string, sessionInfo()$running, packageVersion("terra")), "", sprintf("%-38s %-13s %s", found$check, found$result, found$detail))
writeLines(report, "check-results.txt")
cat("\n", paste(report, collapse = "\n"), "\n\n", sep = "")
message(if (any(found$result == "LOOK AT THIS")) "Some checks need a look, see above." else "Everything is fine. To open the application with the case study, run:  print(app)")
