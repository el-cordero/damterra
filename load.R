# Loads both packages from the source folders. Installed copies are not used.
if (!file.exists("damterra/DESCRIPTION") || !file.exists("damterrastudio/DESCRIPTION"))
  stop("Open damterra-project.Rproj first, so that R starts in the project folder.")
if (!requireNamespace("pkgload", quietly = TRUE)) stop("Source setup.R first.")
pkgload::load_all("damterra", quiet = TRUE)
pkgload::load_all("damterrastudio", quiet = TRUE)
# R compiles functions after their first uses. Two small runs now keep the first dam on
# large terrain from being slow.
local({
  v <- example_valley()
  for (i in 1:2) dam_model(v$dem, v$dam, v$upstream)
})
