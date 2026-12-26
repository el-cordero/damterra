# Compares the demonstration on the web site with the package.
# Run from the main folder of the repository after website/build.R, for example
# Rscript website/check-demo.R. Needs Node.js.
if (!requireNamespace("damterra", quietly = TRUE)) pkgload::load_all("damterra", quiet = TRUE) else library(damterra)
g <- terra::crop(terra::rast("analysis/data/germantown-ground-10m.tif"), terra::ext(710000, 724400, 4389000, 4399200))
axis <- terra::crds(terra::vect("analysis/data/germantown-axis.gpkg"))
axis <- axis[c(1, nrow(axis)), ]
design <- dam_design(freeboard_m = 4.3, crest_width_m = 8, slope_up = 2.9, slope_down = 2.9)
set.seed(4)
rows <- list()
for (k in 1:40) {
  # The built dam, then dams moved, turned, lengthened and bent at random.
  mid <- colMeans(axis) + if (k > 1) c(runif(1, -6500, 0), runif(1, -600, 2500)) else 0
  half <- (axis[2, ] - axis[1, ]) / 2 * if (k > 1) runif(1, 0.8, 3) else 1
  turn <- if (k > 1) runif(1, 0, pi) else 0
  half <- c(half[1] * cos(turn) - half[2] * sin(turn), half[1] * sin(turn) + half[2] * cos(turn))
  dam <- rbind(mid - half, if (k %% 3 == 0) mid + runif(2, -60, 60), mid + half)
  m <- tryCatch(suppressMessages(dam_model(g, dam)), error = function(e) NULL)
  if (is.null(m)) { rows[[k]] <- data.frame(k, dam = paste(signif(t(dam), 12), collapse = " "), level = NA); next }
  h <- m$base_m + (m$limit_m - m$base_m) * runif(1, 0.3, 1)
  s <- stage_storage(m, h)
  e <- embankment(m, h, design)
  rows[[k]] <- data.frame(k, dam = paste(format(t(dam), digits = 14, trim = TRUE), collapse = " "), level = h, limit = m$limit_m,
                          volume = s$volume_m3, area = s$area_m2, fill = e$fill_m3, net = e$net_storage_m3,
                          length = e$crest_length_m, height = e$height_m)
}
all <- unique(unlist(lapply(rows, names)))
rows <- do.call(rbind, lapply(rows, function(x) { x[setdiff(all, names(x))] <- NA; x[all] }))
f <- tempfile(fileext = ".csv")
write.csv(format(rows, digits = 14, trim = TRUE), f, row.names = FALSE)
if (system2("node", c("website/check-demo.js", f))) stop("The demonstration differs from the package.")
