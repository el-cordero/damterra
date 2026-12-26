# Storage calculated by damterra in V-shaped valleys with a known solution.
# Run from the repository root:  Rscript analysis/exact-valleys.R [output folder]
# Writes one row per grid to exact-valleys-runs.csv and the summary by relative cell size to exact-valleys.csv.
if (file.exists("load.R")) pkgload::load_all("damterra", quiet = TRUE) else library(damterra)
out <- c(commandArgs(TRUE), "analysis/results")[1]
dir.create(out, showWarnings = FALSE, recursive = TRUE)

# A water depth d, bed slope b and side slope s give a storage of d^3 / (3 b s) behind a dam across the valley.
# The equivalent length is this storage divided by the wetted dam section, d^2 / s.
set.seed(1)
valleys <- data.frame(d = c(4, 10, 25), b = c(0.01, 0.05, 0.2), s = c(0.1, 0.2, 0.25))
runs <- expand.grid(valley = 1:3, ratio = c(0.01, 0.02, 0.04, 0.08, 0.15, 0.25), angle = seq(0, 45, 5), position = 1:8)
runs$dx <- runif(nrow(runs))
runs$dy <- runif(nrow(runs))
one <- function(i) {
  q <- runs[i, ]
  v <- valleys[q$valley, ]
  exact <- v$d^3 / (3 * v$b * v$s)
  cell <- q$ratio * exact / (v$d^2 / v$s)
  a <- q$angle * pi / 180
  axis <- c(cos(a), sin(a))
  valley <- c(-sin(a), cos(a))
  size <- 1.6 * max(v$d / v$b, v$d / v$s) + 6 * cell
  n <- ceiling(2 * size / cell)
  x0 <- -size + q$dx * cell
  y0 <- -size + q$dy * cell
  r <- terra::rast(nrows = n, ncols = n, xmin = x0, xmax = x0 + n * cell, ymin = y0, ymax = y0 + n * cell, crs = "EPSG:32611")
  xy <- terra::xyFromCell(r, seq_len(n * n))
  terra::values(r) <- 100 + v$b * drop(xy %*% valley) + v$s * abs(drop(xy %*% axis))
  half <- 1.4 * v$d / v$s + 2 * cell
  m <- dam_model(r, rbind(-half * axis, half * axis), 0.45 * v$d / v$b * valley)
  c(cell = cell, exact = exact, storage = stage_storage(m, 100 + v$d, engine = "native")$volume_m3)
}
res <- parallel::mclapply(seq_len(nrow(runs)), one, mc.cores = max(1, parallel::detectCores()))
bad <- vapply(res, inherits, NA, "try-error")
if (any(bad)) stop(res[[which(bad)[1]]])
res <- cbind(runs, do.call(rbind, res))
res$error <- 100 * (res$storage / res$exact - 1)
write.csv(res, file.path(out, "exact-valleys-runs.csv"), row.names = FALSE)
by <- split(res$error, res$ratio)
s <- data.frame(ratio = names(by), grids = lengths(by), error_mean = vapply(by, mean, 0), error_sd = vapply(by, sd, 0))
print(s, digits = 3, row.names = FALSE)
write.csv(s, file.path(out, "exact-valleys.csv"), row.names = FALSE)
