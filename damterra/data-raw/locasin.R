# Rebuild inst/extdata/locasin. Run from the package folder:
#   python3 data-raw/locasin.py <LOCASIN folder> inst/extdata/locasin
#   Rscript data-raw/locasin.R <LOCASIN folder>
library(terra)
src <- commandArgs(TRUE)[1]
out <- "inst/extdata/locasin"
r <- rast(file.path(src, "testcase/data/dem5.txt"))
crs(r) <- "EPSG:31468"
names(r) <- "elevation"
writeRaster(r, file.path(out, "dem5.tif"), overwrite = TRUE, datatype = "FLT8S",
            gdal = c("COMPRESS=DEFLATE", "PREDICTOR=3"))
tops <- read.csv(file.path(out, "tops.csv"))
walls <- read.csv(file.path(out, "walls.csv"))
dams <- do.call(rbind, lapply(1:2, function(b) {
  xy <- as.matrix(walls[walls$basin == b, c("x", "y")])
  p <- prcomp(xy)
  u <- p$rotation[, 1]
  s <- range(sweep(xy, 2, p$center) %*% u)
  crest <- tops$crest_m[b]
  end <- t(sapply(1:2, function(k) {
    for (g in seq(0, 80, 2.5)) {
      q <- p$center + u * (s[k] + c(-1, 1)[k] * g)
      if (isTRUE(extract(r, matrix(q, 1))[1, 1] > crest + 0.3)) return(q)
    }
    stop("no high ground")
  }))
  # Both basins lie on the same side of their fitted line.
  up <- colMeans(end) - 30 * c(-u[2], u[1])
  data.frame(basin = b, x1 = end[1, 1], y1 = end[1, 2], x2 = end[2, 1], y2 = end[2, 2],
             up_x = up[1], up_y = up[2], crest_m = crest)
}))
write.csv(dams, file.path(out, "dams.csv"), row.names = FALSE)
unlink(file.path(out, "tops.csv"))
