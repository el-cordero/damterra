# Alternative dam sites and uncertainty of the Germantown case study, with the prepared terrain. Run germantown.R first.
# Run from the repository root:  Rscript analysis/germantown-alternatives.R <folder with lidar tiles> [results folder] [data folder]
library(terra)
if (file.exists("load.R")) pkgload::load_all("damterra", quiet = TRUE) else library(damterra)
arg <- commandArgs(TRUE); tiles <- arg[1]
res <- c(arg[2], "analysis/results"); res <- res[!is.na(res)][1]; dat <- c(arg[3], "analysis/data"); dat <- dat[!is.na(dat)][1]
for (p in c(res, dat)) dir.create(p, showWarnings = FALSE, recursive = TRUE)
ft <- 0.3048; acre_ft <- 1233.48184; shift <- -(0.29 * ft + 0.186); need <- 106000 * acre_ft
g5 <- rast(file.path(tiles, "ground-5m.tif"))
found <- readRDS(file.path(tiles, "search.rds")); inside <- c(722600, 4390720)
g10 <- aggregate(g5, 2, mean, na.rm = TRUE); g10 <- round(g10, 2); names(g10) <- "elevation"
writeRaster(g10, file.path(dat, "germantown-ground-10m.tif"), overwrite = TRUE, datatype = "FLT4S", gdal = c("COMPRESS=DEFLATE", "PREDICTOR=3", "ZLEVEL=9"))
writeVector(vect(found$axis, "lines", crs = crs(g10)), file.path(dat, "germantown-axis.gpkg"), overwrite = TRUE)

# ---- Calculations -------------------------------------------------------------------------------
# The built dam and selected search results with the same section, storage and freeboard, on 5 m cells.
measured <- readRDS(file.path(tiles, "section.rds"))
section <- function() with(measured, dam_design(crest_width_m = crest_width_m, slope_up = slope_up, slope_down = slope_down, face_up = face_up, face_down = face_down, freeboard_m = 4.3))
up_of <- function(p) { m <- colMeans(p[c(1, nrow(p)), ]); d <- p[nrow(p), ] - p[1, ]; n <- c(-d[2], d[1]) / sqrt(sum(d^2)); if (sum(n * (c(-1, .3))) < 0) n <- -n; m + 120 * n }
# Search axes end at the water level, so both ends are carried on until the ground is above the crest.
extend_ends <- function(p, top) {
  p <- as.matrix(p)[, 1:2]; d <- p[nrow(p), ] - p[1, ]; d <- d / sqrt(sum(d^2))
  go <- function(q, d) { for (k in seq(0, 300, 5)) if (isTRUE(extract(g5, rbind(q + k * d))[1, 1] > top)) break; q + (k + 5) * d }
  rbind(go(p[1, ], -d), go(p[nrow(p), ], d))
}
one <- function(name, axis, up) {
  axis <- as.matrix(axis)[, 1:2]; m <- dam_model(g5, axis, up, max_cells = 3e7); s <- stage_for_volume(m, need); e <- embankment(m, s$level_m, section())
  list(profile = data.frame(site = name, m$profile[c("distance_m", "ground_m")], level_m = s$level_m, crest_m = e$crest_m),
       row = data.frame(site = name, level_m = s$level_m, depth_m = s$depth_m, area_ha = s$area_m2 / 1e4, length_m = e$crest_length_m, height_m = e$height_m,
                        fill_m3 = e$fill_m3, net_m3 = e$net_storage_m3, limit_m = m$limit_m, closed = e$closed))
}
file <- function(x) file.path(res, paste0("germantown-", x, ".csv"))
all <- c(list(one("Built dam", found$axis, inside)),
         lapply(seq_along(found$axes), function(i) tryCatch(one(paste("Site", i), extend_ends(found$axes[[i]], 254), up_of(found$axes[[i]])), error = function(e) { cat(i, conditionMessage(e), "\n"); NULL })))
alt <- do.call(rbind, lapply(all, `[[`, "row")); prof <- do.call(rbind, lapply(all, `[[`, "profile"))
print(alt, digits = 6); write.csv(alt, file("alternatives"), row.names = FALSE); write.csv(prof, file("profiles"), row.names = FALSE)
# The axis is carried along the abutment ridges, so that a displaced axis still ends on high ground.
long <- rbind(c(722706, 4390500), found$axis, c(722940, 4390926))
small <- crop(g10, ext(710000, 724500, 4389000, 4402000))  # contains the whole reservoir
set.seed(2026); m10 <- dam_model(small, long, inside)
u <- dam_uncertainty(m10, 9e4 * acre_ft, "m3", terrain_sd_m = 0.15, terrain_range = 100, position_sd = 5, volume_cv = 0.05, runs = 100)
print(u$summary, digits = 5); write.csv(u$summary, file("uncertainty"), row.names = FALSE); write.csv(u$runs, file("uncertainty-runs"), row.names = FALSE)
