# Case study of Germantown Dam, Ohio. Compares damterra with published values.
# Run from the repository root:  Rscript analysis/germantown.R <folder with lidar tiles> [output folder]
# Tiles: USGS 1 m elevation, OH_Statewide_Phase3_2021_B21, x71y439 to x72y441, from https://apps.nationalmap.gov/downloader
library(terra)
if (file.exists("load.R")) pkgload::load_all("damterra", quiet = TRUE) else library(damterra)
arg <- c(commandArgs(TRUE), rep(NA, 3)); tiles <- arg[1]
out <- if (is.na(arg[2])) "analysis/results" else arg[2]
ft <- 0.3048; acre_ft <- 1233.48184; acre <- 4046.8564; yd3 <- 0.764554858
# Published elevations use an older datum of the Corps of Engineers. At Dayton it lies 0.29 ft above the 1929 datum
# (USGS gage 03270500), and NAVD 88 is 0.186 m below the 1929 datum at the dam (NGS NCAT).
shift <- -(0.29 * ft + 0.186)
to_navd <- function(x) x * ft + shift
from_navd <- function(x) (x - shift) / ft

# Terrain at 5 m. The dam is removed from the 1 m data first, and its section is measured there.
f <- list.files(tiles, "^USGS_1M.*[.]tif$", full.names = TRUE)
cache <- file.path(tiles, "terrain-5m.tif")
if (!file.exists(cache)) {
  v <- vrt(f); v <- crop(v, ext(710000, 730000, 4380000, 4410000)); m <- aggregate(v, 5, mean, na.rm = TRUE)
  crs(m) <- "EPSG:26916"; writeRaster(m, cache)
}
dem <- rast(cache); names(dem) <- "elevation"
near <- crop(vrt(f), ext(722550, 723250, 4390350, 4391350)); crs(near) <- "EPSG:26916"
# Crest line of the dam, from the lidar data. The ends were set where the crest merges with the hillsides.
a <- c(722753.5, 4390524.4); b <- c(722915.5, 4390856.2); inside <- c(722600, 4390720)
cut <- undam(near, rbind(a, b), "valley", details = TRUE); print(cut$summary)
print(undam(near, rbind(a, b), "slope", details = TRUE)$summary)
measured <- read_dam(near, rbind(a, b), inside, ground = cut$ground); print(measured)
back <- dam_model(cut$ground, rbind(a, b), inside); full <- min(back$limit_m, 240)
put <- list(measured = measured, surface = dam_design(surface = near), simple = dam_design(crest_width_m = 10, slope_up = 3.3, slope_down = 3, crest_m = measured$crest_m))
print(do.call(rbind, lapply(names(put), function(n) data.frame(section = n, embankment(back, full, put[[n]])[c("crest_m", "crest_length_m", "height_m", "footprint_m2", "fill_m3")]))))
small <- resample(cut$ground, crop(dem, cut$ground), method = "average")
ground <- cover(extend(small, dem), dem)

along <- (b - a) / sqrt(sum((b - a)^2)); axis <- rbind(a - 6 * along, a, b, b + 6 * along)
design <- measured
flood <- data.frame(date = c("1949-01-05", "1937-01-15", "1963-03-05", "2005-01-06", "1952-01-27", "1929-02-26", "1959-01-22"),
                    ft = c(772.5, 775.0, 776.0, 776.4, 776.7, 777.7, 786.4), acre_ft = c(15200, 17800, 18900, 19300, 19700, 20900, 33400))
level <- rbind(flood, data.frame(date = "Spillway", ft = 815, acre_ft = 106000))
run <- function(cell) {
  r <- if (cell == 5) ground + 0 else aggregate(ground, cell / 5, mean, na.rm = TRUE)
  sec <- system.time(m <- dam_model(r, axis, inside, max_cells = 3e7))[["elapsed"]]
  h <- pmin(to_navd(level$ft), m$limit_m); st <- stage_storage(m, h, engine = "native")
  e <- lapply(h, function(z) embankment(m, z, design)); net <- vapply(e, function(x) x$net_storage_m3, 0)
  list(model = m, dam = e[[length(e)]], table = data.frame(cell_m = cell, level, level_navd_m = h, published_m3 = level$acre_ft * acre_ft,
    net_m3 = net, difference_pct = 100 * (net / (level$acre_ft * acre_ft) - 1), area_ha = st$area_m2 / 1e4, limit_ft = from_navd(m$limit_m), seconds = sec))
}
res <- lapply(c(5, 10, 20), run)
tab <- do.call(rbind, lapply(res, `[[`, "table")); print(tab, digits = 5)
d <- res[[1]]$dam; print(t(d)); m <- res[[1]]$model; print(m)
cat("Fill", round(d$fill_m3 / yd3), "yd3, crest length", round(d$crest_length_m / ft), "ft, area", round(tail(res[[1]]$table$area_ha, 1) * 1e4 / acre), "acres\n")
for (q in c(-0.3, 0.3)) cat("Datum", q, "ft:", round(100 * (stage_storage(m, min(to_navd(815 + q), m$limit_m), engine = "native")$volume_m3 / (106000 * acre_ft) - 1), 1), "% (gross)\n")

# Would a search of the valley without the dam find the site?
rough <- aggregate(ground, 2, mean, na.rm = TRUE)
sec <- system.time(sites <- find_dam_sites(rough, volume = 1e5 * acre_ft, unit = "m3", max_length = 600, max_depth_m = 30, n = 10,
                                           min_catchment_m2 = 2e8, spacing = 100))[["elapsed"]]
o <- sites$table; o$from_dam_m <- sqrt((o$x - mean(c(a[1], b[1])))^2 + (o$y - mean(c(a[2], b[2])))^2)
cat("\nSearch,", round(sec), "s\n"); print(sites); print(table(sites$crossings$status)); print(o[c("rank", "level_m", "depth_m", "length_m", "area_m2", "fill_m3", "from_dam_m")], digits = 5)
write.csv(tab, file.path(out, "germantown-storage.csv"), row.names = FALSE); write.csv(o, file.path(out, "germantown-sites.csv"), row.names = FALSE)
saveRDS(measured, file.path(tiles, "section.rds")); saveRDS(list(axes = lapply(seq_len(nrow(o)), function(i) site_model(sites, i)$dam), crossings = sites$crossings, axis = axis), file.path(tiles, "search.rds"))
writeRaster(ground, file.path(tiles, "ground-5m.tif"), overwrite = TRUE)
