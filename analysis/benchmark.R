# Run time and results of damterra by cell size, on the terrain published with LOCASIN.
# Run from the repository root:  Rscript analysis/benchmark.R [output folder]
# Finer grids are interpolated from the 5 m terrain and coarser grids are averages of it.
if (file.exists("load.R")) pkgload::load_all("damterra", quiet = TRUE) else library(damterra)
out <- c(commandArgs(TRUE), "analysis/results")[1]
dir.create(out, showWarnings = FALSE, recursive = TRUE)
need <- 1e5
dem <- locasin_dams()$dem
sites <- find_dam_sites(dem, volume = need, unit = "m3", max_length = 250, max_depth_m = 6, n = 5)
axis <- site_model(sites, 1)
line <- axis$dam
up <- axis$upstream
grid <- function(cell) {
  if (cell == 5) dem else if (cell > 5) terra::aggregate(dem, cell / 5, fun = "mean") else
    terra::disagg(dem, 5 / cell, method = "bilinear")
}
secs <- function(expr, times) {
  e <- substitute(expr)
  env <- parent.frame()
  median(vapply(seq_len(times), function(i) system.time(eval(e, env))[["elapsed"]], 0))
}
rows <- lapply(c(20, 10, 5, 2.5, 1, 0.5), function(cell) {
  r <- grid(cell) + 0
  many <- if (cell >= 2.5) 5 else 3
  m <- dam_model(r, line, up)
  s <- stage_for_volume(m, need)
  e <- embankment(m, s$level_m, dam_design())
  t_dam <- secs({ m <- dam_model(r, line, up); s <- stage_for_volume(m, need) }, many)
  t_curve <- secs(stage_storage(m, engine = "native"), many)
  t_fill <- secs(embankment(m, s$level_m, dam_design()), many)
  t_net <- secs(flow_network(r), if (cell >= 1) many else 1)
  t_sites <- secs(find_dam_sites(r, volume = need, unit = "m3", max_length = 250, max_depth_m = 6, n = 5), if (cell >= 1) 3 else 1)
  k <- data.frame(cell_m = cell, cells = terra::ncell(r), pool_cells = sum(m$level < s$level_m), depth_m = s$depth_m,
                  level_m = s$level_m, area_ha = s$area_m2 / 1e4, fill_m3 = e$fill_m3, net_m3 = e$net_storage_m3,
                  dam_s = t_dam, curve_s = t_curve, embankment_s = t_fill, network_s = t_net, screening_s = t_sites)
  print(k, digits = 6)
  k
})
write.csv(do.call(rbind, rows), file.path(out, "benchmark.csv"), row.names = FALSE)
cat(R.version.string, "terra", as.character(packageVersion("terra")), "damterra", as.character(packageVersion("damterra")), "\n")
