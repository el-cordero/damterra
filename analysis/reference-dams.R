# Compares damterra with the 106 reference dams published with LOCASIN (Teschemacher et al., 2020), which are part of the package.
# Run from the repository root:  Rscript analysis/reference-dams.R [output folder]
if (file.exists("load.R")) pkgload::load_all("damterra", quiet = TRUE) else library(damterra)
out <- c(commandArgs(TRUE), "analysis/results")[1]
L <- locasin_dams(); d <- L$dams
own <- do.call(rbind, lapply(d$id, function(i) {
  l <- locasin_dam(i); m <- dam_model(L$dem, l$dam, l$upstream)
  e <- embankment(m, min(d$crest_m[i], m$limit_m), dam_design(0, 3, 2, 2))
  data.frame(net = e$net_storage_m3, fill = e$fill_m3)
}))
each <- data.frame(id = d$id, net_locasin_m3 = d$net_volume_m3, net_damterra_m3 = own$net, fill_locasin_m3 = d$fill_m3, fill_damterra_m3 = own$fill)
each$net_difference_pct <- 100 * (each$net_damterra_m3 / each$net_locasin_m3 - 1)
each$fill_difference_pct <- 100 * (each$fill_damterra_m3 / each$fill_locasin_m3 - 1)
write.csv(each, file.path(out, "reference-dams.csv"), row.names = FALSE)
print(sapply(each[c("net_difference_pct", "fill_difference_pct")], quantile, c(0, .05, .5, .95, 1)))
