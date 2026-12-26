## ---- axis | Definition of the dam axis | The dam is a line between two abutments, with any number of bends. The highest usable level and the feature that limits it are reported with the dam.
library(damterra)
v <- example_valley()

m <- dam_model(v$dem, v$dam, v$upstream)
m
## ---- storage | Water level for a required storage | Storage requirements are given in metric or US units, for example the runoff volumes of design storms. The solution uses the complete storage relation and requires no iteration over water levels. | fig 5.7 4.5
need <- stage_for_volume(m, c(90, 200, 340), unit = "acre-ft")
need[c("volume", "status", "level_m", "depth_m", "area_m2")]

plot(m, need$level_m[2])
## ---- types | Dam type and estimated quantities | Embankments, walls and sheet pile walls are measured on the ground surface. Faces can have benches and several slopes, and the volume that the upstream face displaces is deducted from the storage. | fig 7 3.6
design <- dam_design(freeboard_m = 1, crest_width_m = 3,
                     slope_up = 3, slope_down = 2.5)
q <- embankment(m, need$level_m[2], design)
q[c("height_m", "crest_length_m", "fill_m3", "net_storage_m3")]

plot(m, need$level_m[2], type = "section", design = design)
## ---- sites | Screening for alternative sites | Alignments along the stream network are evaluated for a required storage and ranked by storage per unit of fill, by other criteria or by a weighted score. Every rejected crossing is recorded with the reason. | fig 7 4
s <- find_dam_sites(v$dem, volume = 150, unit = "acre-ft",
                    max_length = 350, spacing = 50, n = 5,
                    design = design, overlap = FALSE)

plot(s, "crossings")
## ---- uncertainty | Uncertainty of the water depth | A Monte Carlo simulation propagates the errors of terrain elevation, dam alignment and required volume, and reports the contribution of each source. | fig 7 3
set.seed(1)
u <- dam_uncertainty(site_model(s, 1), 150, "acre-ft",
                     terrain_sd_m = 0.3, volume_cv = 0.15,
                     runs = 40)

plot(u)
## ---- undam | Analysis at an existing dam | Recent elevation data show existing dams as ground. The dam is removed and the surface beneath it is reconstructed by one of several methods, so that the original site can be analyzed like a proposed one. | fig 7 3.3
away <- abs(terra::init(v$dem, "x") - v$dam[1, 1])
dam <- 114 - terra::clamp(away - 3, lower = 0) / 2.5
lidar <- max(v$dem, dam)

plot(compare_undam(lidar, v$dam))
## ---- report | Site report | The report is a single page with key figures, site plan, cross sections, storage relation, quantities, assumptions and limitations. It opens in any browser and prints to PDF. | show
dam_report(m, "site-report.html", volume = c(90, 200, 340),
           unit = "acre-ft", design = design, sites = s,
           title = "Example valley")
