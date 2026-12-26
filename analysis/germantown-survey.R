# Compares the case study with the records of the Miami Conservancy District from the time of construction.
# Run after germantown.R:  Rscript analysis/germantown-survey.R <folder with lidar tiles> [output folder]
# Sources: Technical Reports, Part VII (Woodward, 1920), Tables VII and X to XII, Figures 13 and 14.
library(terra)
if (file.exists("load.R")) pkgload::load_all("damterra", quiet = TRUE) else library(damterra)
arg <- c(commandArgs(TRUE), rep(NA, 3)); tiles <- arg[1]
out <- if (is.na(arg[2])) "analysis/results" else arg[2]
ft <- 0.3048; acre_ft <- 1233.48184; acre <- 4046.8564; yd3 <- 0.764554858
shift <- -(0.29 * ft + 0.186); to_navd <- function(x) x * ft + shift; from_navd <- function(x) (x - shift) / ft
a <- c(722753.5, 4390524.4); b <- c(722915.5, 4390856.2); inside <- c(722600, 4390720)
along <- (b - a) / sqrt(sum((b - a)^2)); axis <- rbind(a - 6 * along, a, b, b + 6 * along)
measured <- readRDS(file.path(tiles, "section.rds"))

# Storage and area from the topographic survey made before construction, against the lidar terrain at 5 m.
m <- dam_model(rast(file.path(tiles, "ground-5m.tif")), axis, inside, max_cells = 3e7)
s <- read.csv("analysis/data/germantown-survey-1920.csv"); s <- s[to_navd(s$level_ft) <= m$limit_m & to_navd(s$level_ft) > m$base_m, ]
h <- to_navd(s$level_ft); st <- stage_storage(m, h, engine = "native")
net <- vapply(h, function(z) embankment(m, z, measured)$net_storage_m3, 0)
s <- data.frame(s, level_navd_m = h, survey_m3 = s$storage_acre_ft * acre_ft, lidar_net_m3 = net, difference_m3 = net - s$storage_acre_ft * acre_ft,
  difference_pct = 100 * (net / (s$storage_acre_ft * acre_ft) - 1), survey_ha = s$area_acres * acre / 1e4, lidar_ha = st$area_m2 / 1e4)
s$area_difference_pct <- 100 * (s$lidar_ha / s$survey_ha - 1)
print(s[c("level_ft", "survey_m3", "lidar_net_m3", "difference_m3", "difference_pct", "survey_ha", "lidar_ha", "area_difference_pct")], digits = 4)
write.csv(s, file.path(out, "germantown-survey.csv"), row.names = FALSE)

# Fill of the design cross section of the drawings, on the reconstructed ground and on the original ground.
near <- crop(vrt(list.files(tiles, "^USGS_1M.*[.]tif$", full.names = TRUE)), ext(722550, 723250, 4390350, 4391350)); crs(near) <- "EPSG:26916"
cut <- undam(near, rbind(a, b), "valley", details = TRUE); back <- dam_model(cut$ground, rbind(a, b), inside); full <- min(back$limit_m, 240)
face <- cbind(c(0, 40, 50, 125, 135, 225, 235), c(0, 20, 20, 50, 50, 80, 80)) * ft
drawn <- dam_design(crest_width_m = 25 * ft, face_up = face, face_down = face, slope_up = 4, slope_down = 4, crest_m = to_navd(830))
on_model <- vapply(list(measured, drawn), function(d) embankment(back, full, d)$fill_m3, 0)
# Area of the design cross section over level ground at a depth of h feet below the crest, summed along the axis.
half <- function(d) 12.5 + ifelse(d <= 20, 2 * d, ifelse(d <= 50, 50 + 2.5 * (d - 20), ifelse(d <= 80, 135 + 3 * (d - 50), 235 + 4 * (d - 80))))
section_area <- function(h) vapply(h, function(x) if (x <= 0) 0 else { d <- (seq_len(400) - 0.5) / 400 * x; 2 * mean(half(d)) * x }, 0)
level_fill <- function(x, z) { q <- seq(min(x), max(x), 2); sum(section_area(830 - approx(x, z, q, ties = mean)$y)) * 2 / 27 * yd3 }
old <- read.csv("analysis/data/germantown-original-axis-1920.csv")
d <- seq(0, sqrt(sum((b - a)^2)), 0.5); new <- from_navd(extract(cut$ground, cbind(a[1] + d * along[1], a[2] + d * along[2]))[, 1])
floor_ft <- c(original = mean(approx(old[[1]], old[[2]], 430:960)$y), reconstructed = mean(approx(d / ft, new, 430:960)$y))
f <- data.frame(case = c("Published volume", "Measured cross section on reconstructed ground", "Design cross section on reconstructed ground",
    "Design cross section over level ground, reconstructed profile", "Design cross section over level ground, original profile"),
  fill_m3 = c(865000 * yd3, on_model, level_fill(d / ft, new), level_fill(old[[1]], old[[2]])))
f$fill_yd3 <- f$fill_m3 / yd3; f$of_published_pct <- 100 * f$fill_yd3 / 865000
print(f, digits = 5); cat("Mean valley floor along the axis, ft:", round(floor_ft, 1), " difference", round(diff(floor_ft) * ft, 2), "m\n")
write.csv(f, file.path(out, "germantown-design-fill.csv"), row.names = FALSE)
write.csv(rbind(data.frame(ground = "original", from_south_ft = old[[1]], ground_ft = old[[2]]), data.frame(ground = "reconstructed", from_south_ft = round(d / ft, 1), ground_ft = round(new, 2))),
          file.path(out, "germantown-axis-ground.csv"), row.names = FALSE)
