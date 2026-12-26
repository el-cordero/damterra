# Terrain as the application holds it.
example_terrain <- function() {
  v <- damterra::example_valley()
  list(name = "Example valley (synthetic)", dem = v$dem, z_unit = "m", dam = v$dam, up = v$upstream,
       example = TRUE)
}

open_terrain <- function(dem, z_unit, name = NULL) {
  if (is.character(dem)) {
    if (is.null(name)) name <- basename(dem)
    dem <- terra::rast(dem)
  }
  if (terra::nlyr(dem) > 1L) dem <- dem[[1]]
  crs <- terra::crs(dem)
  if (!nzchar(crs)) stop("The raster has no coordinate reference system. Assign one before loading it.")
  if (isTRUE(terra::is.lonlat(dem))) {
    # Longitude and latitude need a flat grid before anything can be measured.
    e <- as.vector(terra::ext(dem))
    zone <- floor((mean(e[1:2]) + 180) / 6) %% 60 + 1
    epsg <- (if (mean(e[3:4]) >= 0) 32600 else 32700) + zone
    dem <- terra::project(dem, paste0("EPSG:", epsg), method = "bilinear")
    name <- paste0(name, " (reprojected to UTM zone ", zone, ")")
  }
  list(name = if (is.null(name)) "Terrain" else name, dem = dem, z_unit = z_unit,
       dam = NULL, up = NULL, example = FALSE)
}

z_metres <- function(terrain) c(m = 1, ft = 0.3048, `us-ft` = 1200 / 3937)[[terrain$z_unit]]

# Coordinates between the map (longitude, latitude) and the terrain.
to_terrain <- function(xy, dem) unname(move_points(as.matrix(xy), "EPSG:4326", terra::crs(dem)))
to_map <- function(xy, dem) unname(move_points(as.matrix(xy), terra::crs(dem), "EPSG:4326"))

# Some conversions between datums ask for correction grids from the internet and give no
# coordinates when these cannot be downloaded. NAD 83 and WGS 84 differ by only about a metre
# or two, so on such a connection the correction is left out.
plain_crs <- function(crs) {
  p <- tryCatch(terra::crs(crs, proj = TRUE), error = function(e) "")
  if (!grepl("[+]datum=(NAD83|WGS84)|[+]ellps=(GRS80|WGS84)", p)) return(NULL)
  p <- gsub("[+](datum|ellps|towgs84|nadgrids|type)=[^ ]*", "", p)
  trimws(paste(gsub(" +", " ", p), "+ellps=GRS80"))
}
move_points <- function(xy, from, to) {
  out <- suppressWarnings(terra::project(xy, from = from, to = to))
  if (all(is.finite(out)) || !all(is.finite(xy))) return(out)
  a <- plain_crs(from)
  b <- plain_crs(to)
  if (is.null(a) || is.null(b)) out else suppressWarnings(terra::project(xy, from = a, to = b))
}
move_layer <- function(v, to) {
  out <- suppressWarnings(tryCatch(terra::project(v, to), error = function(e) NULL))
  whole <- function(x) !is.null(x) && nrow(terra::crds(x)) == nrow(terra::crds(v)) && all(is.finite(terra::crds(x)))
  if (nrow(v) == 0 || whole(out)) return(out)
  a <- plain_crs(terra::crs(v))
  b <- plain_crs(to)
  if (is.null(a) || is.null(b)) return(terra::project(v, to))
  suppressWarnings(terra::crs(v) <- a)
  v <- terra::project(v, b)
  suppressWarnings(terra::crs(v) <- to)
  v
}
map_bounds <- function(r) {
  e <- as.vector(terra::ext(r))
  if (!isTRUE(terra::is.lonlat(r)))
    e <- as.vector(terra::ext(terra::project(terra::ext(r), from = terra::crs(r), to = "EPSG:4326")))
  unname(e[c(1, 3, 2, 4)])
}

as_png <- function(array) {
  paste0("data:image/png;base64,",
         gsub("[\r\n]", "", jsonlite::base64_enc(png::writePNG(array))))
}

# Colour values with a ramp, warp to the map's projection and wrap as a picture.
picture <- function(rgba, method = "bilinear") {
  web <- terra::project(rgba, "EPSG:3857", method = method)
  v <- terra::values(web)
  a <- array(0, c(nrow(web), ncol(web), 4))
  for (k in 1:4) {
    x <- v[, k]
    x[!is.finite(x)] <- 0
    a[, , k] <- matrix(pmin(1, pmax(0, x)), nrow(web), byrow = TRUE)
  }
  list(url = as_png(a), bounds = map_bounds(web))
}

ramp_values <- function(x, colours, range = base::range(x, na.rm = TRUE)) {
  t <- (x - range[1]) / max(1e-9, diff(range))
  t[!is.finite(t)] <- 0
  grDevices::colorRamp(colours)(pmin(1, pmax(0, t))) / 255
}

# Neutral relief with a faint warm tint on high ground, so that water stands out.
terrain_picture <- function(terrain, size = 1500) {
  r <- terrain$dem
  k <- max(1, ceiling(max(dim(r)[1:2]) / size))
  if (k > 1) r <- terra::aggregate(r, k, na.rm = TRUE)
  names(r) <- "z"
  s <- terra::terrain(r * z_metres(terrain) / terra::linearUnits(r), c("slope", "aspect"),
                      unit = "radians")
  steep <- stats::quantile(terra::values(s[["slope"]], mat = FALSE), 0.9, na.rm = TRUE)
  # Stretch gentle terrain so that it still shows relief.
  lift <- min(6, max(1, 0.5 / max(steep, 0.02)))
  s[["slope"]] <- atan(tan(s[["slope"]]) * lift)
  light <- Reduce(`+`, lapply(c(270, 315, 0), function(d)
    terra::shade(s[["slope"]], s[["aspect"]], 45, d))) / 3
  l <- terra::values(light, mat = FALSE)
  l[!is.finite(l)] <- 0.7
  z <- terra::values(r, mat = FALSE)
  tint <- ramp_values(z, c("#e3ebe6", "#eceee6", "#f3efe4", "#f4eee3", "#fbf9f5"))
  q <- stats::quantile(l, c(0.02, 0.98), na.rm = TRUE)
  bright <- 0.7 + 0.33 * pmin(1, pmax(0, (l - q[1]) / max(1e-9, diff(q))))
  out <- terra::rast(r, nlyrs = 4)
  terra::values(out) <- cbind(tint * bright, as.numeric(is.finite(z)))
  picture(out)
}

# Contour lines, or a sentence that says why there are none. `step` is the interval in the
# display unit, and `NA` chooses one.
terrain_contours <- function(terrain, unit_m, cells = 2.5e5, step = NA) {
  r <- terrain$dem * (z_metres(terrain) / unit_m)
  k <- max(1, ceiling(sqrt(terra::ncell(r) / cells)))
  if (k > 1) r <- terra::aggregate(r, k, na.rm = TRUE)
  z <- as.vector(terra::minmax(r, compute = TRUE))
  if (!all(is.finite(z)) || diff(z) <= 0) return(NULL)
  if (!length(step) || !is.finite(step)) {
    steps <- c(1, 2, 5) * 10^rep(-1:4, each = 3)
    step <- steps[which(diff(z) / steps <= 26)[1]]
  }
  if (diff(z) / step > 400)
    return("The contour interval is too small for this terrain. Choose a larger interval.")
  low <- ceiling(z[1] / step) * step
  if (low > z[2]) return("The contour interval is larger than the relief of this terrain.")
  levels <- seq(low, z[2], by = step)
  v <- terra::as.contour(r, levels = levels)
  v$main <- as.integer(abs(v$level / step - 5 * round(v$level / step / 5)) < 1e-6)
  list(json = geojson(v), step = step)
}

geojson <- function(v) {
  if (is.null(v) || !nrow(v)) return(NULL)
  f <- tempfile(fileext = ".geojson")
  on.exit(unlink(f))
  terra::writeVector(move_layer(v, "EPSG:4326"), f, filetype = "GeoJSON",
                     options = "COORDINATE_PRECISION=7")
  paste(readLines(f, warn = FALSE), collapse = "")
}

pool_picture <- function(model, level_m) {
  if (damterra::stage_storage(model, level_m, engine = "native")$area_m2 == 0) return(NULL)
  d <- terra::trim(damterra::pool_depth(model, level_m))
  k <- max(1, ceiling(max(dim(d)[1:2]) / 900))
  if (k > 1) d <- terra::aggregate(d, k, fun = "max", na.rm = TRUE)
  x <- terra::values(d, mat = FALSE)
  out <- terra::rast(d, nlyrs = 4)
  terra::values(out) <- cbind(ramp_values(x, c("#c5e2f0", "#7fbcdb", "#3a8dbd", "#155f92", "#0b3c63"),
                                          c(0, max(x, na.rm = TRUE))), as.numeric(is.finite(x)))
  c(picture(out, "near"), list(top_m = max(x, na.rm = TRUE)))
}

read_layer <- function(path, name) {
  ext <- tolower(tools_ext(name))
  if (ext == "zip") {
    dir <- tempfile("layer_")
    utils::unzip(path, exdir = dir)
    path <- list.files(dir, "\\.(shp|gpkg|geojson|json|kml)$", full.names = TRUE,
                       recursive = TRUE, ignore.case = TRUE)[1]
    if (is.na(path)) stop("The archive contains no shapefile, GeoPackage, GeoJSON or KML file.")
  }
  v <- terra::vect(path)
  if (!nzchar(terra::crs(v))) stop("The layer has no coordinate reference system.")
  if (nrow(v) > 5000) stop("The layer has more than 5,000 features. Clip it to the study area.")
  v
}
tools_ext <- function(x) sub(".*\\.", "", x)

# Geometry of the dam line ------------------------------------------------------

# Side of the line a point lies on, judged by the nearest stretch: 1 or -1.
side_of <- function(dam, p) {
  best <- c(Inf, 0, 0)
  for (k in seq_len(nrow(dam) - 1L)) {
    a <- dam[k, ]
    v <- dam[k + 1, ] - a
    t <- min(1, max(0, sum((p - a) * v) / sum(v^2)))
    d <- sqrt(sum((p - a - t * v)^2))
    s <- v[1] * (p[2] - a[2]) - v[2] * (p[1] - a[1])
    square <- abs(s) / sqrt(sum(v^2))
    if (d < best[1] - 1e-9 || (d < best[1] + 1e-9 && square > best[3])) best <- c(d, sign(s), square)
  }
  if (best[2] >= 0) 1 else -1
}

# A point just off the longest stretch, on the chosen side.
point_beside <- function(dam, side, distance) {
  v <- dam[-1, , drop = FALSE] - dam[-nrow(dam), , drop = FALSE]
  len <- sqrt(rowSums(v^2))
  k <- which.max(len)
  mid <- (dam[k, ] + dam[k + 1, ]) / 2
  mid + side * distance * c(-v[k, 2], v[k, 1]) / len[k]
}

# Barbs on the water side, as geologists draw them on a fault. They keep clear of the
# vertices and of the handles halfway between them.
dam_teeth <- function(dam, side, crs) {
  v <- dam[-1, , drop = FALSE] - dam[-nrow(dam), , drop = FALSE]
  len <- sqrt(rowSums(v^2))
  at <- if (nrow(v) == 1) c(1, 2, 4, 5) / 6 else c(1, 3) / 4
  parts <- list()
  for (k in seq_along(len)) {
    size <- min(sum(len) / 30, len[k] / (3 * length(at)))
    d <- v[k, ] / len[k]
    q <- side * c(-d[2], d[1])
    for (t in at) {
      p <- dam[k, ] + v[k, ] * t
      parts[[length(parts) + 1]] <- cbind(length(parts) + 1, 1,
        rbind(p - d * size, p + d * size, p + q * size * 1.7, p - d * size), 0)
    }
  }
  terra::vect(unname(do.call(rbind, parts)), type = "polygons", crs = crs)
}
