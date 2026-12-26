#' Compare a dam at several water depths
#'
#' Tabulates how storage, flooded area, dam length, dam quantities and the usual
#' screening ratios change with the depth of water at one site. Ratios often improve
#' up to a certain depth and then level off or worsen, which helps to choose a height. The
#' crest follows the water level, so a fixed `crest_m` in `design` is not used.
#'
#' @inheritParams stage_storage
#' @inheritParams embankment
#' @param depth_m Water depths at the dam, in metres. The default is `n` even steps up
#'   to the highest usable level.
#' @param n Number of steps when `depth_m` is not given.
#' @param catchment_m2 Optional drainage area, for example from [dam_catchment()]. Adds
#'   storage as a depth of runoff.
#' @return A data frame of class `dam_depths` with the columns of [embankment()] and
#' * `depth_m`: depth of water at the dam,
#' * `area_m2`: flooded area,
#' * `mean_depth_m`: storage divided by flooded area. Shallow reservoirs lose more to
#'   evaporation and take more land for the same volume,
#' * `runoff_mm`: storage spread over the drainage area, if `catchment_m2` is given,
#' * `catchment_ratio`: drainage area divided by flooded area, if `catchment_m2` is given.
#' @examples
#' v <- example_valley()
#' m <- dam_model(v$dem, v$dam, v$upstream)
#' d <- compare_depths(m, n = 6)
#' d[c("depth_m", "storage_m3", "fill_m3", "storage_ratio")]
#' plot(d)
#' @export
compare_depths <- function(model, depth_m = NULL, n = 12, design = dam_design(),
                           catchment_m2 = NULL) {
  .check_model(model)
  top <- model$limit_m - model$base_m
  if (is.null(depth_m)) {
    .check_number(n, "n")
    depth_m <- top * seq_len(n) / n
  }
  .check_number(depth_m, "depth_m", scalar = FALSE)
  if (any(depth_m > top * (1 + 1e-9)))
    stop("`depth_m` must not exceed ", signif(top, 4), " m for this dam.", call. = FALSE)
  level <- pmin(model$limit_m, model$base_m + sort(depth_m))
  s <- stage_storage(model, level, engine = "native")
  design <- .floating(design)
  e <- embankment(model, level, design)
  out <- data.frame(depth_m = s$depth_m, e[c("level_m", "crest_m", "height_m", "crest_length_m")],
                    area_m2 = s$area_m2, e[c("storage_m3", "net_storage_m3", "fill_m3",
                                             "footprint_m2", "sheet_m2", "storage_ratio")],
                    mean_depth_m = ifelse(s$area_m2 > 0, s$volume_m3 / s$area_m2, NA),
                    closed = e$closed)
  if (!is.null(catchment_m2)) {
    .check_number(catchment_m2, "catchment_m2")
    out$runoff_mm <- 1000 * s$volume_m3 / catchment_m2
    out$catchment_ratio <- catchment_m2 / s$area_m2
  }
  structure(out, class = c("dam_depths", "data.frame"), design = design)
}

#' @rdname compare_depths
#' @param x Result of `compare_depths()`.
#' @param units `"metric"` or `"us"`.
#' @param ... Not used.
#' @export
plot.dam_depths <- function(x, units = c("metric", "us"), ...) {
  us <- match.arg(units) == "us"
  design <- attr(x, "design")
  if (is.null(design)) design <- dam_design()
  words <- .design_words(design)
  sheet <- design$type == "sheet"
  d <- convert_units(x$depth_m, "m", if (us) "ft" else "m")
  len <- if (us) "ft" else "m"
  k <- list(
    list("Storage", convert_units(x$storage_m3, "m3", if (us) "acre-ft" else "m3") /
           (if (us) 1 else 1000), if (us) "acre-ft" else "thousand m\u00b3"),
    list("Flooded area", convert_units(x$area_m2, "m2", if (us) "acre" else "ha"),
         if (us) "acres" else "ha"),
    if (sheet) list("Sheet area", x$sheet_m2 / (if (us) 0.3048^2 else 1), if (us) "ft\u00b2" else "m\u00b2") else
      list(words$fill, x$fill_m3 / (if (us) 0.9144^3 * 1000 else 1000),
           if (us) "thousand yd\u00b3" else "thousand m\u00b3"),
    if (sheet) list("Net storage per unit of sheet", x$net_storage_m3 / x$sheet_m2 / (if (us) 0.3048 else 1),
                    if (us) "ft\u00b3 per ft\u00b2" else "m\u00b3 per m\u00b2") else
      list(paste("Net storage per unit of", if (words$name == "wall") "wall" else "fill"), x$storage_ratio, "ratio"))
  old <- .theme(mfrow = c(2, 2), mar = c(3.6, 3.8, 2.2, 1))
  on.exit(graphics::par(old))
  for (p in k) {
    ok <- is.finite(p[[2]])
    .frame(c(0, 1.05 * max(p[[2]][ok])), c(0, 1.06 * max(d)), p[[3]], paste0("Water depth (", len, ")"), p[[1]])
    graphics::lines(p[[2]][ok], d[ok], lwd = 2, col = .ink$water)
    graphics::points(p[[2]][ok], d[ok], pch = 21, bg = "white", col = .ink$water, lwd = 1.5,
                     cex = 0.8)
  }
  invisible(x)
}

#' Ground profile up the valley
#'
#' Follows the main stream from the dam upstream until the ground rises above the pool.
#' Drawn with the water level, this is the long section of the reservoir.
#'
#' @inheritParams stage_storage
#' @param level_m Follow the stream until the ground is above this level. The default is
#'   the highest usable level.
#' @param flow Optional result of [flow_network()] for the same terrain.
#' @return A data frame with `distance_m` from the dam, `ground_m`, and the position `x`
#'   and `y`.
#' @examples
#' v <- example_valley()
#' m <- dam_model(v$dem, v$dam, v$upstream)
#' p <- valley_profile(m)
#' tail(p, 2)
#' plot(m, 112, type = "profile")
#' @export
valley_profile <- function(model, level_m = model$limit_m, flow = NULL) {
  .check_level(model, level_m)
  r <- model$dem
  if (is.null(flow)) {
    # The pool and a margin are enough to trace the stream inside it.
    p <- terra::xyFromCell(r, model$cell)
    pad <- 12 * max(terra::res(r))
    g <- terra::crop(r, terra::intersect(terra::ext(r), terra::ext(
      min(p[, 1]) - pad, max(p[, 1]) + pad, min(p[, 2]) - pad, max(p[, 2]) + pad)), snap = "out")
    z <- terra::values(g, mat = FALSE) * .z_factor(model$z_unit)
    gates <- if (length(model$gates)) {
      e <- terra::xyFromCell(r, c(t(model$gates)))
      k <- seq(1, nrow(e), 2)
      .as_gates(cbind(e[k, , drop = FALSE], e[k + 1, , drop = FALSE]), g, z)
    }
    flow <- .network(g, z, gates, "native", "fill", NULL)
  } else {
    if (!inherits(flow, "flow_network") ||
        !isTRUE(terra::compareGeom(flow$area_m2, r, stopOnError = FALSE)))
      stop("`flow` must come from flow_network() for the same elevation model.", call. = FALSE)
    g <- r
    z <- terra::values(g, mat = FALSE) * .z_factor(model$z_unit)
  }
  drains <- terra::values(flow$area_m2, mat = FALSE)
  # Start at the pool cell that carries the most water, just before the dam. The stream
  # may leave it diagonally, so the cells along the dam are not enough to find it.
  pool <- terra::cellFromXY(g, terra::xyFromCell(r, model$cell))
  pool <- pool[!is.na(pool)]
  at <- pool[which.max(drains[pool])]
  main <- integer(length(drains))
  o <- which(!is.na(flow$to) & flow$to > 0L)
  # Stay upstream of the dam.
  inside <- logical(length(drains))
  inside[pool] <- TRUE
  o <- o[order(inside[o], drains[o])]
  main[flow$to[o]] <- o
  path <- at
  while (main[at] > 0L && length(path) < length(drains) && z[at] <= level_m) {
    at <- main[at]
    path <- c(path, at)
  }
  xy <- terra::xyFromCell(g, path)
  d <- c(0, cumsum(sqrt(rowSums((xy[-1, , drop = FALSE] - xy[-nrow(xy), , drop = FALSE])^2))))
  data.frame(distance_m = d * terra::linearUnits(r), ground_m = z[path], x = xy[, 1], y = xy[, 2])
}

# Classes of a land layer on a grid, as a factor.
.land_on <- function(land, grid, field = NULL) {
  if (inherits(land, c("sf", "sfc"))) land <- terra::vect(land)
  if (inherits(land, "SpatVector")) {
    if (terra::geomtype(land) != "polygons")
      stop("`land` must be a polygon layer or a raster of classes.", call. = FALSE)
    if (nzchar(terra::crs(land)) && !terra::same.crs(land, grid))
      land <- terra::project(land, terra::crs(grid))
    if (is.null(field)) field <- names(land)[1]
    if (!length(field) || !field %in% names(land))
      stop("`field` must name a column of `land` that holds the classes.", call. = FALSE)
    v <- as.character(land[[field]][[1]])
    lev <- sort(unique(v))
    land$damterra_id <- match(v, lev)
    k <- terra::values(terra::rasterize(land, terra::rast(grid), "damterra_id"), mat = FALSE)
  } else if (inherits(land, "SpatRaster")) {
    if (terra::nlyr(land) != 1L) stop("`land` must have one layer.", call. = FALSE)
    tab <- if (terra::is.factor(land)) terra::cats(land)[[1]]
    v <- terra::values(land, mat = FALSE)
    land <- terra::rast(land)
    terra::values(land) <- v
    if (!isTRUE(terra::compareGeom(land, grid, stopOnError = FALSE)))
      land <- if (terra::same.crs(land, grid)) terra::resample(land, terra::rast(grid), "near") else
        terra::project(land, terra::rast(grid), method = "near")
    v <- terra::values(land, mat = FALSE)
    lev <- sort(unique(v[is.finite(v)]))
    k <- match(v, lev)
    lev <- if (is.null(tab)) as.character(lev) else as.character(tab[match(lev, tab[[1]]), 2])
  } else stop("`land` must be a polygon layer or a raster of classes.", call. = FALSE)
  k[is.na(k)] <- length(lev) + 1L
  factor(c(lev, "unclassified")[k], levels = c(lev, "unclassified"))
}

#' Land affected by the pool
#'
#' Overlays the pool on a map of land use, habitat, ownership or any other classes and
#' reports how much of each would be flooded.
#'
#' @inheritParams pool_depth
#' @param land A raster of classes, or a polygon layer with one attribute per class.
#' @param field Column of a polygon layer that holds the classes. The default is the
#'   first one.
#' @return A data frame with `class`, `area_m2` and `share` of the flooded area, largest
#'   first. Ground outside every class is `"unclassified"`.
#' @examples
#' v <- example_valley()
#' m <- dam_model(v$dem, v$dam, v$upstream)
#' meadow <- terra::vect("POLYGON ((500400 4000400, 500600 4000400, 500600 4000900,
#'                        500400 4000900, 500400 4000400))", crs = terra::crs(v$dem))
#' meadow$use <- "meadow"
#' flooded_land(m, 112, meadow)
#' @export
flooded_land <- function(model, level_m, land, field = NULL) {
  .check_level(model, level_m)
  k <- .land_on(land, model$dem, field)
  n <- table(k[model$cell[model$level < level_m]])
  n <- n[n > 0]
  out <- data.frame(class = names(n), area_m2 = as.numeric(n) * model$cell_area)
  out$share <- out$area_m2 / sum(out$area_m2)
  out <- out[order(out$area_m2, decreasing = TRUE), ]
  rownames(out) <- NULL
  out
}
