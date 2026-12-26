#' Place a dam on an elevation model
#'
#' Finds the terrain that a pool behind a dam would cover at every water level,
#' up to the level where water would first escape. Everything else in the
#' package works from this model.
#'
#' @details
#' The dam cuts the links between neighbouring cells along the line and has no
#' thickness. It may be straight or have any number of bends. Water starts at the
#' lowest upstream cell touching the dam and spreads between cells that share an
#' edge, so low ground that is not connected is left out until a rising pool
#' reaches it.
#'
#' The usable level stops at the first of these, reported as `limit_reason`:
#' * `"lower dam end"`: the pool would overtop the lower end of the line.
#'   [extend_dam()] can lengthen it.
#' * `"bypass around dam"`: water would flow round the dam.
#' * `"edge of DEM"` or `"gap in DEM"`: the terrain data ends there. The real
#'   limit is unknown, so use a larger or repaired elevation model.
#'
#' Use bare-earth terrain with its natural hollows left in.
#'
#' @section Road embankments:
#' Elevation models show roads and railways as solid walls, because culverts
#' underneath are invisible from above. The pool then stops at the embankment
#' until it overtops, and the storage beyond is missed. Pass the known crossings
#' as `culverts` to let water through. [suggest_culverts()] looks for likely ones.
#' A culvert opens once water stands above the ground at both of its ends. It has
#' no size limit, and the embankment itself still takes up space in the pool.
#'
#' @param dem Elevation model: a one-layer [terra::SpatRaster] or file path, in
#'   a projected coordinate system, with elevations increasing upwards.
#' @param dam The dam as a matrix of x and y points in order from one end to the
#'   other, in the coordinate system of `dem`, or a layer holding one line
#'   ('terra' or 'sf').
#' @param upstream One point on the side that should hold water: x and y, or a
#'   point layer. If left out, the side with the higher valley floor is used and
#'   a message says so.
#' @param z_unit Elevation unit of `dem`: `"m"`, `"ft"` (international) or
#'   `"us-ft"` (US survey). Horizontal units are read from the coordinate system.
#' @param culverts Optional openings through embankments: a layer of lines, or a
#'   four-column matrix of x and y at one end and x and y at the other. Ends snap
#'   to the lowest of the nine nearest cells.
#' @param max_cells Largest accepted elevation model, in cells.
#' @return An object of class `dam_model`. Useful elements are `base_m` (lowest
#'   upstream ground at the dam), `limit_m` (highest usable water level),
#'   `limit_reason`, `capacity_m3` (volume at that level), `length_m` (dam
#'   length) and `profile` (ground along the dam). [plot()][plot.dam_model]
#'   draws it.
#' @seealso [stage_storage()], [stage_for_volume()], [dam_catchment()],
#'   [find_dam_sites()]
#' @examples
#' v <- example_valley()
#' m <- dam_model(v$dem, v$dam, v$upstream)
#' m
#'
#' # The same dam with a bend in the middle
#' bent <- rbind(v$dam[1, ], c(500455, 4000640), v$dam[2, ])
#' dam_model(v$dem, bent, v$upstream)$capacity_m3
#' @export
dam_model <- function(dem, dam, upstream = NULL, z_unit = "m", culverts = NULL,
                      max_cells = 2e7) {
  r <- .read_dem(dem, max_cells)
  f <- .z_factor(z_unit)
  dam <- .as_line(dam, r)
  z <- terra::values(r, mat = FALSE) * f
  if (is.null(upstream)) {
    if (anyNA(terra::cellFromXY(r, dam)))
      stop("The dam must lie inside `dem`.", call. = FALSE)
    upstream <- .guess_upstream(r, z, dam)
    message("Upstream side chosen from the valley floor. Set `upstream` to change it.")
  } else {
    upstream <- .as_point(upstream, r)
  }
  .build_model(r, z, dam, upstream, z_unit, .as_gates(culverts, r, z))
}

.build_model <- function(r, z, dam, upstream, z_unit = "m", gates = NULL, enough = Inf) {
  at <- terra::cellFromXY(r, rbind(dam, upstream))
  if (anyNA(at)) stop("The dam and `upstream` must lie inside `dem`.", call. = FALSE)
  if (any(!is.finite(z[at])))
    stop("The dam points and `upstream` must lie on terrain with data.", call. = FALSE)
  b <- .barrier(r, dam, upstream)
  links <- b$links
  if (any(!is.finite(z[links])))
    stop("The dam crosses a gap in `dem`.", call. = FALSE)
  nc <- ncol(r)
  if (length(gates)) {
    through <- .crossings(.cell_rc(gates[, 1], nc), .cell_rc(gates[, 2], nc), b$grid, b$side)
    if (any(through != 0))
      stop("A culvert passes through the dam. Remove it or shorten it.", call. = FALSE)
  }
  face <- unique(links[, 1])
  seed <- face[which.min(z[face])]
  base <- z[seed]
  area <- .cell_area(r)
  fl <- .pool_flood(z, nc, seed, links, min(z[at[c(1L, nrow(dam))]]), gates, enough / area)
  if (is.null(fl))
    stop("No pool can form here. Check the upstream side, the dam ends and the ",
         "extent of `dem`.", call. = FALSE)
  scale <- terra::linearUnits(r)

  # Storage is piecewise linear in level between the levels where cells join.
  ground <- z[fl$cell]
  k <- which(!duplicated(fl$level, fromLast = TRUE))
  steps <- data.frame(level = fl$level[k], cells = k,
                      ground = cumsum(ground - base)[k])
  steps$top <- c(steps$level[-1], fl$limit)
  steps$volume <- ((steps$top - base) * steps$cells - steps$ground) * area

  length_m <- .line_length(dam) * scale
  joins <- fl$level[match(links[, 1], fl$cell)]
  joins[is.na(joins)] <- Inf
  contact <- data.frame(from = b$breaks[-length(b$breaks)] * length_m,
                        to = b$breaks[-1] * length_m, level = joins)
  n <- ceiling(length_m / scale / min(terra::res(r)) * 2) + 1L
  s <- seq(0, length_m / scale, length.out = n)
  profile <- data.frame(distance_m = s * scale,
                        ground_m = z[terra::cellFromXY(r, .along(dam, s)$xy)])

  structure(list(
    dem = r, z_unit = z_unit, dam = dam, upstream = as.numeric(upstream),
    base_m = base, limit_m = fl$limit, limit_reason = fl$reason,
    capacity_m3 = max(steps$volume), length_m = length_m, profile = profile,
    seed = seed, links = links, side = b$side, contact = contact, gates = gates,
    cell = fl$cell, ground = ground, level = fl$level, cell_area = area, steps = steps
  ), class = "dam_model")
}

.check_model <- function(x) {
  if (!inherits(x, "dam_model"))
    stop("`model` must come from dam_model().", call. = FALSE)
}

#' @export
print.dam_model <- function(x, ...) {
  n <- function(v, d = 1) formatC(v, format = "f", digits = d, big.mark = ",")
  ft <- function(v) paste0(n(v), " m (", n(v / 0.3048), " ft)")
  full <- stage_storage(x, x$limit_m, engine = "native")
  bends <- nrow(x$dam) - 2L
  cat("<dam_model>\n",
      "  Dam axis:                 ", ft(x$length_m),
      if (bends) paste0(", ", bends, " bend", if (bends > 1) "s"), "\n",
      "  Lowest ground at axis:    ", ft(x$base_m), "\n",
      "  Maximum water surface:    ", ft(x$limit_m), ", limited by ", x$limit_reason, "\n",
      "  Maximum depth at dam:     ", ft(x$limit_m - x$base_m), "\n",
      "  Reservoir area:           ", n(full$area_m2 / 1e4, 2), " ha (",
      n(convert_units(full$area_m2, "m2", "acre"), 2), " acres)\n",
      "  Storage:                  ", n(x$capacity_m3, 0), " m3 (",
      n(convert_units(x$capacity_m3, "m3", "acre-ft"), 1), " acre-ft)\n", sep = "")
  if (length(x$gates)) cat("  Open culverts:           ", nrow(x$gates), "\n")
  if (x$limit_reason %in% c("edge of DEM", "gap in DEM"))
    cat("  Note: the elevation data end before the reservoir does. Capacity is not established.\n")
  invisible(x)
}
