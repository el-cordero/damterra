#' Pool area and volume at given water levels
#'
#' @details
#' With the native engine, results are exact for the grid: volume is the sum of
#' water depth times cell area over the connected pool, with no interpolation
#' between sampled levels.
#'
#' With `engine = "whitebox"`, the dam is built into a copy of the elevation
#' model at each level and 'WhiteboxTools' fills the terrain behind it. This is
#' an independent calculation and a good check, but it runs the program once per
#' level. It lets water pass between cells that only touch at a corner, so the
#' pool can be slightly larger. If water finds such a route round the dam, the
#' pool cannot reach the level and the result is `NA` with a warning.
#'
#' @param model A model from [dam_model()].
#' @param level_m Water surface elevations in metres, between `model$base_m`
#'   and `model$limit_m`. The default is 101 evenly spaced levels, or 5 with
#'   'WhiteboxTools'.
#' @param engine `"native"` or `"whitebox"`. The default is taken from
#'   `getOption("damterra.engine")`, or `"native"` if that is not set.
#' @return A data frame with one row per level: `level_m`, `depth_m` (at the
#'   lowest upstream cell on the dam), `wet_length_m` (length of dam in contact
#'   with water), `area_m2` and `volume_m3`. Ground that only becomes connected
#'   exactly at a level is not counted at that level.
#' @seealso [us_units()] for feet, acres and gallons.
#' @examples
#' v <- example_valley()
#' m <- dam_model(v$dem, v$dam, v$upstream)
#' stage_storage(m, c(105, 110, 115))
#' @export
stage_storage <- function(model, level_m = NULL, engine = NULL) {
  .check_model(model)
  engine <- .engine(engine)
  if (is.null(level_m))
    level_m <- seq(model$base_m, model$limit_m,
                   length.out = if (engine == "native") 101L else 5L)
  if (!is.numeric(level_m) || !length(level_m) || any(!is.finite(level_m)) ||
      any(level_m < model$base_m | level_m > model$limit_m))
    stop("`level_m` must be between ", signif(model$base_m, 7), " and ",
         signif(model$limit_m, 7), " m for this dam.", call. = FALSE)
  if (engine == "native") {
    s <- model$steps
    j <- findInterval(level_m, s$level, left.open = TRUE) + 1L
    n <- c(0, s$cells)[j]
    volume <- ((level_m - model$base_m) * n - c(0, s$ground)[j]) * model$cell_area
    area <- n * model$cell_area
  } else {
    w <- .wbt_pool(model, level_m)
    volume <- w$volume
    area <- w$area
  }
  k <- order(model$contact$level)
  i <- findInterval(level_m, model$contact$level[k], left.open = TRUE)
  wet <- c(0, cumsum((model$contact$to - model$contact$from)[k]))[i + 1L]
  data.frame(level_m, depth_m = level_m - model$base_m, wet_length_m = wet,
             area_m2 = area, volume_m3 = volume)
}

#' Water level needed to hold a required volume
#'
#' Solves the storage curve backwards, exactly and without interpolating
#' between sampled levels.
#'
#' @details
#' `status` explains each row:
#' * `"ok"`: the dam can hold the volume at `level_m`.
#' * `"exceeds limit"`: the volume is larger than `model$capacity_m3`. The
#'   `short_m3` column gives the gap and the other results are `NA`.
#' * `"side basin joins"`: at one exact level the pool spills into a neighbouring
#'   hollow, so its level-pool volume jumps past the target. No single level
#'   holds this volume, and results are `NA`.
#'
#' `depth_m` is the depth of water at the dam. It is a minimum height before any
#' freeboard, foundation or spillway allowance.
#'
#' @inheritParams stage_storage
#' @param volume Required volumes.
#' @param unit Unit of `volume`, see [convert_units()].
#' @return A data frame with one row per volume: `volume` and `unit` as given,
#'   `status`, the columns of [stage_storage()], and `short_m3`.
#' @examples
#' v <- example_valley()
#' m <- dam_model(v$dem, v$dam, v$upstream)
#' stage_for_volume(m, c(100000, 250000, 900000))
#' us_units(stage_for_volume(m, c(30, 65, 110), "MG"))
#' @export
stage_for_volume <- function(model, volume, unit = "m3") {
  .check_model(model)
  .check_number(volume, "volume", zero = TRUE, scalar = FALSE)
  v <- volume * .unit_size(unit, "volume")
  s <- model$steps
  tol <- 1e-9 * pmax(1, v)
  over <- v > model$capacity_m3 + tol
  j <- pmin(nrow(s), 1L + findInterval(v, s$volume, left.open = TRUE))
  h <- model$base_m + (v / model$cell_area + s$ground[j]) / s$cells[j]
  h <- pmin(s$top[j], pmax(s$level[j], h))
  ans <- stage_storage(model, h, engine = "native")
  jump <- !over & abs(ans$volume_m3 - v) > 1e-7 * pmax(1, v)
  ans[over | jump, ] <- NA_real_
  status <- ifelse(over, "exceeds limit", ifelse(jump, "side basin joins", "ok"))
  data.frame(volume, unit, status, ans,
             short_m3 = ifelse(over, v - model$capacity_m3, 0))
}

.check_level <- function(model, level_m) {
  .check_model(model)
  if (length(level_m) != 1L) stop("Give one `level_m`.", call. = FALSE)
  stage_storage(model, level_m, engine = "native")
}

#' Map the pool at one water level
#'
#' `pool_depth()` returns water depth on the grid of the elevation model.
#' `pool_outline()` returns the flooded area as a polygon, ready for overlays
#' or for writing with [terra::writeVector()].
#'
#' @inheritParams stage_storage
#' @param level_m One water surface elevation in metres.
#' @return `pool_depth()`: a [terra::SpatRaster] of depth in metres, `NA` where
#'   dry. `pool_outline()`: a [terra::SpatVector] with one (possibly multipart)
#'   polygon and the columns of [stage_storage()].
#' @examples
#' v <- example_valley()
#' m <- dam_model(v$dem, v$dam, v$upstream)
#' h <- stage_for_volume(m, 250000)$level_m
#' pool_depth(m, h)
#' pool_outline(m, h)
#' @export
pool_depth <- function(model, level_m) {
  .check_level(model, level_m)
  out <- terra::rast(model$dem)
  a <- rep(NA_real_, terra::ncell(out))
  wet <- model$level < level_m
  a[model$cell[wet]] <- level_m - model$ground[wet]
  terra::values(out) <- a
  names(out) <- "depth_m"
  out
}

#' @rdname pool_depth
#' @export
pool_outline <- function(model, level_m) {
  s <- .check_level(model, level_m)
  if (s$area_m2 == 0) stop("The pool is empty at this level.", call. = FALSE)
  p <- terra::as.polygons(terra::ifel(is.na(pool_depth(model, level_m)), NA, 1L))
  terra::values(p) <- s
  p
}
