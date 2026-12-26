# Random surface with standard deviation `sd` whose errors are alike over
# roughly `range` cells. The correlation has dropped to 0.05 at that distance.
.error_field <- function(nr, nc, sd, range) {
  if (range <= 1) return(stats::rnorm(nr * nc, 0, sd))
  pad <- ceiling(2 * range)
  a <- stats::nextn(nr + pad)
  b <- stats::nextn(nc + pad)
  sigma <- range / (2 * sqrt(log(20)))
  wave <- function(n) c(0:floor(n / 2), if (n > 2) -(ceiling(n / 2) - 1):-1) / n
  k <- exp(-2 * pi^2 * sigma^2 * outer(wave(a)^2, wave(b)^2, "+"))
  f <- Re(stats::fft(stats::fft(matrix(stats::rnorm(a * b), a, b)) * k, inverse = TRUE)) / (a * b)
  c(t(f[seq_len(nr), seq_len(nc)])) * sd / sqrt(mean(k^2))
}

#' Uncertainty in the required water depth
#'
#' Monte Carlo simulation of the water depth needed to store a volume, with random
#' errors in terrain elevation, dam alignment and the required volume. Each source is
#' also simulated alone, which shows where better data would reduce uncertainty most.
#'
#' @details
#' Terrain error is a smooth random surface added to the elevations. Lidar and
#' other elevation products publish a vertical accuracy (RMSEz) that can be used for
#' `terrain_sd_m`. Nearby cells tend to be wrong together, over a distance set by
#' `terrain_range`. Long ranges matter more, because short ones average out.
#'
#' The dam is shifted at random by about `position_sd`. After each shift its ends
#' are moved outward to the original highest level if there is high enough ground
#' within a quarter of its length.
#'
#' On large terrain the runs use a coarser copy (see `coarse_cells`), and the change
#' from the coarse result without errors is applied to the full-resolution result.
#'
#' Results are ranges for the errors you enter. They do not include mistakes such as
#' missing culverts, wrong units or a drainage area that is too small. Use
#' [set.seed()] first to get the same numbers again.
#'
#' @inheritParams stage_storage
#' @param volume One required volume.
#' @param unit Unit of `volume`, see [convert_units()].
#' @param terrain_sd_m Standard deviation of the elevation error, in metres.
#' @param terrain_range Distance over which elevation errors are alike, in map
#'   units. The default is 20 cells.
#' @param position_sd Standard deviation of the dam position, in map units. The
#'   default is one cell.
#' @param volume_cv Standard deviation of the volume, as a share of `volume`. For
#'   example, 0.2 for a runoff estimate that is good to about 20%.
#' @param runs Number of random runs for each source.
#' @param interval Share of runs inside the reported range.
#' @param coarser Whole numbers. The calculation is also repeated once on terrain
#'   with cells this many times larger.
#' @param coarse_cells The runs use a coarser copy when the terrain around the pool
#'   has more cells than this.
#' @param progress Function called with a number from 0 to 1 as work proceeds.
#' @return An object of class `dam_uncertainty`:
#' * `summary`: one row for the original result, each source alone, and all
#'   together. `depth_low_m`, `depth_mid_m` and `depth_high_m` give the range of
#'   water depth at the dam, and the `level` and `area` columns do the same.
#'   `holds` is the share of runs in which the dam could hold the volume. Ranges
#'   describe only those runs.
#' * `coarser`: results on coarser terrain.
#' * `runs`: every run.
#' @examples
#' v <- example_valley()
#' m <- dam_model(v$dem, v$dam, v$upstream)
#' set.seed(1)
#' dam_uncertainty(m, 65, "MG", terrain_sd_m = 0.3, volume_cv = 0.1, runs = 10)
#' @export
dam_uncertainty <- function(model, volume, unit = "m3", terrain_sd_m = 0.2,
                            terrain_range = NULL, position_sd = NULL, volume_cv = 0,
                            runs = 100, interval = 0.9, coarser = 2, coarse_cells = 2e5,
                            progress = NULL) {
  .check_model(model)
  .check_number(volume, "volume")
  .check_number(terrain_sd_m, "terrain_sd_m", zero = TRUE)
  .check_number(volume_cv, "volume_cv", zero = TRUE)
  .check_number(runs, "runs")
  .check_number(interval, "interval")
  if (interval >= 1) stop("`interval` must be below 1.", call. = FALSE)
  r <- model$dem
  cell <- max(terra::res(r))
  if (is.null(terrain_range)) terrain_range <- 20 * cell
  if (is.null(position_sd)) position_sd <- cell
  .check_number(terrain_range, "terrain_range")
  .check_number(position_sd, "position_sd", zero = TRUE)
  tell <- if (is.null(progress)) function(x) NULL else progress
  need <- volume * .unit_size(unit, "volume")
  start <- stage_for_volume(model, need)

  # Work on the terrain around the pool.
  xy <- rbind(model$dam, terra::xyFromCell(r, model$cell))
  pad <- max(25 * cell, 0.35 * .line_length(model$dam), 4 * position_sd)
  view <- terra::crop(r, terra::intersect(terra::ext(r), terra::ext(
    min(xy[, 1]) - pad, max(xy[, 1]) + pad, min(xy[, 2]) - pad, max(xy[, 2]) + pad)),
    snap = "out")
  z <- terra::values(view, mat = FALSE) * .z_factor(model$z_unit)
  full <- terra::rast(view)
  view <- terra::rast(view)
  zfull <- z
  # A coarser copy keeps at least 20 cells along the dam.
  fold <- min(ceiling(sqrt(terra::ncell(view) / coarse_cells)),
              max(1, floor(.line_length(model$dam) / cell / 20)))
  if (fold > 1) {
    terra::values(view) <- z
    view <- terra::aggregate(view, fold, na.rm = TRUE)
    z <- terra::values(view, mat = FALSE)
    view <- terra::rast(view)
  }
  nr <- nrow(view)
  nc <- ncol(view)
  ends <- if (length(model$gates)) {
    g <- terra::xyFromCell(r, c(t(model$gates)))
    odd <- seq(1, nrow(g), 2)
    cbind(g[odd, , drop = FALSE], g[odd + 1, , drop = FALSE])
  }
  one <- function(z, dam, up, need, grid = view) {
    none <- c(level = NA_real_, depth = NA_real_, area = NA_real_, need = need)
    m <- tryCatch({
      dam <- .extend(dam, model$limit_m, 0.25 * .line_length(dam), min(terra::res(grid)) / 2,
                     function(p) z[terra::cellFromXY(grid, p)])
      attr(dam, "reached") <- NULL
      .build_model(grid, z, dam, up, "m", .as_gates(ends, grid, z), enough = need * (1 + 1e-9))
    }, error = function(e) NULL)
    if (is.null(m)) return(none)
    s <- stage_for_volume(m, need)
    if (s$status != "ok") return(none)
    c(level = s$level_m, depth = s$depth_m, area = s$area_m2, need = need)
  }
  on <- c(terrain = terrain_sd_m > 0, position = position_sd > 0, volume = volume_cv > 0)
  if (!any(on)) stop("Set at least one source of error above zero.", call. = FALSE)
  sets <- as.list(names(on)[on])
  if (sum(on) > 1) sets <- c(sets, list(names(on)[on]))
  title <- c(terrain = "Terrain elevation", position = "Dam alignment", volume = "Required volume")
  labels <- vapply(sets, function(s) if (length(s) > 1) "Combined" else title[[s]], "")
  total <- length(sets) * runs
  zero <- if (fold > 1 && start$status == "ok") one(z, model$dam, model$upstream, need)
  if (anyNA(zero)) zero <- NULL
  out <- lapply(seq_along(sets), function(j) {
    s <- sets[[j]]
    res <- t(vapply(seq_len(runs), function(i) {
      if (i %% 5 == 0) tell(((j - 1) * runs + i) / total)
      zz <- if ("terrain" %in% s)
        z + .error_field(nr, nc, terrain_sd_m,
                         terrain_range / (cell * fold)) else z
      move <- if ("position" %in% s) stats::rnorm(2, 0, position_sd) else c(0, 0)
      want <- if ("volume" %in% s) need * max(0.01, stats::rnorm(1, 1, volume_cv)) else need
      one(zz, sweep(model$dam, 2, move, "+"), model$upstream + move, want)
    }, numeric(4)))
    if (!is.null(zero)) {
      shift <- start$level_m - zero[["level"]]
      res[, 1] <- res[, 1] + shift
      res[, 2] <- res[, 2] + start$depth_m - zero[["depth"]]
      res[, 3] <- res[, 3] * start$area_m2 / zero[["area"]]
    }
    data.frame(source = labels[j], run = seq_len(runs), level_m = res[, 1],
               depth_m = res[, 2], area_m2 = res[, 3], required_m3 = res[, 4])
  })
  tail <- (1 - interval) / 2
  probs <- c(tail, 0.5, 1 - tail)
  band <- function(v) if (all(is.na(v))) rep(NA_real_, 3) else
    unname(stats::quantile(v, probs, na.rm = TRUE))
  row <- function(name, level, depth, area, holds) {
    a <- c(band(depth), band(level), band(area))
    names(a) <- paste0(rep(c("depth", "level", "area"), each = 3), "_", c("low", "mid", "high"),
                       rep(c("_m", "_m", "_m2"), each = 3))
    data.frame(source = name, as.list(a), holds = holds)
  }
  summary <- do.call(rbind, c(
    list(row("Base case", start$level_m, start$depth_m, start$area_m2,
             as.numeric(start$status == "ok"))),
    lapply(out, function(d) row(d$source[1], d$level_m, d$depth_m, d$area_m2,
                                mean(!is.na(d$level_m))))))
  coarse <- do.call(rbind, lapply(coarser[coarser > 1], function(k) {
    g <- full
    terra::values(g) <- zfull
    g <- tryCatch(terra::aggregate(g, k, na.rm = TRUE), error = function(e) NULL)
    a <- if (is.null(g)) rep(NA_real_, 4) else
      one(terra::values(g, mat = FALSE), model$dam, model$upstream, need, terra::rast(g))
    data.frame(cell_m = k * cell * terra::linearUnits(r), level_m = a[[1]], depth_m = a[[2]],
               area_m2 = a[[3]])
  }))
  tell(1)
  structure(list(summary = summary, coarser = coarse, runs = do.call(rbind, out),
                 volume_m3 = need, interval = interval,
                 settings = list(terrain_sd_m = terrain_sd_m, terrain_range = terrain_range,
                                 position_sd = position_sd, volume_cv = volume_cv, runs = runs)),
            class = "dam_uncertainty")
}

#' @export
print.dam_uncertainty <- function(x, ...) {
  s <- x$summary
  cat("<dam_uncertainty> water depth at the dam to hold ",
      formatC(x$volume_m3, format = "f", digits = 0, big.mark = ","), " m3\n",
      "Interval: ", round(100 * x$interval), "% of ", x$settings$runs,
      " simulations per source\n", sep = "")
  print(data.frame(source = s$source, low_m = round(s$depth_low_m, 2),
                   median_m = round(s$depth_mid_m, 2), high_m = round(s$depth_high_m, 2),
                   holds = paste0(round(100 * s$holds), "%")), row.names = FALSE)
  if (length(x$coarser)) {
    cat("Sensitivity to cell size\n")
    print(data.frame(cell_m = x$coarser$cell_m, depth_m = round(x$coarser$depth_m, 2)),
          row.names = FALSE)
  }
  invisible(x)
}

#' Plot uncertainty by source
#'
#' @param x Result of [dam_uncertainty()].
#' @param unit `"m"` or `"ft"`.
#' @param ... Not used.
#' @return `x`, invisibly.
#' @examples
#' v <- example_valley()
#' m <- dam_model(v$dem, v$dam, v$upstream)
#' set.seed(1)
#' plot(dam_uncertainty(m, 65, "MG", runs = 10))
#' @export
plot.dam_uncertainty <- function(x, unit = c("m", "ft"), ...) {
  unit <- match.arg(unit)
  f <- if (unit == "ft") 1 / 0.3048 else 1
  s <- x$summary[-1, ]
  y <- rev(seq_len(nrow(s)))
  mid <- x$summary$depth_mid_m[1] * f
  span <- range(c(s$depth_low_m, s$depth_high_m) * f, mid, na.rm = TRUE)
  if (diff(span) == 0) span <- span + c(-1, 1) * 0.05 * abs(mid)
  old <- .theme(mar = c(3.6, 8.2, 2.2, 1.2))
  on.exit(graphics::par(old))
  .frame(span + c(-0.06, 0.06) * diff(span), c(0.4, nrow(s) + 0.6),
         paste0("Water depth at the dam (", unit, ")"), "",
         sprintf("%d%% range by source of uncertainty", round(100 * x$interval)), ylabels = FALSE)
  graphics::axis(2, y, s$source, lwd = 0, col.axis = .ink$text, cex.axis = 0.85)
  graphics::abline(v = mid, lty = 2, col = .ink$quiet)
  all <- s$source == "Combined"
  graphics::segments(s$depth_low_m * f, y, s$depth_high_m * f, y, lwd = ifelse(all, 10, 7), lend = 1,
                     col = ifelse(all, .ink$water, "#7FB2CC"))
  graphics::points(s$depth_mid_m * f, y, pch = 21, bg = "white", col = .ink$text, cex = 1.2)
  invisible(x)
}
