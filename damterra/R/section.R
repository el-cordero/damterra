# Faces with benches and steps, dams given as a surface, and sections read from terrain.
# A face is a matrix of points: distance out from the edge of the crest and depth below
# the crest, both in metres.

.check_face <- function(x, name) {
  if (is.null(x)) return(NULL)
  if (is.data.frame(x)) x <- as.matrix(x)
  if (!is.matrix(x) || !is.numeric(x) || ncol(x) != 2L || !nrow(x) || any(!is.finite(x)) || any(x < 0))
    stop("`", name, "` must be a two-column matrix: distance out from the crest and depth below it, in metres.",
         call. = FALSE)
  if (any(diff(x[, 1]) < 0) || any(diff(x[, 2]) < 0))
    stop("`", name, "` must run outward and downward from the crest. A face cannot lean back over itself.",
         call. = FALSE)
  x <- unname(rbind(c(0, 0), x))
  x[c(TRUE, rowSums(abs(diff(x))) > 0), , drop = FALSE]
}

# Slope with which a face carries on below its last point.
.last_slope <- function(face, other) {
  d <- diff(face)
  k <- which(d[, 1] > 0 & d[, 2] > 0)
  if (length(k)) d[max(k), 1] / d[max(k), 2] else other
}

.faces <- function(design, up) if (up) design$face_up else design$face_down

# Depth of a face below the crest, `off` metres out from the edge of the crest.
.face_drop <- function(design, up, off) {
  off <- pmax(0, off)
  slope <- if (up) design$slope_up else design$slope_down
  f <- .faces(design, up)
  if (is.null(f)) return(ifelse(off == 0, 0, off / slope))
  n <- nrow(f)
  k <- findInterval(off, f[, 1])
  out <- numeric(length(off))
  last <- k == n
  out[last] <- f[n, 2] + ifelse(off[last] > f[n, 1], (off[last] - f[n, 1]) / slope, 0)
  i <- which(!last)
  a <- f[k[i], , drop = FALSE]
  b <- f[k[i] + 1L, , drop = FALSE]
  out[i] <- a[, 2] + (off[i] - a[, 1]) * (b[, 2] - a[, 2]) / (b[, 1] - a[, 1])
  # The crest itself stays level, also where a face starts with a vertical step.
  out[off <= 0] <- 0
  out
}

# Corners of a face from the edge of the crest down to a depth: distance from the axis
# and depth.
.face_line <- function(design, up, depth) {
  half <- design$crest_width_m / 2
  slope <- if (up) design$slope_up else design$slope_down
  f <- .faces(design, up)
  if (is.null(f)) f <- matrix(0, 1, 2)
  depth <- max(0, depth)
  n <- nrow(f)
  if (f[n, 2] < depth) f <- rbind(f, c(f[n, 1] + slope * (depth - f[n, 2]), depth)) else {
    k <- which(f[, 2] >= depth)[1]
    if (k > 1L) {
      w <- (depth - f[k - 1L, 2]) / (f[k, 2] - f[k - 1L, 2])
      f <- rbind(f[seq_len(k - 1L), , drop = FALSE], f[k - 1L, ] + w * (f[k, ] - f[k - 1L, ]))
    } else f <- f[1, , drop = FALSE]
  }
  cbind(half + f[, 1], f[, 2])
}

# Outline of the section: distance from the axis (downstream negative) and depth.
.section_line <- function(design, depth) {
  a <- .face_line(design, FALSE, depth)
  b <- .face_line(design, TRUE, depth)
  rbind(cbind(-a[nrow(a):1, 1], a[nrow(a):1, 2]), b)
}

# Area of the section on level ground, for one or more heights.
.section_area <- function(design, h) {
  if (is.null(design$face_up) && is.null(design$face_down))
    return(h * (design$crest_width_m + h * (design$slope_up + design$slope_down) / 2))
  top <- max(h, 1e-9)
  y <- (seq_len(400) - 0.5) / 400 * top
  wide <- vapply(y, function(v) {
    a <- .face_line(design, FALSE, v)
    b <- .face_line(design, TRUE, v)
    a[nrow(a), 1] + b[nrow(b), 1]
  }, numeric(1))
  stats::approx(c(0, seq_len(400) / 400 * top), c(0, cumsum(wide) * top / 400), h, rule = 2)$y
}

.face_words <- function(design, up) {
  f <- .faces(design, up)
  slope <- if (up) design$slope_up else design$slope_down
  if (is.null(f)) return(if (slope == 0) "vertical" else paste0(slope, ":1"))
  d <- diff(f)
  flat <- sum(d[, 1] > 0 & d[, 2] <= 0.05 * d[, 1])
  mean <- f[nrow(f), 1] / max(f[nrow(f), 2], 1e-9)
  paste0("shaped (", nrow(f), " points, ", if (flat) paste0(flat, if (flat == 1) " bench, " else " benches, "),
         "mean ", format(round(mean, 2)), ":1)")
}

# ---- A dam given as a surface -------------------------------------------------------------------

# Top of the dam on the grid of the model, in metres. Never below the ground.
.dam_top <- function(r, z, surface, unit) {
  if (is.character(surface)) surface <- terra::rast(surface)
  if (isTRUE(terra::compareGeom(surface, r, stopOnError = FALSE, messages = FALSE)))
    top <- terra::values(surface, mat = FALSE) else {
    if (!nzchar(terra::crs(surface))) terra::crs(surface) <- terra::crs(r)
    fine <- terra::same.crs(surface, r) && max(terra::res(surface)) < min(terra::res(r)) / 1.5
    top <- terra::values(if (fine) terra::resample(surface, r, method = "average") else
      terra::project(surface, r, method = "bilinear"), mat = FALSE)
  }
  top <- top * .z_factor(unit)
  ifelse(is.finite(top) & is.finite(z), pmax(top, z), z)
}

# The same quantities as .fill_volume(), and the cells the dam covers.
.surface_volume <- function(model, z, design, level, up) {
  r <- model$dem
  top <- .dam_top(r, z, design$surface, model$z_unit)
  body <- top - z
  on <- which(body > 0.01)
  if (!length(on)) stop("`surface` does not rise above the ground anywhere.", call. = FALSE)
  scale <- terra::linearUnits(r)
  a <- .cell_area(r)
  len <- .line_length(model$dam)
  s <- seq(0, len, length.out = max(50, ceiling(4 * len / min(terra::res(r)))))
  p <- .along(model$dam, s)$xy
  g <- .bilinear(r, z, p)
  h <- .bilinear(r, top, p)
  if (!any(h - g > 0.01, na.rm = TRUE))
    stop("`surface` does not rise above the ground along the dam axis.", call. = FALSE)
  crest <- min(h, na.rm = TRUE)
  step <- (s[2] - s[1]) * scale
  high <- pmax(0, h - g)
  wet <- on[.beside(model$dam, terra::xyFromCell(r, on))$side == up]
  out <- do.call(rbind, lapply(level, function(q) data.frame(
    crest_m = crest, height_m = max(high, na.rm = TRUE), crest_length_m = sum(high > 0.01, na.rm = TRUE) * step,
    face_m2 = sum(high, na.rm = TRUE) * step, fill_m3 = sum(body[on]) * a, footprint_m2 = length(on) * a,
    displaced_m3 = sum(pmax(0, pmin(top[wet], q) - z[wet])) * a, closed = !anyNA(h) && crest >= q - 1e-6)))
  attr(out, "cells") <- on
  out
}

# ---- Sections read from terrain ------------------------------------------------------------------

# Points that keep a line within `tol` of the original (Douglas and Peucker).
.simplify <- function(p, tol) {
  keep <- c(1L, nrow(p))
  todo <- list(keep)
  while (length(todo)) {
    e <- todo[[1]]
    todo <- todo[-1]
    if (e[2] - e[1] < 2) next
    i <- (e[1] + 1):(e[2] - 1)
    w <- (p[i, 1] - p[e[1], 1]) / max(p[e[2], 1] - p[e[1], 1], 1e-9)
    off <- abs(p[i, 2] - p[e[1], 2] - w * (p[e[2], 2] - p[e[1], 2]))
    if (max(off) <= tol) next
    k <- i[which.max(off)]
    keep <- c(keep, k)
    todo <- c(todo, list(c(e[1], k), c(k, e[2])))
  }
  p[sort(unique(keep)), , drop = FALSE]
}

# Usual section of a dam from its top and the ground beneath it, both in metres.
.read_section <- function(r, top, ground, dam, up, tol = NULL) {
  cell <- min(terra::res(r))
  scale <- terra::linearUnits(r)
  len <- .line_length(dam)
  at <- seq(0, len, length.out = max(20L, min(400L, ceiling(len / cell))))
  h <- .cross_profiles(r, top, dam, at, 0)[[1]][, 1]
  g <- .cross_profiles(r, ground, dam, at, 0)[[1]][, 1]
  high <- h - g
  if (all(!is.finite(high)) || max(high, na.rm = TRUE) < 0.3)
    stop("No dam was found along this line.", call. = FALSE)
  use <- which(is.finite(high) & high >= 0.6 * stats::quantile(high, 0.9, na.rm = TRUE))
  height <- stats::median(high[use])
  crest <- stats::median(h[use])
  if (is.null(tol)) tol <- max(0.1, 0.01 * height)
  reach <- 8 * height / scale + 10 * cell
  repeat {
    d <- seq(0, reach, by = cell / 2)
    a <- .cross_profiles(r, top, dam, at[use], d)
    b <- .cross_profiles(r, ground, dam, at[use], d)
    still <- vapply(1:2, function(k) any(a[[k]][, length(d)] - b[[k]][, length(d)] > 0.2, na.rm = TRUE), NA)
    if (!any(still) || reach > 40 * height / scale) break
    reach <- 1.6 * reach
  }
  side <- lapply(1:2, function(k) {
    dam_here <- a[[k]] - b[[k]] > 0.2
    dam_here[is.na(dam_here)] <- FALSE
    # Follow each profile outward until it first meets the ground.
    dam_here <- t(apply(dam_here, 1, function(v) cumprod(v) > 0))
    v <- a[[k]]
    v[!dam_here] <- NA
    n <- colSums(dam_here)
    last <- max(which(n >= max(3, 0.25 * nrow(v))), 2L)
    y <- crest - apply(v[, seq_len(last), drop = FALSE], 2, stats::median, na.rm = TRUE)
    y <- cummax(pmax(0, y - y[1]))
    .simplify(cbind(d[seq_len(last)] * scale, y), tol)
  })
  if (up < 0) side <- side[2:1]
  names(side) <- c("up", "down")
  # The crest reaches as far as the top is nearly level, and lies at its mean height.
  edge <- vapply(side, function(p) {
    k <- which(p[, 2] > 0.1 * p[, 1])[1]
    if (is.na(k) || k < 2L) 1L else k - 1L
  }, integer(1))
  half <- min(side$up[edge[1], 1], side$down[edge[2], 1])
  camber <- if (half > 0) mean(vapply(side, function(p)
    mean(stats::approx(p[, 1], p[, 2], seq(0, half, length.out = 50))$y), numeric(1))) else 0
  crest <- crest - camber
  face <- lapply(side, function(p) {
    start <- stats::approx(p[, 1], p[, 2], half)$y
    p <- rbind(c(half, start), p[p[, 1] > half, , drop = FALSE])
    p <- cbind(p[, 1] - half, pmax(0, p[, 2] - camber))
    if (p[1, 2] < tol) p[1, 2] <- 0
    p
  })
  # Below the last point, carry on with the lowest true slope, not with a bench.
  below <- function(p) {
    q <- diff(p)
    k <- which(q[, 2] >= 0.1 * max(p[, 2]) & q[, 1] < 10 * q[, 2])
    if (length(k)) q[max(k), 1] / q[max(k), 2] else p[nrow(p), 1] / max(p[nrow(p), 2], 1e-9)
  }
  list(crest_m = crest, crest_width_m = 2 * half, face_up = face$up, face_down = face$down,
       slope_up = below(face$up), slope_down = below(face$down))
}

# A dam given as a surface, with a section and a crest for text and drawings.
.settle <- function(design, model) {
  if (is.null(design$surface)) return(design)
  z <- terra::values(model$dem, mat = FALSE) * .z_factor(model$z_unit)
  up <- .beside(model$dam, matrix(model$upstream, 1))$side
  top <- .dam_top(model$dem, z, design$surface, model$z_unit)
  s <- .read_section(model$dem, top, z, model$dam, up)
  design[names(s)] <- s
  h <- .bilinear(model$dem, top, .along(model$dam, seq(0, .line_length(model$dam), length.out = 400))$xy)
  design$crest_m <- min(h, na.rm = TRUE)
  design
}

#' Read the cross-section of an existing dam
#'
#' Measures the usual cross-section of a dam that is part of the elevation data, with its
#' crest, benches and changes of slope, and returns it as a [dam_design()]. The section can
#' then be placed on any axis, or on the ground that [undam()] rebuilds, to see how well it
#' represents the real dam.
#'
#' @inheritParams undam
#' @param upstream One point on the upstream side of the dam.
#' @param ground Terrain without the dam, on the grid of `dem`. The default is
#'   `undam(dem, dam)`.
#' @param tolerance_m Largest difference allowed between the measured section and the points
#'   that describe it, in metres. The default is 1% of the height and at least 0.1 m.
#' @details
#' The section is the median of many profiles across the dam, taken where it stands at least
#' 60% of its full height above the ground. It therefore leaves out features that occur in
#' one place only, such as outlet works or an access ramp. Below the lowest measured point,
#' each face carries on with its lowest slope.
#' @return A `dam_design` with `face_up`, `face_down` and a fixed crest.
#' @examples
#' v <- example_valley()
#' away <- terra::init(v$dem, "x") - v$dam[1, 1]
#' lidar <- max(v$dem, 114 - terra::clamp(abs(away) - 3, lower = 0) / 2.5)
#' d <- read_dam(lidar, v$dam, v$upstream)
#' d
#'
#' m <- dam_model(undam(lidar, v$dam), v$dam, v$upstream)
#' embankment(m, 112, d)
#' @export
read_dam <- function(dem, dam, upstream, ground = NULL, z_unit = "m", tolerance_m = NULL) {
  r <- .read_dem(dem, Inf)
  line <- .as_line(dam, r)
  f <- .z_factor(z_unit)
  if (!is.null(tolerance_m)) .check_number(tolerance_m, "tolerance_m")
  if (is.null(ground)) ground <- undam(r, line, z_unit = z_unit)
  ground <- .read_dem(ground, Inf)
  if (!isTRUE(terra::compareGeom(ground, r, stopOnError = FALSE, messages = FALSE)))
    stop("`ground` must have the grid of `dem`.", call. = FALSE)
  p <- .along(line, seq(0, .line_length(line), length.out = 200))$xy
  high <- max(1, terra::extract(r, p)[, 1] - terra::extract(ground, p)[, 1], na.rm = TRUE) * f
  box <- terra::ext(c(range(line[, 1]), range(line[, 2]))) + 45 * high / terra::linearUnits(r) + 10 * max(terra::res(r))
  a <- terra::crop(r, box, snap = "out")
  b <- terra::crop(ground, box, snap = "out")
  up <- .beside(line, matrix(.as_point(upstream, r), 1))$side
  s <- .read_section(a, terra::values(a, mat = FALSE) * f, terra::values(b, mat = FALSE) * f, line, up, tolerance_m)
  dam_design(crest_width_m = s$crest_width_m, slope_up = s$slope_up, slope_down = s$slope_down,
             face_up = s$face_up, face_down = s$face_down, crest_m = s$crest_m)
}
