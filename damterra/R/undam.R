# Takes a dam that is part of the elevation data out of the terrain.

.undam_methods <- c("slope", "valley", "surface", "survey")

# Ground on both sides of the axis, one row per station and one column per distance.
.cross_profiles <- function(r, z, dam, at, d) {
  p <- .along(dam, at)
  lapply(c(1, -1), function(s) {
    n <- s * cbind(-p$dir[, 2], p$dir[, 1])
    matrix(.bilinear(r, z, cbind(rep(p$xy[, 1], length(d)) + rep(d, each = length(at)) * n[, 1],
                                 rep(p$xy[, 2], length(d)) + rep(d, each = length(at)) * n[, 2])), length(at))
  })
}

# A bench low on the face can look like the toe. Where the ground falls again just beyond
# it, the toe is moved to the foot of that lower part. The foot must lie at the usual level
# and distance, and the lower part must be small beside the dam, so that the bank of a
# stream or a hillside next to the dam is not taken for its face.
.past_bench <- function(h, d, knee, high) {
  out <- rep(NA_integer_, nrow(h))
  step <- max(0.3, 0.04 * stats::median(h[cbind(high, 1L)] - h[cbind(high, knee[high])], na.rm = TRUE))
  width <- max(2L, round(0.05 * stats::median(knee[high], na.rm = TRUE)))
  for (k in high[!is.na(knee[high])]) {
    i <- knee[k]:min(length(d) - width, round(1.8 * knee[k]))
    if (length(i) < 3L || i[1] > i[length(i)]) next
    fall <- (h[k, i] - h[k, i + width]) / (d[1 + width] - d[1])
    if (anyNA(fall)) next
    start <- which(fall > 0.1)
    start <- start[start <= 0.35 * knee[k]]
    # The first level ground beyond each start; the first that lies clearly lower counts.
    foot <- vapply(start, function(q) q - 1L + which(fall[q:length(fall)] < 0.05)[1], numeric(1))
    foot <- foot[!is.na(foot)]
    more <- h[k, knee[k]] - h[k, i[foot]]
    foot <- foot[more > step & more < 5 * step]
    if (length(foot)) out[k] <- i[foot[1]]
  }
  if (all(is.na(out))) return(out)
  # Compare with the toes of all high stations, moved or not.
  all <- ifelse(is.na(out), knee, out)[high]
  level <- h[cbind(high, all)]
  far <- d[all] > 1.35 * stats::median(d[all], na.rm = TRUE)
  low <- level < stats::median(level, na.rm = TRUE) - step
  out[high[(far | low) %in% TRUE]] <- NA
  out
}

# Distance from the axis to the toe at every station, left side first. Where the dam is
# high, the toe is the point furthest below a straight line from the crest to the end of
# the search. Those stations give the usual face of the dam. Towards its ends, the dam
# stops where the ground leaves that face, so that hillsides are not taken for dam.
.find_toes <- function(r, z, dam, at, search = NULL) {
  cell <- max(terra::res(r))
  scale <- terra::linearUnits(r)
  crest <- stats::median(.cross_profiles(r, z, dam, at, 0)[[1]], na.rm = TRUE)
  if (!is.finite(crest)) stop("The dam lies in a gap in `dem`.", call. = FALSE)
  if (is.null(search)) {
    search <- 10 * cell
    for (i in 1:6) {
      low <- min(unlist(.cross_profiles(r, z, dam, at, seq(0, search, by = cell))), na.rm = TRUE)
      search <- max(10 * cell, 6 * (crest - low) / scale)
    }
  }
  d <- seq(0, search, by = cell / 2)
  toes <- vapply(.cross_profiles(r, z, dam, at, d), function(h) {
    knee <- apply(h, 1, function(v) {
      n <- if (anyNA(v)) which(is.na(v))[1] - 1L else length(v)
      if (n < 5L) return(NA_integer_)
      drop <- v[1] + (v[n] - v[1]) * d[seq_len(n)] / d[n] - v[seq_len(n)]
      if (max(drop) < 0.3) 1L else which.max(drop)
    })
    if (all(is.na(knee))) return(rep(NA_real_, length(at)))
    below <- h[cbind(seq_along(at), 1L)] - h[cbind(seq_along(at), knee)]
    below[is.na(below)] <- 0
    if (max(below) < 0.3) return(rep(0, length(at)))
    high <- which(below >= 0.75 * stats::quantile(below, 0.9))
    moved <- .past_bench(h, d, knee, high)
    body <- h[high, , drop = FALSE]
    body[col(body) > knee[high]] <- NA
    end <- max(2L, as.integer(stats::quantile(knee[high], 0.9, type = 1, na.rm = TRUE)))
    face <- apply(body, 2, stats::median, na.rm = TRUE)
    height <- face[1] - face[end]
    slack <- max(0.3, 0.04 * height)
    more <- cell + slack * d[end] / max(height, 1e-6)
    vapply(seq_along(at), function(k) {
      if (is.na(knee[k])) return(NA_real_)
      last <- min(knee[k], length(d))
      off <- abs(h[k, seq_len(last)] - face[seq_len(last)]) > slack & seq_len(last) <= end
      # A lower part counts only where the ground follows the face down to the bench.
      if (!any(off, na.rm = TRUE) && !is.na(moved[k])) return(d[moved[k]] + more)
      reach <- if (any(off, na.rm = TRUE)) d[which(off)[1]] - cell / 2 else d[last]
      if (reach <= 0) 0 else reach + more
    }, numeric(1))
  }, numeric(length(at)))
  toes <- matrix(toes, ncol = 2)
  if (all(is.na(toes))) stop("`dem` ends too close to the dam.", call. = FALSE)
  width <- 2 * (max(3, round(length(at) * 0.04)) %/% 2) + 1
  apply(toes, 2, function(v) {
    v[is.na(v)] <- stats::median(v, na.rm = TRUE)
    if (length(v) <= 2 * width) return(v)
    v <- as.numeric(stats::runmed(v, width))
    pad <- c(rep(v[1], width), v, rep(v[length(v)], width))
    as.numeric(stats::filter(pad, rep(1 / width, width)))[width + seq_along(v)]
  })
}

# Smooth surface through the cells that are known (Laplace equation, solved by
# successive over-relaxation on the two colours of a chessboard).
.membrane <- function(z, nc, free, dx, dy, tol = 1e-4, max_steps = 20000) {
  if (!length(free)) return(z)
  rc <- .cell_rc(free, nc)
  z[free] <- mean(z[-free], na.rm = TRUE)
  wx <- 1 / dx^2
  wy <- 1 / dy^2
  span <- max(3, min(diff(range(rc[, 1])), diff(range(rc[, 2]))) + 2)
  relax <- 2 / (1 + sin(pi / span))
  halves <- split(free, rowSums(rc) %% 2)
  near <- lapply(halves, function(k) cbind(k - 1L, k + 1L, k - nc, k + nc))
  weight <- lapply(near, function(i) {
    w <- matrix(rep(c(wx, wx, wy, wy), each = nrow(i)), nrow(i))
    w[!is.finite(z[i])] <- 0
    w / rowSums(w)
  })
  z[!is.finite(z)] <- 0
  for (step in seq_len(max_steps)) {
    change <- 0
    for (h in seq_along(halves)) {
      k <- halves[[h]]
      new <- rowSums(weight[[h]] * matrix(z[near[[h]]], length(k)))
      move <- relax * (new - z[k])
      z[k] <- z[k] + move
      change <- max(change, abs(move))
    }
    if (change < tol) break
  }
  z
}

# Thin-plate spline through ground around the area, which carries the slopes of the
# hillsides inward. A membrane then closes what is left at the edge.
.spline_surface <- function(z, nc, free, dx, dy, most = 500) {
  mask <- logical(length(z))
  mask[free] <- TRUE
  rc <- .cell_rc(free, nc)
  nr <- length(z) %/% nc
  reach <- max(3L, round(0.15 * min(diff(range(rc[, 1])), diff(range(rc[, 2])))))
  grown <- mask
  for (i in seq_len(reach)) {
    k <- which(grown)
    col <- (k - 1) %% nc + 1
    k <- c(k[col > 1] - 1L, k[col < nc] + 1L, k[k > nc] - nc, k[k <= nc * (nr - 1)] + nc)
    grown[k] <- TRUE
  }
  ring <- which(grown & !mask & is.finite(z))
  if (length(ring) < 10L) stop("`dem` ends too close to the dam.", call. = FALSE)
  if (length(ring) > most) ring <- ring[round(seq(1, length(ring), length.out = most))]
  p <- cbind(((ring - 1) %% nc + 1) * dx, ((ring - 1) %/% nc + 1) * dy)
  centre <- colMeans(p)
  size <- max(apply(p, 2, function(v) diff(range(v))))
  p <- sweep(p, 2, centre) / size
  bend <- function(a, b) {
    q <- outer(a[, 1], b[, 1], "-")^2 + outer(a[, 2], b[, 2], "-")^2
    ifelse(q > 0, q * log(pmax(q, 1e-300)) / 2, 0)
  }
  n <- nrow(p)
  side <- cbind(1, p)
  m <- rbind(cbind(bend(p, p) + diag(1e-5, n), side), cbind(t(side), matrix(0, 3, 3)))
  w <- solve(m, c(z[ring], 0, 0, 0))
  at <- function(cells) {
    g <- sweep(cbind(((cells - 1) %% nc + 1) * dx, ((cells - 1) %/% nc + 1) * dy), 2, centre) / size
    out <- numeric(nrow(g))
    for (i in split(seq_len(nrow(g)), (seq_len(nrow(g)) - 1) %/% 4000))
      out[i] <- bend(g[i, , drop = FALSE], p) %*% w[seq_len(n)] + cbind(1, g[i, , drop = FALSE]) %*% w[n + 1:3]
    out
  }
  near <- unique(c(free - 1L, free + 1L, free - nc, free + nc))
  near <- near[!mask[near] & is.finite(z[near])]
  left <- rep(NA_real_, length(z))
  left[near] <- z[near] - at(near)
  at(free) + .membrane(left, nc, free, dx, dy)[free]
}

.survey_values <- function(survey, field, w) {
  if (is.character(survey) && length(survey) == 1L) {
    if (!file.exists(survey)) stop("File not found: ", survey, call. = FALSE)
    survey <- tryCatch(suppressWarnings(terra::rast(survey)), error = function(e) terra::vect(survey))
  }
  if (inherits(survey, c("sf", "sfc"))) survey <- terra::vect(survey)
  if (inherits(survey, "SpatRaster")) {
    if (terra::nlyr(survey) != 1L) stop("`survey` must have one layer.", call. = FALSE)
    return(list(z = terra::values(terra::project(survey, w, method = "bilinear"), mat = FALSE), full = TRUE))
  }
  if (!inherits(survey, "SpatVector") || !terra::geomtype(survey) %in% c("lines", "points"))
    stop("`survey` must be a raster, or a layer of lines or points with elevations.", call. = FALSE)
  if (is.null(field)) {
    number <- names(survey)[vapply(terra::as.data.frame(survey), is.numeric, logical(1))]
    if (length(number) != 1L) stop("Give the elevation column of `survey` as `field`.", call. = FALSE)
    field <- number
  }
  if (!field %in% names(survey)) stop("`survey` has no column \"", field, "\".", call. = FALSE)
  if (nzchar(terra::crs(survey)) && !terra::same.crs(survey, w)) survey <- terra::project(survey, terra::crs(w))
  if (!nzchar(terra::crs(survey))) terra::crs(survey) <- terra::crs(w)
  list(z = terra::values(terra::rasterize(survey, w, field = field, fun = "mean", touches = TRUE), mat = FALSE), full = FALSE)
}

#' Remove an existing dam from an elevation model
#'
#' Lidar and other recent terrain data show existing dams as part of the ground, so no
#' reservoir can form at their axis. `undam()` takes the dam out and rebuilds the ground
#' beneath it, which allows an existing dam to be analysed like a proposed one.
#' `compare_undam()` does this with several methods and sets the results side by side.
#'
#' @inheritParams dam_model
#' @param dem Elevation model that contains the dam, as a [terra::SpatRaster] or a file.
#' @param dam Line along the crest of the existing dam, from one end to the other. A
#'   two-column matrix of points or a line layer.
#' @param method How to rebuild the ground:
#'   * `"slope"` joins the ground at both toes with a straight slope across the dam.
#'   * `"valley"` does the same, but follows the valley: the lowest points at the two toes
#'     are joined, so that a stream crossing the dam at an angle keeps its course.
#'   * `"surface"` carries the slopes of the ground on all sides of the dam inward (a
#'     thin-plate spline), including the hillsides at its ends. It suits small dams in
#'     rounded terrain. Across a wide dam or a flat or sharp valley floor it stays too high.
#'   * `"survey"` uses `survey`, such as an older elevation model or the contours of a map
#'     made before the dam was built.
#' @param width_m Distance from the crest line to the edge of the area to rebuild, in
#'   metres. One number, or two for the left and right side looking along `dam`. By
#'   default the toes are found on the terrain at regular steps along the crest.
#' @param footprint Polygon of the area to rebuild, instead of `width_m`.
#' @param survey For `method = "survey"`: a raster, or lines or points with elevations, in
#'   the elevation unit of `dem`.
#' @param field Column of `survey` that holds the elevations. Not needed if it has only one
#'   numeric column.
#' @param offset Added to the elevations of `survey`, in the unit of `dem`, for example to
#'   change the datum. `"fit"` uses the median difference on the ground around the dam.
#' @param stream Course of the stream before the dam was built, drawn from its upstream to
#'   its downstream end. A two-column matrix of points or a line layer. Its channel is cut
#'   into the rebuilt ground, with every method.
#' @param stream_width_m Width of the bed of that channel, in metres.
#' @param stream_bed Elevation of the bed in the unit of `dem`: one number, or two for the
#'   first and last point of `stream`. By default it is read from `dem` at these two points,
#'   which must then lie outside the dam, in the present stream.
#' @param bank_slope Slope of the banks, horizontal to vertical.
#' @param lower_only Keep the present ground wherever the rebuilt ground would be higher.
#' @param details Return a list with more information instead of the terrain alone.
#' @details
#' Start with `"slope"`, or with `"valley"` if a stream crosses the dam at an angle. In a
#' straight test valley with a dam 20 m high, both return the original ground to within
#' 0.05 m (root mean square), and `"surface"` to within 1.5 m.
#'
#' The rebuilt ground is an estimate. It cannot show a terrace or excavation that is hidden
#' by the dam, and it inherits any grading at the toes. A hidden stream channel can be added
#' with `stream`, for example from a map made before the dam was built. The channel is cut
#' within the footprint only. Lidar data show the water surface of a stream and not its bed,
#' so that a level read from `dem` is slightly high. Look at the footprint
#' first and set `width_m` or `footprint` where the toes are not found well, as happens with
#' wide berms, spillway cuts or buildings against the dam. `compare_undam()` shows how much
#' depends on the choice of method.
#'
#' Terrain data show the water surface of a full reservoir and not its bed. In that case
#' the ground upstream of the dam is unknown as well, and only a survey from before the dam
#' was filled, or of the bed, gives a usable result.
#'
#' Contours and points are honoured where they are given, and a smooth surface fills the
#' space between them and the surrounding ground. Old maps can be tens of metres out of
#' place, which appears as steps at the edge of the footprint.
#' @return `undam()` returns the terrain without the dam as a [terra::SpatRaster] in the
#'   elevation unit of `dem`. With `details = TRUE` it returns a list with
#'   * `ground`, the terrain without the dam,
#'   * `footprint`, the rebuilt area as a polygon,
#'   * `summary`, a data frame with the volume removed, the area rebuilt, the deepest cut
#'     and the lowest rebuilt ground under the crest,
#'   * `section`, the ground along the crest line before and after.
#'
#'   `compare_undam()` returns a list with `summary` (one row per method), `ground` (one
#'   layer per method), `section` and `footprint`. It has a [plot()] method that draws the
#'   ground under the crest for every method.
#' @examples
#' # Build a dam into the terrain, then take it out again
#' v <- example_valley()
#' away <- abs(terra::init(v$dem, "x") - v$dam[1, 1])
#' lidar <- max(v$dem, 114 - terra::clamp(away - 3, lower = 0) / 2.5)
#'
#' ground <- undam(lidar, v$dam)
#' dam_model(ground, v$dam, v$upstream)
#'
#' x <- compare_undam(lidar, v$dam)
#' x$summary
#' plot(x)
#' @seealso [suggest_culverts()] for road embankments that only need an opening.
#' @export
undam <- function(dem, dam, method = c("slope", "valley", "surface", "survey"), width_m = NULL,
                  footprint = NULL, survey = NULL, field = NULL, offset = 0, z_unit = "m",
                  lower_only = TRUE, details = FALSE,
                  stream = NULL, stream_width_m = 10, stream_bed = NULL, bank_slope = 2) {
  method <- match.arg(method)
  r <- .read_dem(dem, Inf)
  area <- .undam_area(r, dam, width_m, footprint, z_unit)
  out <- .undam_fill(area, method, survey, field, offset, lower_only)
  out <- .cut_stream(r, area, out, stream, stream_width_m, stream_bed, bank_slope)
  ground <- .undam_write(r, area, out)
  if (!details) return(ground)
  list(ground = ground, footprint = area$polygon, summary = .undam_summary(area, out, method),
       section = .undam_section(area, stats::setNames(list(out), "after")))
}

# Everything the methods share: the terrain around the dam, the area to rebuild and the
# place of each of its cells relative to the crest line. Elevations are in metres.
.undam_area <- function(r, dam, width_m, footprint, z_unit) {
  dam <- .as_line(dam, r)
  f <- .z_factor(z_unit)
  scale <- terra::linearUnits(r)
  cell <- max(terra::res(r))
  if (!is.null(width_m)) {
    if (!is.null(footprint)) stop("Give `width_m` or `footprint`, not both.", call. = FALSE)
    .check_number(width_m, "width_m", scalar = FALSE)
    if (length(width_m) > 2L) stop("`width_m` must be one or two numbers.", call. = FALSE)
  }
  box <- terra::ext(c(range(dam[, 1]), range(dam[, 2])))
  inside <- as.vector(terra::ext(r))
  if (box[1] < inside[1] || box[2] > inside[2] || box[3] < inside[3] || box[4] > inside[4])
    stop("The dam lies outside `dem`.", call. = FALSE)
  if (!is.null(footprint)) {
    if (inherits(footprint, c("sf", "sfc"))) footprint <- terra::vect(footprint)
    if (!inherits(footprint, "SpatVector") || terra::geomtype(footprint) != "polygons")
      stop("`footprint` must be a polygon layer.", call. = FALSE)
    if (nzchar(terra::crs(footprint)) && !terra::same.crs(footprint, r))
      footprint <- terra::project(footprint, terra::crs(r))
    e <- terra::ext(footprint)
    box <- terra::ext(min(box[1], e[1]), max(box[2], e[2]), min(box[3], e[3]), max(box[4], e[4]))
    margin <- 6 * cell
  } else if (!is.null(width_m)) {
    margin <- max(width_m) / scale + 6 * cell
  } else {
    near <- terra::crop(r, box + 10 * cell)
    margin <- 10 * diff(range(terra::values(near, mat = FALSE), na.rm = TRUE)) * f / scale + 20 * cell
  }
  w <- terra::crop(r, box + margin, snap = "out")
  if (terra::ncell(w) > 2e7)
    stop("The area around the dam has too many cells. Give `width_m`, or use a coarser grid.", call. = FALSE)
  z <- terra::values(w, mat = FALSE) * f
  len <- .line_length(dam)
  at <- seq(0, len, length.out = max(3L, ceiling(len / cell) + 1L))
  xy <- terra::xyFromCell(w, seq_len(terra::ncell(w)))
  if (!is.null(footprint)) {
    mask <- terra::values(terra::rasterize(footprint, w, field = 1), mat = FALSE)
    d <- seq(0, sqrt(sum(diff(matrix(as.vector(terra::ext(w)), 2))^2)), by = cell / 2)
    toes <- vapply(.cross_profiles(w, ifelse(is.na(mask), 0, 1), dam, at, d), function(h)
      apply(h, 1, function(v) if (any(v >= 0.5, na.rm = TRUE)) d[max(which(v >= 0.5))] + cell / 2 else 0),
      numeric(length(at)))
    inner <- which(!is.na(mask))
  } else {
    toes <- if (is.null(width_m)) .find_toes(w, z, dam, at) else
      matrix(rep(rep_len(width_m, 2) / scale, each = length(at)), ncol = 2)
    b <- .beside(dam, xy)
    edge <- ifelse(b$side >= 0, stats::approx(at, toes[, 1], b$at, rule = 2)$y,
                   stats::approx(at, toes[, 2], b$at, rule = 2)$y)
    inner <- which(b$distance < edge & !b$past)
  }
  inner <- inner[is.finite(z[inner])]
  if (!length(inner))
    stop("No dam was found along this line. Check the line, or give `width_m`.", call. = FALSE)
  rc <- .cell_rc(inner, ncol(w))
  if (any(rc[, 1] %in% c(1, ncol(w)) | rc[, 2] %in% c(1, nrow(w))))
    stop("`dem` ends within the dam. Include terrain on every side.", call. = FALSE)
  shape <- terra::rast(w)
  one <- rep(NA_real_, terra::ncell(w))
  one[inner] <- 1
  terra::values(shape) <- one
  polygon <- terra::as.polygons(shape)
  polygon <- polygon[, 0]
  polygon$area_m2 <- length(inner) * .cell_area(w)
  list(w = w, z = z, dam = dam, at = at, toes = matrix(toes, ncol = 2), inner = inner, xy = xy[inner, , drop = FALSE],
       factor = f, scale = scale, len = len, polygon = polygon)
}

# Rebuilt elevations of the cells in `area$inner`, in metres.
.undam_fill <- function(area, method, survey = NULL, field = NULL, offset = 0, lower_only = TRUE) {
  w <- area$w
  z <- area$z
  k <- area$inner
  if (method != "survey" && !is.null(survey))
    stop("`survey` is used with method = \"survey\" only.", call. = FALSE)
  new <- switch(method,
    slope = , valley = {
      b <- .beside(area$dam, area$xy)
      foot <- .along(area$dam, b$at)
      normal <- cbind(-foot$dir[, 2], foot$dir[, 1])
      # Beside a bend, look away from the bend itself.
      out <- (area$xy - foot$xy) * ifelse(b$side >= 0, 1, -1) / pmax(b$distance, 1e-9)
      skew <- !b$past & b$distance > 1e-6 & abs(rowSums(out * normal)) < 1 - 1e-6
      normal[skew, ] <- out[skew, , drop = FALSE]
      toe <- function(s, side) stats::approx(area$at, area$toes[, side], s, rule = 2)$y
      left <- toe(b$at, 1)
      right <- toe(b$at, 2)
      away <- b$distance * ifelse(b$side >= 0, 1, -1)
      away[b$past] <- rowSums((area$xy - foot$xy) * normal)[b$past]
      t <- (left - away) / pmax(left + right, 1e-9)
      t <- pmin(1, pmax(0, t))
      if (method == "slope") {
        a <- .bilinear(w, z, foot$xy + left * normal)
        c <- .bilinear(w, z, foot$xy - right * normal)
      } else {
        p <- .along(area$dam, area$at)
        n <- cbind(-p$dir[, 2], p$dir[, 1])
        side_a <- .bilinear(w, z, p$xy + area$toes[, 1] * n)
        side_c <- .bilinear(w, z, p$xy - area$toes[, 2] * n)
        low_a <- area$at[which.min(side_a)]
        low_c <- area$at[which.min(side_c)]
        low <- (1 - t) * low_a + t * low_c
        first <- b$at <= low
        part <- ifelse(first, b$at / pmax(low, 1e-9), (area$len - b$at) / pmax(area$len - low, 1e-9))
        place <- function(q) ifelse(first, part * q, area$len - part * (area$len - q))
        a <- stats::approx(area$at, side_a, place(low_a), rule = 2)$y
        c <- stats::approx(area$at, side_c, place(low_c), rule = 2)$y
      }
      (1 - t) * a + t * c
    },
    surface = .spline_surface(z, ncol(w), k, terra::res(w)[1], terra::res(w)[2]),
    survey = {
      if (is.null(survey)) stop("method = \"survey\" needs `survey`.", call. = FALSE)
      s <- .survey_values(survey, field, w)
      s$z <- s$z * area$factor
      if (identical(offset, "fit")) {
        ring <- setdiff(which(is.finite(s$z) & is.finite(z)), k)
        if (length(ring) < 10L)
          stop("`survey` does not reach the ground around the dam. Give `offset` as a number.", call. = FALSE)
        move <- stats::median(z[ring] - s$z[ring])
      } else {
        if (!is.numeric(offset) || length(offset) != 1L || !is.finite(offset))
          stop("`offset` must be one number or \"fit\".", call. = FALSE)
        move <- offset * area$factor
      }
      known <- s$z[k] + move
      if (!any(is.finite(known))) stop("`survey` has no elevations under the dam.", call. = FALSE)
      if (all(is.finite(known))) known else {
        y <- z
        y[k] <- known
        .membrane(y, ncol(w), k[!is.finite(known)], terra::res(w)[1], terra::res(w)[2])[k]
      }
    })
  if (anyNA(new)) stop("`dem` ends too close to the dam, or has gaps at its toes.", call. = FALSE)
  if (lower_only) pmin(new, z[k]) else new
}

# Cuts the channel of a former stream into the rebuilt ground. Elevations in metres.
.cut_stream <- function(r, area, new, stream, width, bed, bank) {
  if (is.null(stream)) return(new)
  .check_number(width, "stream_width_m")
  .check_number(bank, "bank_slope", zero = TRUE)
  line <- .as_line(stream, area$w, "stream")
  if (is.null(bed)) {
    ends <- line[c(1, nrow(line)), , drop = FALSE]
    if (any(terra::cellFromXY(area$w, ends) %in% area$inner))
      stop("`stream` must begin and end outside the dam, or give `stream_bed`.", call. = FALSE)
    bed <- terra::extract(r, ends, method = "bilinear")[[1]] * area$factor
    if (anyNA(bed)) stop("`stream` begins or ends outside `dem`. Shorten it, or give `stream_bed`.", call. = FALSE)
  } else {
    if (!is.numeric(bed) || !length(bed) %in% 1:2 || any(!is.finite(bed)))
      stop("`stream_bed` must be one or two elevations.", call. = FALSE)
    bed <- rep_len(bed * area$factor, 2)
  }
  b <- .beside(line, area$xy)
  if (min(b$distance) > width / 2 / area$scale + max(terra::res(area$w)))
    stop("`stream` does not cross the dam.", call. = FALSE)
  level <- bed[1] + (bed[2] - bed[1]) * b$at / .line_length(line)
  beyond <- pmax(0, b$distance * area$scale - width / 2)
  pmin(new, if (bank > 0) level + beyond / bank else ifelse(beyond > 0, Inf, level))
}

.undam_write <- function(r, area, new) {
  out <- terra::rast(area$w)
  v <- rep(NA_real_, terra::ncell(out))
  v[area$inner] <- new / area$factor
  terra::values(out) <- v
  same <- isTRUE(all.equal(as.vector(terra::ext(out)), as.vector(terra::ext(r))))
  if (!same) out <- terra::extend(out, r)
  out <- terra::cover(out, r)
  names(out) <- names(r)
  out
}

.undam_section <- function(area, layers) {
  p <- .along(area$dam, area$at)$xy
  look <- function(new) {
    z <- area$z
    if (!is.null(new)) z[area$inner] <- new
    .bilinear(area$w, z, p)
  }
  data.frame(distance_m = area$at * area$scale, present_m = look(NULL),
             lapply(layers, look), check.names = FALSE)
}

.undam_summary <- function(area, new, method) {
  cut <- area$z[area$inner] - new
  s <- .undam_section(area, list(new = new))
  data.frame(method = method, removed_m3 = sum(cut) * .cell_area(area$w),
             area_m2 = length(new) * .cell_area(area$w), deepest_cut_m = max(cut),
             lowest_ground_m = min(s$new, na.rm = TRUE))
}

#' @rdname undam
#' @param methods Methods to compare. The default is every method that needs no survey, and
#'   `"survey"` as well if `survey` is given.
#' @export
compare_undam <- function(dem, dam, methods = NULL, width_m = NULL, footprint = NULL, survey = NULL,
                          field = NULL, offset = 0, z_unit = "m", lower_only = TRUE,
                          stream = NULL, stream_width_m = 10, stream_bed = NULL, bank_slope = 2) {
  if (is.null(methods)) methods <- c("slope", "valley", "surface", if (!is.null(survey)) "survey")
  if (!is.character(methods) || !length(methods) || anyDuplicated(methods) || !all(methods %in% .undam_methods))
    stop("`methods` must be some of ", paste0("\"", .undam_methods, "\"", collapse = ", "), ".", call. = FALSE)
  r <- .read_dem(dem, Inf)
  area <- .undam_area(r, dam, width_m, footprint, z_unit)
  new <- lapply(stats::setNames(methods, methods), function(m)
    .cut_stream(r, area, .undam_fill(area, m, if (m == "survey") survey, field, offset, lower_only),
                stream, stream_width_m, stream_bed, bank_slope))
  ground <- terra::rast(lapply(new, function(v) .undam_write(r, area, v)))
  names(ground) <- methods
  structure(list(summary = do.call(rbind, lapply(methods, function(m) .undam_summary(area, new[[m]], m))),
                 ground = ground, section = .undam_section(area, new), footprint = area$polygon),
            class = "undam_comparison")
}

#' @export
print.undam_comparison <- function(x, ...) {
  s <- x$summary
  n <- function(v, d) formatC(v, format = "f", digits = d, big.mark = ",")
  cat("Existing dam removed with", nrow(s), if (nrow(s) == 1L) "method\n" else "methods\n")
  print(data.frame(method = s$method, `removed (m3)` = n(s$removed_m3, 0), `area (m2)` = n(s$area_m2, 0),
                   `deepest cut (m)` = n(s$deepest_cut_m, 1), `lowest ground (m)` = n(s$lowest_ground_m, 1),
                   check.names = FALSE), row.names = FALSE)
  invisible(x)
}

#' @rdname undam
#' @param x Result of `compare_undam()`.
#' @param units `"metric"` or `"us"`.
#' @param ... Not used.
#' @export
plot.undam_comparison <- function(x, units = c("metric", "us"), ...) {
  us <- match.arg(units) == "us"
  f <- if (us) 1 / 0.3048 else 1
  unit <- if (us) "ft" else "m"
  s <- x$section
  m <- x$summary$method
  look <- data.frame(row.names = .undam_methods, col = c("#D9480F", "#1F6F8B", "#7048A8", "#3B7D3A"), lty = c(1, 5, 2, 4))
  old <- .theme()
  on.exit(graphics::par(old))
  y <- range(s[-1], na.rm = TRUE) * f
  .frame(range(s$distance_m) * f, y + c(-0.05, 0.3) * diff(y), paste0("Distance along the crest (", unit, ")"),
         paste0("Elevation (", unit, ")"), "Ground under the dam")
  graphics::lines(s$distance_m * f, s$present_m * f, col = "grey55", lwd = 1.5)
  for (k in m) graphics::lines(s$distance_m * f, s[[k]] * f, col = look[k, "col"], lty = look[k, "lty"], lwd = 2)
  graphics::legend("top", c("present", m), col = c("grey55", look[m, "col"]), lty = c(1, look[m, "lty"]),
                   lwd = c(1.5, rep(2, length(m))), horiz = TRUE, bty = "n", cex = 0.85)
  invisible(x)
}
