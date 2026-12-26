#' Dam type and cross-section
#'
#' Describes the structure that is placed along a dam axis: an earthfill embankment, a
#' concrete or masonry wall, or a sheet pile wall. The result is passed as `design` to
#' [embankment()], [dam_footprint()], [compare_depths()], [compare_dams()],
#' [find_dam_sites()] and [dam_report()].
#'
#' @details
#' Dimensions that are left out take the defaults of the type:
#'
#' | | `"embankment"` | `"wall"` | `"sheet"` |
#' |:--|--:|--:|--:|
#' | Crest width or thickness | 3 m | 1.5 m | 0.01 m |
#' | Upstream slope | 3:1 | vertical | vertical |
#' | Downstream slope | 2.5:1 | 0.75:1 | vertical |
#' | Depth below ground | 0 m | 1 m | 3 m |
#'
#' These are starting values for screening, not design recommendations. Slopes depend on
#' the fill and foundation, wall sections on stability, sheet penetration on the soil, and
#' freeboard on waves, settlement and the spillway design flood.
#'
#' The crest normally follows the water level at a fixed `freeboard_m`. Give `crest_m` to
#' fix its elevation instead, for example for an existing or already designed dam. The
#' freeboard then varies with the water level.
#'
#' @param freeboard_m Height of the crest above the water level, in metres.
#' @param crest_width_m Width of the crest, or the thickness of a wall or sheet, in
#'   metres.
#' @param slope_up,slope_down Horizontal distance per unit of height on the
#'   upstream and downstream face. Use 0 for a vertical face.
#' @param type `"embankment"`, `"wall"` or `"sheet"`.
#' @param crest_m Optional fixed crest elevation, in metres.
#' @param face_up,face_down Shape of a face with benches, steps or several slopes, as a
#'   two-column matrix: distance out from the edge of the crest and depth below the crest,
#'   both in metres, from the top down. Points with the same depth make a bench and points
#'   with the same distance a vertical step. Below the last point the face carries on with
#'   `slope_up` or `slope_down`, which by default is its last slope.
#' @param surface The top of a dam as a raster, in the elevation unit of the model: terrain
#'   that contains the dam, such as the lidar data given to [undam()], or a design surface.
#'   The dam is whatever rises above the ground of the model, and its shape is fixed.
#' @param embedment_m Depth of the structure below the ground surface, in metres:
#'   stripping under an embankment, foundation depth of a wall, or penetration of a sheet.
#' @return A list of class `dam_design`.
#' @examples
#' dam_design()
#' dam_design(freeboard_m = 1.5, crest_width_m = 4, slope_up = 3, slope_down = 3)
#' dam_design(type = "wall", crest_width_m = 2)
#' dam_design(type = "sheet", embedment_m = 5)
#'
#' # A bench 4 m wide, 6 m below the crest, on the downstream face
#' dam_design(slope_down = 2, face_down = rbind(c(12, 6), c(16, 6)))
#'
#' # A stepped face: steps 1 m high and 0.8 m deep
#' steps <- cbind(rep(0:9, each = 2) * 0.8 + rep(c(0, 0.8), 10), rep(1:10, each = 2))
#' dam_design(type = "wall", face_down = steps)
#' @export
dam_design <- function(freeboard_m = 1, crest_width_m = NULL, slope_up = NULL, slope_down = NULL,
                       type = c("embankment", "wall", "sheet"), crest_m = NULL,
                       embedment_m = NULL, face_up = NULL, face_down = NULL, surface = NULL) {
  type <- match.arg(type)
  face_up <- .check_face(face_up, "face_up")
  face_down <- .check_face(face_down, "face_down")
  if (type == "sheet" && !(is.null(face_up) && is.null(face_down)))
    stop("A sheet has vertical faces. Use type \"wall\" for a shaped face.", call. = FALSE)
  if (!is.null(surface)) {
    if (is.character(surface) && length(surface) == 1L) surface <- terra::rast(surface)
    if (!inherits(surface, "SpatRaster") || terra::nlyr(surface) != 1L)
      stop("`surface` must be a raster with one layer.", call. = FALSE)
    if (type == "sheet" || !is.null(crest_m) || !(is.null(face_up) && is.null(face_down)))
      stop("`surface` already gives the crest and the faces. Leave out `crest_m`, `face_up` and `face_down`, ",
           "and use type \"embankment\" or \"wall\".", call. = FALSE)
  }
  usual <- list(embankment = c(3, 3, 2.5, 0), wall = c(1.5, 0, 0.75, 1), sheet = c(0.01, 0, 0, 3))[[type]]
  if (is.null(crest_width_m)) crest_width_m <- usual[1]
  if (is.null(slope_up)) slope_up <- if (is.null(face_up)) usual[2] else .last_slope(face_up, usual[2])
  if (is.null(slope_down)) slope_down <- if (is.null(face_down)) usual[3] else .last_slope(face_down, usual[3])
  if (is.null(embedment_m)) embedment_m <- usual[4]
  .check_number(freeboard_m, "freeboard_m", zero = TRUE)
  .check_number(crest_width_m, "crest_width_m", zero = TRUE)
  .check_number(slope_up, "slope_up", zero = TRUE)
  .check_number(slope_down, "slope_down", zero = TRUE)
  .check_number(embedment_m, "embedment_m", zero = TRUE)
  if (!is.null(crest_m) && (!is.numeric(crest_m) || length(crest_m) != 1L || !is.finite(crest_m)))
    stop("`crest_m` must be one finite number.", call. = FALSE)
  if (type == "sheet" && (slope_up > 0 || slope_down > 0))
    stop("A sheet has vertical faces. Use type \"wall\" for a sloping face.", call. = FALSE)
  if (crest_width_m + slope_up + slope_down == 0 && is.null(face_up) && is.null(face_down))
    stop("The dam needs a crest width or a side slope.", call. = FALSE)
  structure(list(type = type, freeboard_m = freeboard_m, crest_width_m = crest_width_m,
                 slope_up = slope_up, slope_down = slope_down, crest_m = crest_m,
                 embedment_m = embedment_m, face_up = face_up, face_down = face_down,
                 surface = surface), class = "dam_design")
}

.check_design <- function(x) {
  if (!inherits(x, "dam_design"))
    stop("`design` must come from dam_design().", call. = FALSE)
}

# Crest elevation for one or more water levels.
.crest <- function(design, level) {
  if (is.null(design$crest_m)) level + design$freeboard_m else rep(design$crest_m, length(level))
}
# The same design with a crest that follows the water, for sites and depths where one
# fixed elevation has no meaning.
.floating <- function(design) {
  if (!is.null(design$surface))
    stop("A dam given as a surface has one fixed shape and cannot be fitted to other sites or depths. ",
         "Read its section with read_dam() and use that.", call. = FALSE)
  design["crest_m"] <- list(NULL)
  design
}
.thin_wall <- function(design) design$slope_up == 0 && design$slope_down == 0 &&
  is.null(design$face_up) && is.null(design$face_down) && is.null(design$surface)

# Names for text: the structure, its width and its quantity.
.design_words <- function(design) {
  list(embankment = list(name = "embankment", title = "Embankment", width = "Crest width",
                         fill = "Embankment fill", short = "Fill", below = "stripping depth"),
       wall = list(name = "wall", title = "Wall", width = "Top thickness", fill = "Wall volume",
                   short = "Volume", below = "foundation depth"),
       sheet = list(name = "sheet pile wall", title = "Sheet pile", width = "Thickness",
                    fill = "Sheet area", short = "Sheet area", below = "penetration"))[[design$type]]
}

#' @export
print.dam_design <- function(x, ...) {
  if (!is.null(x$surface)) {
    cat("<dam_design> ", .design_words(x)$name, " given as a surface",
        if (x$embedment_m > 0) paste0(", ", x$embedment_m, " m below ground"), "\n", sep = "")
    return(invisible(x))
  }
  n <- function(v) format(round(v, 2), trim = TRUE)
  x[c("crest_width_m", "slope_up", "slope_down")] <- lapply(x[c("crest_width_m", "slope_up", "slope_down")], round, 2)
  if (!is.null(x$crest_m)) x$crest_m <- round(x$crest_m, 2)
  cat("<dam_design> ", .design_words(x)$name, ": ",
      if (is.null(x$crest_m)) paste(x$freeboard_m, "m freeboard") else paste("crest at", x$crest_m, "m"),
      ", ", x$crest_width_m, " m ", if (x$type == "embankment") "crest" else "thick", ", ",
      .face_words(x, TRUE), " upstream, ", .face_words(x, FALSE), " downstream",
      if (x$embedment_m > 0) paste0(", ", x$embedment_m, " m below ground"), "\n", sep = "")
  invisible(x)
}

# Elevation between cell centres.
.bilinear <- function(r, z, xy) {
  g <- .grid_xy(r, xy)
  nc <- ncol(r)
  nr <- nrow(r)
  out <- rep(NA_real_, nrow(g))
  ok <- which(g[, 1] >= 1 & g[, 1] <= nc & g[, 2] >= 1 & g[, 2] <= nr)
  i <- pmin(nc - 1, floor(g[ok, 1]))
  j <- pmin(nr - 1, floor(g[ok, 2]))
  u <- g[ok, 1] - i
  v <- g[ok, 2] - j
  k <- (j - 1) * nc + i
  out[ok] <- (1 - v) * ((1 - u) * z[k] + u * z[k + 1]) +
    v * ((1 - u) * z[k + nc] + u * z[k + nc + 1])
  out
}

# Position of points against a line: distance, place along it, side (1 or -1) and
# whether they lie beyond one of its ends. Beside a bend, the segment seen most
# squarely decides the side.
.beside <- function(xy, p) {
  n <- nrow(p)
  d <- rep(Inf, n)
  at <- side <- square <- numeric(n)
  past <- logical(n)
  start <- 0
  last <- nrow(xy) - 1L
  for (k in seq_len(last)) {
    a <- xy[k, ]
    v <- xy[k + 1, ] - a
    len <- sqrt(sum(v^2))
    t <- ((p[, 1] - a[1]) * v[1] + (p[, 2] - a[2]) * v[2]) / len
    s <- (v[1] * (p[, 2] - a[2]) - v[2] * (p[, 1] - a[1])) / len
    on <- pmin(len, pmax(0, t))
    e <- sqrt((t - on)^2 + s^2)
    q <- abs(s) / pmax(e, 1e-12)
    use <- e < d - 1e-9 | (e < d + 1e-9 & q > square)
    d[use] <- e[use]
    at[use] <- start + on[use]
    side[use] <- sign(s[use])
    square[use] <- q[use]
    past[use] <- (k == 1L & t < 0 | k == last & t > len)[use]
    start <- start + len
  }
  list(distance = d, at = at, side = side, past = past)
}

# Volumes of an embankment on real ground for several crest levels at once.
# The body is sampled on a grid finer than both the terrain and the crest.
# With `outline`, returns the lengthened axis and the stretch in use at the first level.
.fill_volume <- function(r, z, dam, up, level, design, points = 1.2e6, outline = FALSE) {
  scale <- terra::linearUnits(r)
  crest <- .crest(design, level)
  cell <- min(terra::res(r))
  ground <- function(p) .bilinear(r, z, p)
  # Lengthen the line until both ends meet ground at the highest crest.
  drawn <- .line_length(dam)
  long <- .extend(dam, max(crest), 0.75 * drawn, cell / 4, ground)
  before <- sqrt(sum((long[1, ] - dam[1, ])^2))
  attr(long, "reached") <- NULL
  total <- .line_length(long)
  step <- min(cell / 4, total / 200)
  s <- seq(0, total, length.out = ceiling(total / step) + 1L)
  step <- s[2] - s[1]
  g <- ground(.along(long, s)$xy)
  # Beyond the drawn ends, an embankment stops at the first ground above its crest.
  ends <- c(ground(dam[1, , drop = FALSE]), ground(dam[nrow(dam), , drop = FALSE]))
  span <- t(vapply(crest, function(h) {
    a <- before
    b <- before + drawn
    if (!is.finite(ends[1]) || ends[1] < h) {
      i <- which(s <= before & g >= h)
      a <- if (length(i)) s[max(i)] else 0
    }
    if (!is.finite(ends[2]) || ends[2] < h) {
      i <- which(s >= before + drawn & g >= h)
      b <- if (length(i)) s[min(i)] else total
    }
    c(a, b)
  }, numeric(2)))
  closed <- vapply(seq_along(crest), function(k) {
    e <- .bilinear(r, z, .along(long, span[k, ])$xy)
    all(is.finite(e)) && all(e >= crest[k] - 1e-6)
  }, NA)
  if (outline) return(list(axis = long, span = span[1, ], crest = crest[1], ground = ground, cell = cell))
  # Lengths and heights along the axis, with each step counted as far as it lies
  # below the crest.
  along <- function(k) {
    high <- crest[k] - g[s >= span[k, 1] - step & s <= span[k, 2] + step]
    high <- high[is.finite(high)]
    a0 <- high[-length(high)]
    b0 <- high[-1]
    part <- ifelse(a0 > 0 & b0 > 0, 1, ifelse(a0 <= 0 & b0 <= 0, 0,
                                              pmax(a0, b0) / pmax(1e-12, abs(a0 - b0))))
    wet <- function(h) pmax(0, h - (crest[k] - level[k]))
    mean_of <- function(f) sum((f(a0) + f(b0)) / 2)
    list(height = max(0, high), length = sum(part) * step * scale,
         face = mean_of(function(h) pmax(0, h)) * step * scale,
         wet = mean_of(wet) * step * scale)
  }
  line <- lapply(seq_along(crest), along)
  if (.thin_wall(design) && design$crest_width_m / scale <= cell) {
    # The ground hardly changes across a thin wall, so its face and thickness suffice.
    t <- design$crest_width_m
    return(do.call(rbind, lapply(seq_along(crest), function(k) data.frame(
      crest_m = crest[k], height_m = line[[k]]$height, crest_length_m = line[[k]]$length,
      face_m2 = line[[k]]$face, fill_m3 = t * line[[k]]$face, footprint_m2 = t * line[[k]]$length,
      displaced_m3 = t / 2 * line[[k]]$wet, closed = closed[k]))))
  }
  if (all(g >= max(crest), na.rm = TRUE)) return(data.frame(
    crest_m = crest, height_m = 0, crest_length_m = 0, face_m2 = 0, fill_m3 = 0, footprint_m2 = 0,
    displaced_m3 = 0, closed = closed))
  low <- min(g, na.rm = TRUE)
  reach <- max(abs(.section_line(design, 1.3 * (max(crest) - low))[, 1])) / scale + cell
  shaped <- !is.null(design$face_up) || !is.null(design$face_down)
  whole <- FALSE
  for (try in 1:4) {
    box <- c(min(long[, 1]), max(long[, 1]), min(long[, 2]), max(long[, 2])) + c(-1, 1) * reach
    h <- min(cell / 3, if (design$crest_width_m > 0) design$crest_width_m / scale / 3)
    h <- max(h, sqrt((box[2] - box[1]) * (box[4] - box[3]) / points))
    x <- seq(box[1] + h / 2, box[2], by = h)
    y <- seq(box[3] + h / 2, box[4], by = h)
    p <- cbind(rep(x, length(y)), rep(y, each = length(x)))
    b <- .beside(long, p)
    keep <- b$distance <= reach & !b$past
    p <- p[keep, , drop = FALSE]
    b <- lapply(b, `[`, keep)
    here <- ground(p)
    dry <- b$side == up
    slope <- ifelse(dry, design$slope_up, design$slope_down)
    off <- pmax(0, b$distance * scale - design$crest_width_m / 2)
    drop <- numeric(length(off))
    drop[dry] <- .face_drop(design, TRUE, off[dry])
    drop[!dry] <- .face_drop(design, FALSE, off[!dry])
    plumb <- slope == 0 & !(if (shaped) ifelse(dry, !is.null(design$face_up), !is.null(design$face_down)) else FALSE)
    rim <- b$distance > reach - 2 * h
    if (!any(max(crest) - drop[rim] > here[rim], na.rm = TRUE)) {
      whole <- TRUE
      break
    }
    reach <- 1.7 * reach
  }
  a <- (h * scale)^2
  known <- is.finite(here)
  # A vertical face cuts through sample squares, so count the part inside.
  inside <- ifelse(plumb, pmin(1, pmax(0, (design$crest_width_m / 2 / scale - b$distance) / h + 0.5)), 1)
  if (any(plumb)) drop[plumb] <- ifelse(inside[plumb] > 0, 0, Inf)
  out <- do.call(rbind, lapply(seq_along(crest), function(k) {
    on <- known & b$at >= span[k, 1] & b$at <= span[k, 2]
    top <- crest[k] - drop[on]
    up_side <- dry[on]
    base <- here[on]
    share <- inside[on]
    body <- pmax(0, top - base)
    data.frame(
      crest_m = crest[k], height_m = line[[k]]$height, crest_length_m = line[[k]]$length,
      face_m2 = line[[k]]$face, fill_m3 = sum(body * share) * a, footprint_m2 = sum((body > 0) * share) * a,
      displaced_m3 = sum((pmax(0, pmin(top, level[k]) - base) * share)[up_side]) * a,
      closed = closed[k] && whole && !any(b$at >= span[k, 1] & b$at <= span[k, 2] & !known &
                                            b$distance * scale < design$crest_width_m))
  }))
  out
}

#' Quantities of the dam
#'
#' Builds the embankment, wall or sheet pile wall of a [dam_design()] along the dam axis
#' on the real ground surface and measures it. Material volume is the usual proxy for
#' construction cost at screening stage, and storage per unit of fill the usual measure
#' of how good an embankment site is.
#'
#' @details
#' The crest runs along the dam axis, `design$freeboard_m` above the water level or at
#' the fixed elevation `design$crest_m`. Sloping faces run down to the ground, which is
#' interpolated between cell centres and sampled several times per cell. If the drawn dam
#' ends below the crest, it is lengthened in the same direction until it meets high enough
#' ground, up to three quarters of its length at each end. `closed` tells whether that
#' worked.
#'
#' Storage from [stage_storage()] is measured to the dam axis. Part of that space is
#' taken up by the upstream half of the dam, reported as `displaced_m3`. `net_storage_m3`
#' is what remains.
#'
#' A design with a `surface` is measured cell by cell between that surface and the ground of
#' the model. Its crest is the lowest point of the surface along the dam axis, so a
#' spillway or a low spot in the crest limits the freeboard.
#'
#' `fill_m3` counts material above the ground only. `foundation_m3` is the footprint times
#' `design$embedment_m`. For a sheet pile wall, `sheet_m2` is the area of sheet from the
#' crest to its tip. A cutoff trench, settlement and the spillway are not included.
#'
#' @inheritParams stage_storage
#' @param design Dam type and dimensions from [dam_design()].
#' @return A data frame with one row per water level: `level_m`, `crest_m`, `freeboard_m`
#'   (negative if the water is above a fixed crest), `height_m` (greatest height above
#'   ground on the axis), `crest_length_m`, `face_m2` (area of the axis section between
#'   ground and crest), `fill_m3`, `footprint_m2`, `foundation_m3`, `sheet_m2` (`NA` unless
#'   the dam is a sheet), `storage_m3`, `displaced_m3`, `net_storage_m3`, `storage_ratio`
#'   (net storage per unit of fill) and `closed`.
#' @references
#' Teschemacher, S., Bittner, D. and Disse, M. (2020). Automated location detection of
#' retention and detention basins for water management. *Water*, 12(5), 1491.
#' \doi{10.3390/w12051491}
#'
#' Delaney, R.G., Blackburn, G.A., Whyatt, J.D. and Folkard, A.M. (2022). SiteFinder: A
#' geospatial scoping tool to assist the siting of external water harvesting structures.
#' *Agricultural Water Management*, 272, 107836. \doi{10.1016/j.agwat.2022.107836}
#' @examples
#' v <- example_valley()
#' m <- dam_model(v$dem, v$dam, v$upstream)
#' embankment(m, 112)
#' embankment(m, c(108, 112), dam_design(freeboard_m = 1.5, slope_down = 3))
#' embankment(m, 112, dam_design(type = "sheet"))[c("face_m2", "sheet_m2")]
#' @export
embankment <- function(model, level_m = model$limit_m, design = dam_design()) {
  .check_model(model)
  .check_design(design)
  s <- stage_storage(model, level_m, engine = "native")
  z <- terra::values(model$dem, mat = FALSE) * .z_factor(model$z_unit)
  up <- .beside(model$dam, matrix(model$upstream, 1))$side
  f <- if (is.null(design$surface)) .fill_volume(model$dem, z, model$dam, up, level_m, design) else
    .surface_volume(model, z, design, level_m, up)
  net <- pmax(0, s$volume_m3 - f$displaced_m3)
  data.frame(level_m = level_m, crest_m = f$crest_m, freeboard_m = f$crest_m - level_m,
             f[c("height_m", "crest_length_m", "face_m2", "fill_m3", "footprint_m2")],
             foundation_m3 = f$footprint_m2 * design$embedment_m,
             sheet_m2 = if (design$type == "sheet")
               f$face_m2 + f$crest_length_m * design$embedment_m else NA_real_,
             storage_m3 = s$volume_m3, displaced_m3 = pmin(f$displaced_m3, s$volume_m3),
             net_storage_m3 = net,
             storage_ratio = ifelse(f$fill_m3 > 0, net / f$fill_m3, NA_real_), closed = f$closed)
}

#' Footprint of the dam
#'
#' Outline of the ground covered by an embankment or wall, for maps and GIS layers.
#'
#' @inheritParams embankment
#' @param level_m One water level, in metres.
#' @return A polygon as a [terra::SpatVector] in the coordinate system of the elevation
#'   model, with the dam type, the crest elevation and the footprint area as attributes.
#' @examples
#' v <- example_valley()
#' m <- dam_model(v$dem, v$dam, v$upstream)
#' f <- dam_footprint(m, 112)
#' plot(m, 112)
#' terra::lines(f)
#' @export
dam_footprint <- function(model, level_m = model$limit_m, design = dam_design()) {
  .check_model(model)
  .check_design(design)
  .check_number(level_m, "level_m")
  r <- model$dem
  z <- terra::values(r, mat = FALSE) * .z_factor(model$z_unit)
  up <- .beside(model$dam, matrix(model$upstream, 1))$side
  if (!is.null(design$surface)) {
    q <- .surface_volume(model, z, design, level_m, up)
    shape <- terra::rast(r)
    v <- rep(NA_real_, terra::ncell(r))
    v[attr(q, "cells")] <- 1
    terra::values(shape) <- v
    v <- terra::as.polygons(terra::trim(shape))
    terra::values(v) <- data.frame(type = design$type, crest_m = q$crest_m, area_m2 = q$footprint_m2)
    return(v)
  }
  a <- .fill_volume(r, z, model$dam, up, level_m, design, outline = TRUE)
  scale <- terra::linearUnits(r)
  half <- design$crest_width_m / 2 / scale
  # From points on the axis, follow each face down to the ground.
  toe <- function(p, dir, wet) {
    here <- a$ground(p)
    out <- ifelse(is.finite(here) & here < a$crest, half, 0)
    open <- which(out > 0 & ((if (wet) design$slope_up else design$slope_down) > 0 | !is.null(.faces(design, wet))))
    h0 <- a$crest - here
    step <- a$cell / 4
    # Height of the face above the ground, `d` out from the axis.
    above <- function(k, d) a$crest - .face_drop(design, wet, (d - half) * scale) - a$ground(p[k, , drop = FALSE] + d * dir[k, , drop = FALSE])
    last <- rep(0, nrow(p))
    was <- h0
    for (n in seq_len(4000)) {
      if (!length(open)) break
      d <- n * step
      now <- above(open, d)
      met <- !is.finite(now) | now <= 0
      k <- open[met]
      if (length(k)) {
        f <- ifelse(is.finite(now[met]), was[k] / pmax(1e-9, was[k] - now[met]), 0)
        out[k] <- (n - 1 + pmin(1, f)) * step
      }
      was[open] <- now
      open <- open[!met]
    }
    p + out * dir
  }
  step <- min(a$cell / 2, max(diff(a$span) / 200, a$cell / 8))
  at <- c(0, cumsum(sqrt(rowSums((a$axis[-1, , drop = FALSE] - a$axis[-nrow(a$axis), , drop = FALSE])^2))))
  parts <- list()
  add <- function(ring) if (nrow(ring) > 2)
    parts[[length(parts) + 1L]] <<- cbind(length(parts) + 1, 1, rbind(ring, ring[1, ]), 0)
  wet <- if (up > 0) c(TRUE, FALSE) else c(FALSE, TRUE)
  for (k in seq_len(nrow(a$axis) - 1L)) {
    lo <- max(at[k], a$span[1])
    hi <- min(at[k + 1], a$span[2])
    if (hi <= lo) next
    d <- (a$axis[k + 1, ] - a$axis[k, ]) / (at[k + 1] - at[k])
    s <- seq(lo, hi, length.out = max(2, ceiling((hi - lo) / step)))
    p <- cbind(a$axis[k, 1] + d[1] * (s - at[k]), a$axis[k, 2] + d[2] * (s - at[k]))
    n <- matrix(c(-d[2], d[1]), length(s), 2, byrow = TRUE)
    # Left of the axis, then right of it.
    left <- toe(p, n, wet[1])
    right <- toe(p, -n, wet[2])
    wide <- rowSums((left - right)^2) > 0
    # Each stretch of the axis below the crest on its own.
    run <- cumsum(c(TRUE, diff(wide) != 0))
    for (w in split(seq_along(s), run)) if (wide[w[1]]) {
      w <- max(1, w[1] - 1):min(length(s), w[length(w)] + 1)
      add(rbind(left[w, , drop = FALSE], right[rev(w), , drop = FALSE]))
    }
    # The outside of a bend, overlapping its neighbours a little so that no seam stays.
    if (k > 1 && at[k] > a$span[1] && at[k] < a$span[2]) {
      b <- (a$axis[k, ] - a$axis[k - 1, ]) / (at[k] - at[k - 1])
      turn <- atan2(b[1] * d[2] - b[2] * d[1], sum(b * d))
      if (abs(turn) > 1e-6 && isTRUE(a$ground(a$axis[k, , drop = FALSE]) < a$crest)) {
        side <- -sign(turn)
        ang <- atan2(b[2], b[1]) + side * pi / 2 + (turn + sign(turn) * 0.02) *
          seq(-0.02 / abs(turn), 1, length.out = max(3, ceiling(abs(turn) / 0.1)))
        c0 <- matrix(a$axis[k, ], length(ang), 2, byrow = TRUE)
        add(rbind(a$axis[k, ], toe(c0, cbind(cos(ang), sin(ang)), wet[if (side > 0) 1 else 2])))
      }
    }
  }
  if (!length(parts)) stop("The crest is below the ground along the whole axis.", call. = FALSE)
  v <- terra::vect(unname(do.call(rbind, parts)), type = "polygons", crs = terra::crs(r))
  v <- terra::makeValid(v)
  if (nrow(v) > 1) v <- terra::fillHoles(terra::aggregate(v))
  q <- embankment(model, level_m, design)
  terra::values(v) <- data.frame(type = design$type, crest_m = q$crest_m, area_m2 = q$footprint_m2)
  v
}

#' Compare alternative dams
#'
#' Puts several dams side by side. They can differ in alignment, bends, culverts, dam type
#' and water level.
#'
#' @param models A named list of models from [dam_model()].
#' @param volume Volume that every dam must store, or one volume per dam.
#' @param unit Unit of `volume`, see [convert_units()].
#' @param level_m Water level of each dam, in metres, instead of `volume`.
#' @param design One [dam_design()] for all, or a list with one per dam.
#' @return A data frame of class `dam_comparison` with one row per dam: `name`, `type`, `status` (see
#'   [stage_for_volume()]), water level, depth, storage and reservoir area, the quantities
#'   of [embankment()], and the greatest level and storage the alignment allows (`limit_m`,
#'   `capacity_m3`). Dams that cannot store the volume keep their row, with missing
#'   quantities. Its plot shows all dams on the terrain of the first.
#' @examples
#' v <- example_valley()
#' straight <- dam_model(v$dem, v$dam, v$upstream)
#' bent <- dam_model(v$dem, rbind(v$dam[1, ], c(500380, 4000640), v$dam[2, ]), v$upstream)
#' d <- compare_dams(list(Straight = straight, Bent = bent), volume = 200, unit = "acre-ft",
#'                   design = list(dam_design(), dam_design(type = "wall")))
#' d[c("name", "type", "depth_m", "fill_m3")]
#' plot(d)
#' @export
compare_dams <- function(models, volume = NULL, unit = "m3", level_m = NULL, design = dam_design()) {
  if (inherits(models, "dam_model")) models <- list(models)
  if (!is.list(models) || !length(models))
    stop("`models` must be a list of models from dam_model().", call. = FALSE)
  lapply(models, .check_model)
  if (is.null(volume) == is.null(level_m))
    stop("Give either `volume` or `level_m`.", call. = FALSE)
  n <- length(models)
  each <- function(x, name) {
    .check_number(x, name, scalar = FALSE)
    if (!length(x) %in% c(1L, n)) stop("`", name, "` needs one value, or one per dam.", call. = FALSE)
    rep_len(x, n)
  }
  if (is.null(level_m)) volume <- each(volume, "volume") else level_m <- each(level_m, "level_m")
  if (inherits(design, "dam_design")) design <- rep(list(design), n)
  if (length(design) != n) stop("`design` needs one entry, or one per dam.", call. = FALSE)
  lapply(design, .check_design)
  names <- names(models)
  if (is.null(names)) names <- rep("", n)
  names[!nzchar(names)] <- paste("Dam", seq_len(n))[!nzchar(names)]
  out <- lapply(seq_len(n), function(i) {
    m <- models[[i]]
    s <- if (is.null(level_m)) stage_for_volume(m, volume[i], unit) else
      cbind(stage_storage(m, level_m[i], engine = "native"), status = "ok")
    ok <- s$status == "ok"
    q <- embankment(m, if (ok) s$level_m else m$limit_m, design[[i]])
    if (!ok) q[vapply(q, is.numeric, NA)] <- NA_real_
    data.frame(name = names[i], type = design[[i]]$type, status = s$status, level_m = q$level_m,
               depth_m = if (ok) s$depth_m else NA_real_, storage_m3 = q$storage_m3,
               area_m2 = if (ok) s$area_m2 else NA_real_,
               q[c("crest_m", "freeboard_m", "height_m", "crest_length_m", "fill_m3", "footprint_m2",
                   "sheet_m2", "net_storage_m3", "storage_ratio")],
               closed = if (ok) q$closed else NA, limit_m = m$limit_m, capacity_m3 = m$capacity_m3)
  })
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  structure(out, class = c("dam_comparison", "data.frame"), models = models)
}

# Colours for alternatives: apart from the water, and from each other in lightness.
.series <- c("#D2450E", "#6A3FA0", "#0E8F62", "#C2257A", "#A97900", "#2F4FC1", "#7A3B1E", "#53626B")

#' @rdname compare_dams
#' @param x Result of `compare_dams()`.
#' @param units `"metric"` or `"us"`, for the contours and the scale bar.
#' @param ... Not used.
#' @export
plot.dam_comparison <- function(x, units = c("metric", "us"), ...) {
  us <- match.arg(units) == "us"
  .plot_dams(attr(x, "models"), x$level_m, x$name, us, colours = attr(x, "colours"))
  invisible(x)
}

.plot_dams <- function(models, level_m, names, us, view = NULL, title = "Alternatives", edge = 0.8,
                       colours = NULL) {
  first <- models[[1]]
  if (is.null(view)) view <- .dams_view(models, level_m)
  .plot_terrain(terra::crop(first$dem, view, snap = "out"),
                .z_factor(first$z_unit) * if (us) 1 / 0.3048 else 1, title, edge = edge)
  col <- if (length(colours) == length(models)) unname(colours) else rep_len(.series, length(models))
  for (i in seq_along(models)) if (is.finite(level_m[i])) {
    pool <- pool_outline(models[[i]], level_m[i])
    if (length(pool)) {
      g <- terra::geom(pool)
      for (k in split(seq_len(nrow(g)), paste(g[, "geom"], g[, "part"], g[, "hole"])))
        graphics::polygon(g[k, "x"], g[k, "y"], border = col[i],
                          col = if (!g[k[1], "hole"]) grDevices::adjustcolor(col[i], 0.12) else NA)
    }
  }
  for (i in seq_along(models)) {
    d <- models[[i]]$dam
    graphics::lines(d, col = "white", lwd = 6)
    graphics::lines(d, col = col[i], lwd = 3)
  }
  # Names at an end or the middle of each axis, wherever none has been written yet.
  h <- 1.5 * graphics::strheight("X", cex = 0.75)
  u <- graphics::par("usr")
  used <- NULL
  for (i in seq_along(models)) {
    d <- models[[i]]$dam
    w <- graphics::strwidth(names[i], cex = 0.75, font = 2) / 2 + h / 2
    d <- d[order(-d[, 2]), ]
    k <- nrow(d)
    at <- rbind(d[1, ] + c(0, 1.4 * h), d[k, ] - c(0, 1.4 * h), d[1, ] - c(w + h, 0), d[1, ] + c(w + h, 0),
                d[k, ] - c(w + h, 0), d[k, ] + c(w + h, 0), (d[1, ] + d[k, ]) / 2)
    at[, 1] <- pmin(pmax(at[, 1], u[1] + w), u[2] - w)
    at[, 2] <- pmin(pmax(at[, 2], u[3] + h), u[4] - h)
    clash <- apply(at, 1, function(p) !is.null(used) &&
                     any(abs(used[, 1] - p[1]) < used[, 3] + w & abs(used[, 2] - p[2]) < 2 * h))
    a <- at[if (all(clash)) 1L else which(!clash)[1], ]
    used <- rbind(used, c(a, w))
    graphics::rect(a[1] - w, a[2] - h * 0.8, a[1] + w, a[2] + h * 0.8, col = "white", border = col[i])
    graphics::text(a[1], a[2], names[i], cex = 0.75, font = 2, col = col[i])
  }
  .plot_scale(terra::crop(first$dem, view, snap = "out"), us)
}

# The extent of all dams and their reservoirs, with a margin.
.dams_view <- function(models, level_m, aspect = NULL) {
  v <- vapply(seq_along(models), function(i) as.vector(.map_view(
    models[[i]], if (is.finite(level_m[i])) level_m[i] else models[[i]]$limit_m, aspect)), numeric(4))
  terra::ext(min(v[1, ]), max(v[2, ]), min(v[3, ]), max(v[4, ]))
}
