# Culverts as pairs of cells, each end moved to the lowest of its nine cells.
.as_gates <- function(x, r, z) {
  if (is.null(x)) return(NULL)
  if (inherits(x, c("sf", "sfc"))) x <- terra::vect(x)
  if (inherits(x, "SpatVector")) {
    if (!nrow(x)) return(NULL)
    if (terra::geomtype(x) != "lines")
      stop("`culverts` must hold lines.", call. = FALSE)
    if (nzchar(terra::crs(x)) && !terra::same.crs(x, r)) x <- terra::project(x, terra::crs(r))
    g <- terra::geom(x)
    x <- do.call(rbind, lapply(split(seq_len(nrow(g)), g[, "geom"]), function(i)
      c(g[i[1], c("x", "y")], g[i[length(i)], c("x", "y")])))
  }
  if (is.data.frame(x)) x <- as.matrix(x)
  if (is.numeric(x) && is.null(dim(x)) && length(x) == 4L) x <- matrix(x, 1)
  if (!is.matrix(x) || !is.numeric(x) || ncol(x) != 4L || any(!is.finite(x)))
    stop("`culverts` must be a layer of lines or a four-column matrix.", call. = FALSE)
  if (!nrow(x)) return(NULL)
  snap <- function(xy) {
    cell <- terra::cellFromXY(r, xy)
    if (anyNA(cell)) stop("A culvert lies outside `dem`.", call. = FALSE)
    near <- terra::adjacent(r, cell, "queen", include = TRUE)
    apply(near, 1, function(i) {
      i <- i[!is.na(i)]
      i <- i[is.finite(z[i])]
      if (!length(i)) stop("A culvert end lies in a gap in `dem`.", call. = FALSE)
      i[which.min(z[i])]
    })
  }
  g <- cbind(snap(x[, 1:2, drop = FALSE]), snap(x[, 3:4, drop = FALSE]))
  g <- g[g[, 1] != g[, 2], , drop = FALSE]
  if (nrow(g)) unname(g) else NULL
}

# Cut culverts into a copy of the terrain, level with their higher end, for
# methods that can only follow the surface.
.burn_gates <- function(r, z, gates) {
  if (!length(gates)) return(z)
  xy <- terra::xyFromCell(r, c(t(gates)))
  for (k in seq_len(nrow(gates))) {
    p <- xy[2 * k - 1:0, ]
    n <- ceiling(max(abs(p[2, ] - p[1, ]) / terra::res(r)) * 4) + 1L
    s <- seq(0, 1, length.out = n)
    path <- cbind(p[1, 1] + s * (p[2, 1] - p[1, 1]), p[1, 2] + s * (p[2, 2] - p[1, 2]))
    i <- unique(terra::cellFromXY(r, path))
    i <- i[is.finite(z[i])]
    z[i] <- pmin(z[i], max(z[gates[k, ]]))
  }
  z
}

#' Look for culverts hidden by road embankments
#'
#' Finds deep hollows that have lower ground just beyond a narrow ridge. On
#' bare-earth terrain this pattern usually means a road or railway embankment
#' with a culvert that the data does not show. Check each suggestion on imagery
#' or in the field before using it.
#'
#' @inheritParams dam_model
#' @param max_length Longest culvert to suggest, in map units. The default is 60
#'   metres.
#' @param min_depth_m Smallest depth of the hollow behind the ridge, in metres.
#' @param min_volume_m3 Smallest volume of the hollow, in cubic metres.
#' @return A [terra::SpatVector] of lines running downstream, largest hollow
#'   first, with `length_m`, `depth_m` (depth of the hollow) and `hollow_m3`
#'   (its volume). It has no rows if nothing is found. Pass it, or the rows you
#'   accept, to the `culverts` argument of [dam_model()].
#' @examples
#' v <- example_valley()
#' # Add a road embankment 5 m high across the valley
#' road <- v$dem
#' x <- terra::init(road, "x")
#' road[x > 500600 & x < 500612] <- terra::global(
#'   terra::mask(road, x > 500600 & x < 500612, maskvalues = FALSE), "min", na.rm = TRUE)[1, 1] + 8
#' road <- max(road, v$dem)
#' s <- suggest_culverts(road)
#' as.data.frame(s)
#' @export
suggest_culverts <- function(dem, z_unit = "m", max_length = NULL, min_depth_m = 0.5,
                             min_volume_m3 = 100, max_cells = 2e7) {
  r <- .read_dem(dem, max_cells)
  .check_number(min_depth_m, "min_depth_m")
  .check_number(min_volume_m3, "min_volume_m3", zero = TRUE)
  scale <- terra::linearUnits(r)
  if (is.null(max_length)) max_length <- 60 / scale
  .check_number(max_length, "max_length")
  nc <- ncol(r)
  nr <- nrow(r)
  z <- terra::values(r, mat = FALSE) * .z_factor(z_unit)
  fill <- .route(z, nr, nc, terra::res(r)[1], terra::res(r)[2])$filled
  deep <- fill - z
  none <- terra::vect(matrix(numeric(), 0, 2), type = "lines", crs = terra::crs(r))
  wet <- terra::rast(r)
  terra::values(wet) <- ifelse(deep > 0, 1L, NA_integer_)
  id <- terra::values(terra::patches(wet, directions = 8), mat = FALSE)
  k <- which(!is.na(id))
  if (!length(k)) return(none)
  depth <- tapply(deep[k], id[k], max)
  volume <- tapply(deep[k], id[k], sum) * .cell_area(r)
  pick <- names(depth)[depth >= min_depth_m & volume >= min_volume_m3]
  cells <- split(k, id[k])[pick]
  half <- ceiling(max_length / min(terra::res(r)))
  found <- lapply(pick, function(p) {
    i <- cells[[p]]
    low <- i[z[i] <= min(z[i]) + 0.15 * depth[[p]]]
    low <- low[order(z[low])][seq_len(min(400L, length(low)))]
    rc <- .cell_rc(low, nc)
    cols <- seq(max(1, min(rc[, 1]) - half), min(nc, max(rc[, 1]) + half))
    rows <- seq(max(1, min(rc[, 2]) - half), min(nr, max(rc[, 2]) + half))
    j <- c(outer(cols, (rows - 1) * nc, "+"))
    j <- j[which(z[j] < min(z[low]) & (is.na(id[j]) | id[j] != as.integer(p)))]
    if (!length(j)) return(NULL)
    a <- terra::xyFromCell(r, low)
    b <- terra::xyFromCell(r, j)
    best <- c(Inf, 0, 0)
    for (q in seq_len(nrow(a))) {
      d <- (b[, 1] - a[q, 1])^2 + (b[, 2] - a[q, 2])^2
      m <- which.min(d)
      if (d[m] < best[1]) best <- c(d[m], q, m)
    }
    if (sqrt(best[1]) > max_length) return(NULL)
    data.frame(x1 = a[best[2], 1], y1 = a[best[2], 2], x2 = b[best[3], 1], y2 = b[best[3], 2],
               length_m = sqrt(best[1]) * scale, depth_m = depth[[p]], hollow_m3 = volume[[p]])
  })
  found <- do.call(rbind, found)
  if (is.null(found)) return(none)
  found <- found[order(-found$hollow_m3), ]
  n <- nrow(found)
  g <- cbind(rep(seq_len(n), each = 2), 1, c(rbind(found$x1, found$x2)),
             c(rbind(found$y1, found$y2)))
  terra::vect(g, type = "lines", atts = data.frame(found[5:7], row.names = NULL),
              crs = terra::crs(r))
}
