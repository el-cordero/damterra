# The barrier is a set of cut links between neighbouring cells, so no terrain
# is removed or raised. Works in fractional one-based raster coordinates where
# whole numbers are cell centres. Dams may have any number of bends.
.grid_xy <- function(r, xy) {
  cbind((xy[, 1] - terra::xmin(r)) / terra::res(r)[1] + 0.5,
        (terra::ymax(r) - xy[, 2]) / terra::res(r)[2] + 0.5)
}

# A tiny fixed shift breaks ties when a line runs exactly through cell centres.
.grid_line <- function(r, xy) sweep(.grid_xy(r, xy), 2, c(1.41e-8, 1e-8), "+")

.cell_rc <- function(cell, nc) cbind((cell - 1) %% nc + 1, (cell - 1) %/% nc + 1)

.turn <- function(a, b, p) (b[1] - a[1]) * (p[, 2] - a[2]) - (b[2] - a[2]) * (p[, 1] - a[1])

# Which side of the line one point lies on (1 or -1), and how far off it is.
# Beside a bend, the segment seen most squarely decides.
.line_side <- function(g, p) {
  n <- nrow(g) - 1L
  d <- square <- s <- numeric(n)
  for (k in seq_len(n)) {
    a <- g[k, ]
    v <- g[k + 1, ] - a
    t <- min(1, max(0, sum((p - a) * v) / sum(v^2)))
    d[k] <- sqrt(sum((p - a - t * v)^2))
    s[k] <- .turn(a, g[k + 1, ], matrix(p, 1))
    square[k] <- abs(s[k]) / sqrt(sum(v^2)) / max(d[k], 1e-12)
  }
  near <- which(d <= min(d) + 1e-9)
  k <- near[which.max(square[near])]
  list(side = sign(s[k]), distance = abs(s[k]) / sqrt(sum((g[k + 1, ] - g[k, ])^2)))
}

# Net number of times straight steps p -> q cross the line, counted positive
# from the side `side` to the other.
.crossings <- function(p, q, g, side) {
  out <- integer(nrow(p))
  for (k in seq_len(nrow(g) - 1L)) {
    a <- g[k, ]
    v <- g[k + 1, ] - a
    sp <- .turn(a, g[k + 1, ], p)
    sq <- .turn(a, g[k + 1, ], q)
    i <- which((sp > 0) != (sq > 0))
    if (!length(i)) next
    w <- sp[i] / (sp[i] - sq[i])
    t <- ((p[i, 1] + w * (q[i, 1] - p[i, 1]) - a[1]) * v[1] +
            (p[i, 2] + w * (q[i, 2] - p[i, 2]) - a[2]) * v[2]) / sum(v^2)
    i <- i[t >= 0 & t < 1]
    out[i] <- out[i] + ifelse(sp[i] * side > 0, 1L, -1L)
  }
  out
}

.check_shape <- function(g) {
  n <- nrow(g) - 1L
  cross <- function(i, j) {
    a <- .turn(g[i, ], g[i + 1, ], g[j:(j + 1), ])
    b <- .turn(g[j, ], g[j + 1, ], g[i:(i + 1), ])
    prod(sign(a)) < 0 && prod(sign(b)) < 0
  }
  if (n > 2) for (i in 1:(n - 2)) for (j in (i + 2):n)
    if (cross(i, j)) stop("The dam crosses itself.", call. = FALSE)
}

.barrier <- function(r, dam, side_point) {
  nr <- nrow(r)
  nc <- ncol(r)
  g <- .grid_line(r, dam)
  if (min(g) <= 1.0001 || max(g[, 1]) >= nc - 1e-4 || max(g[, 2]) >= nr - 1e-4)
    stop("The dam reaches the edge of `dem`. Include terrain beyond both ends.",
         call. = FALSE)
  .check_shape(g)
  s <- .line_side(g, .grid_xy(r, matrix(side_point, 1))[1, ])
  if (s$distance < 0.5)
    stop("`upstream` is too close to the dam to tell which side it is on.",
         call. = FALSE)
  len <- sqrt(rowSums(((g[-1, , drop = FALSE] - g[-nrow(g), , drop = FALSE]) %*%
                         diag(terra::res(r)))^2))
  start <- c(0, cumsum(len)) / sum(len)
  links <- matrix(numeric(), 0, 2)
  at <- numeric()
  for (k in seq_along(len)) {
    u <- g[k + 0:1, 1]
    v <- g[k + 0:1, 2]
    cut <- function(a, b, along_rows) {
      if (diff(a) == 0) return(NULL)
      i <- seq.int(ceiling(min(a)), length.out = max(0, ceiling(max(a)) - ceiling(min(a))))
      if (!length(i)) return(NULL)
      t <- (i - a[1]) / diff(a)
      j <- floor(b[1] + t * diff(b))
      id <- if (along_rows) (i - 1) * nc + j else (j - 1) * nc + i
      cbind(id, id + if (along_rows) 1 else nc, t)
    }
    m <- rbind(cut(v, u, TRUE), cut(u, v, FALSE))
    if (is.null(m)) next
    # Put the upstream cell first.
    flip <- .turn(g[k, ], g[k + 1, ], .cell_rc(m[, 1], nc)) * s$side < 0
    m[flip, 1:2] <- m[flip, 2:1, drop = FALSE]
    links <- rbind(links, m[, 1:2, drop = FALSE])
    at <- c(at, start[k] + m[, 3] * (start[k + 1] - start[k]))
  }
  # A link crossed twice is not cut.
  key <- paste(pmin(links[, 1], links[, 2]), pmax(links[, 1], links[, 2]))
  id <- match(key, key)
  keep <- !duplicated(key) & tabulate(id, length(id))[id] %% 2 == 1
  links <- links[keep, , drop = FALSE]
  at <- at[keep]
  if (nrow(links) < 2L) stop("The dam is shorter than two cells.", call. = FALSE)
  if (length(intersect(links[, 1], links[, 2])))
    stop("Two parts of the dam pass within one cell of each other. Straighten it ",
         "or move a point slightly.", call. = FALSE)
  # Share of the dam length represented by each cut link.
  o <- order(at)
  at <- at[o]
  list(links = unname(links[o, , drop = FALSE]), side = s$side, grid = g,
       breaks = c(0, (at[-1] + at[-length(at)]) / 2, 1))
}

# Point a given distance along a line, with the direction there.
.along <- function(xy, dist) {
  d <- sqrt(rowSums((xy[-1, , drop = FALSE] - xy[-nrow(xy), , drop = FALSE])^2))
  s <- c(0, cumsum(d))
  k <- pmin(length(d), pmax(1L, findInterval(dist, s, rightmost.closed = TRUE)))
  dir <- (xy[k + 1, , drop = FALSE] - xy[k, , drop = FALSE]) / d[k]
  list(xy = xy[k, , drop = FALSE] + dir * (dist - s[k]), dir = dir)
}

.line_length <- function(xy) sum(sqrt(rowSums((xy[-1, , drop = FALSE] - xy[-nrow(xy), , drop = FALSE])^2)))

# The valley floor is higher on the upstream side, so compare the lowest ground
# along copies of the dam moved to either side.
.guess_upstream <- function(r, z, dam) {
  cell <- max(terra::res(r))
  len <- .line_length(dam)
  p <- .along(dam, seq(0, len, length.out = max(3, ceiling(2 * len / cell))))
  normal <- cbind(-p$dir[, 2], p$dir[, 1])
  steps <- cell * c(3, 6, 10)
  low <- vapply(c(-1, 1), function(s) mean(vapply(steps, function(d) {
    v <- z[terra::cellFromXY(r, p$xy + s * d * normal)]
    if (any(is.finite(v))) min(v, na.rm = TRUE) else NA_real_
  }, numeric(1)), na.rm = TRUE), numeric(1))
  if (any(!is.finite(low)) || low[1] == low[2])
    stop("Cannot tell which side is upstream. Give `upstream`.", call. = FALSE)
  g <- z[terra::cellFromXY(r, p$xy)]
  k <- which.min(g)
  p$xy[k, ] + c(-1, 1)[which.max(low)] * 3 * cell * normal[k, ]
}

#' Extend a dam until both ends reach high ground
#'
#' The lower end of the drawn line limits how much a dam can hold. This moves
#' each end outward, in the direction of its last stretch, until the ground is
#' at or above the crest.
#'
#' @inheritParams dam_model
#' @param crest_m Crest elevation to reach, in metres.
#' @param max_extend Furthest distance to move each end, in map units. The
#'   default is the length of the line.
#' @return A matrix of points for [dam_model()].
#' @examples
#' v <- example_valley()
#' short <- v$dam
#' short[, 2] <- short[, 2] + c(80, -60)
#' extend_dam(v$dem, short, crest_m = 114)
#' @export
extend_dam <- function(dem, dam, crest_m, z_unit = "m", max_extend = NULL) {
  r <- .read_dem(dem, Inf)
  dam <- .as_line(dam, r)
  if (!is.numeric(crest_m) || length(crest_m) != 1L || !is.finite(crest_m))
    stop("`crest_m` must be one elevation in metres.", call. = FALSE)
  if (is.null(max_extend)) max_extend <- .line_length(dam)
  .check_number(max_extend, "max_extend", zero = TRUE)
  f <- .z_factor(z_unit)
  ground <- function(p) terra::extract(r, p)[, 1] * f
  out <- .extend(dam, crest_m, max_extend, min(terra::res(r)) / 2, ground)
  miss <- which(!attr(out, "reached"))
  if (length(miss))
    stop("End ", miss[1], " does not reach ", crest_m, " m within ",
         signif(max_extend, 4), " map units.", call. = FALSE)
  attr(out, "reached") <- NULL
  out
}

.extend <- function(dam, crest, max_extend, step, ground) {
  n <- nrow(dam)
  go <- unique(c(seq(0, max_extend, by = step), max_extend))
  reached <- logical(2)
  for (k in 1:2) {
    end <- c(1L, n)[k]
    from <- dam[c(2L, n - 1L)[k], ]
    dir <- dam[end, ] - from
    dir <- dir / sqrt(sum(dir^2))
    p <- cbind(dam[end, 1] + dir[1] * go, dam[end, 2] + dir[2] * go)
    z <- ground(p)
    hit <- which(z >= crest)[1]
    gap <- which(!is.finite(z))[1]
    if (is.na(hit) || (!is.na(gap) && gap < hit)) next
    dam[end, ] <- p[hit, ]
    reached[k] <- TRUE
  }
  structure(dam, reached = reached)
}
