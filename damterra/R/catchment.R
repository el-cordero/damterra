# Cells around each cell, as row and column steps.
.d8 <- cbind(row = c(-1, -1, -1, 0, 0, 1, 1, 1), col = c(-1, 0, 1, -1, 1, -1, 0, 1))

# Index of the neighbour in direction k, NA beyond the grid.
.neighbour <- function(nr, nc, k) {
  m <- matrix(seq_len(nr * nc), nr, nc, byrow = TRUE)
  out <- matrix(NA_integer_, nr, nc)
  dr <- .d8[k, 1]
  dc <- .d8[k, 2]
  rows <- seq_len(nr)
  cols <- seq_len(nc)
  i <- rows[rows + dr >= 1 & rows + dr <= nr]
  j <- cols[cols + dc >= 1 & cols + dc <= nc]
  out[i, j] <- m[i + dr, j + dc]
  c(t(out))
}

# Drainage for terrain with hollows. Every cell drains to its steepest lower
# neighbour. Each hollow then empties over its lowest rim, chosen so that the
# highest point on the way out of the grid is as low as possible, which gives
# the same water levels as filling. The approach of joining basins through a
# minimum spanning tree follows Cordonnier, Bovy and Braun (2019). All heavy
# steps work on whole vectors.
.route <- function(z, nr, nc, dx, dy) {
  n <- length(z)
  ok <- is.finite(z)
  best <- numeric(n)
  to <- integer(n)
  edge <- logical(n)
  dist <- sqrt((.d8[, 1] * dy)^2 + (.d8[, 2] * dx)^2)
  for (k in 1:8) {
    nb <- .neighbour(nr, nc, k)
    open <- is.na(nb) | !ok[nb]
    edge <- edge | open
    s <- (z - z[nb]) / dist[k]
    hit <- which(!open & ok & s > best)
    best[hit] <- s[hit]
    to[hit] <- nb[hit]
  }
  edge <- edge & ok
  id <- seq_len(n)
  self <- ok & to == 0L
  recv <- ifelse(self, id, to)
  recv[!ok] <- NA_integer_

  # Label each cell with the hollow it drains to.
  pit <- recv
  repeat {
    up <- pit[pit]
    if (identical(up, pit)) break
    pit <- up
  }
  pits <- which(self)
  basin <- match(pit, pits)
  nb_out <- length(pits) + 1L

  # Lowest link between each pair of basins, and from basins to the outside.
  from <- to2 <- integer()
  w <- numeric()
  for (k in 5:8) {
    nb <- .neighbour(nr, nc, k)
    i <- which(ok & !is.na(nb))
    i <- i[ok[nb[i]] & basin[i] != basin[nb[i]]]
    from <- c(from, i)
    to2 <- c(to2, nb[i])
    w <- c(w, pmax(z[i], z[nb[i]]))
  }
  e <- which(edge)
  a <- c(basin[from], basin[e])
  b <- c(basin[to2], rep(nb_out, length(e)))
  from <- c(from, e)
  to2 <- c(to2, rep(0L, length(e)))
  w <- c(w, z[e])
  o <- order(w)
  key <- pmin(a, b)[o] * (nb_out + 1) + pmax(a, b)[o]
  o <- o[!duplicated(key)]
  a <- a[o]
  b <- b[o]
  w <- w[o]
  from <- from[o]
  to2 <- to2[o]

  # Minimum spanning tree.
  parent <- seq_len(nb_out)
  keep <- logical(length(a))
  left <- nb_out - 1L
  for (i in seq_along(a)) {
    x <- a[i]
    while (parent[x] != x) x <- parent[x] <- parent[parent[x]]
    y <- b[i]
    while (parent[y] != y) y <- parent[y] <- parent[parent[y]]
    if (x != y) {
      parent[x] <- y
      keep[i] <- TRUE
      left <- left - 1L
      if (left == 0L) break
    }
  }
  a <- a[keep]
  b <- b[keep]
  w <- w[keep]
  from <- from[keep]
  to2 <- to2[keep]

  # Orient the tree from the outside inwards.
  ends <- c(a, b)
  other <- c(b, a)
  leave <- c(from, to2)
  enter <- c(to2, from)
  ww <- c(w, w)
  o <- order(ends)
  first <- c(match(seq_len(nb_out), ends[o]), length(o) + 1L)
  count <- tabulate(ends, nb_out)
  level <- rep(NA_real_, nb_out)
  level[nb_out] <- -Inf
  exit_cell <- exit_to <- integer(nb_out)
  front <- nb_out
  while (length(front)) {
    front <- front[count[front] > 0L]
    if (!length(front)) break
    e <- o[sequence(count[front], first[front])]
    e <- e[is.na(level[other[e]])]
    child <- other[e]
    level[child] <- pmax(level[ends[e]], ww[e])
    exit_cell[child] <- enter[e]
    exit_to[child] <- leave[e]
    front <- child
  }

  # Turn round the path from each rim cell down to its hollow.
  for (i in seq_along(pits)) {
    prev <- exit_to[i]
    cur <- exit_cell[i]
    stop_at <- pits[i]
    repeat {
      nxt <- recv[cur]
      recv[cur] <- prev
      if (cur == stop_at) break
      prev <- cur
      cur <- nxt
    }
  }
  list(to = recv, filled = pmax(z, level[basin]), edge = edge)
}

# TRUE for each cell whose path passes through a marked cell.
.reaches <- function(to, mark) {
  out <- is.na(to) | to == 0L
  jump <- to
  jump[out] <- which(out)
  mark <- mark %in% TRUE
  repeat {
    mark2 <- mark | mark[jump]
    jump2 <- jump[jump]
    if (identical(jump2, jump) && identical(mark2, mark)) return(mark)
    mark <- mark2
    jump <- jump2
  }
}

#' Remove hollows from an elevation model
#'
#' Prepares terrain so that every cell drains off the grid. This is meant for
#' tracing flow. Do not measure storage on the result: filling removes the very
#' hollows that hold water, and breaching cuts through the ground.
#'
#' @inheritParams dam_model
#' @inheritParams stage_storage
#' @param method `"fill"` raises hollows to their lowest rim. `"breach"` cuts the
#'   cheapest channel out of each hollow, which suits road embankments with
#'   missing culverts, and needs `engine = "whitebox"`.
#' @param breach_distance Longest channel to cut, in map units, before a hollow
#'   is filled instead. The default is 50 cells.
#' @details
#' With `engine = "whitebox"`, filling follows Wang and Liu (2006) and breaching the
#' least-cost approach of Lindsay and Dhun (2015).
#' @references
#' Wang, L. and Liu, H. (2006). An efficient method for identifying and filling surface
#' depressions in digital elevation models for hydrologic analysis and modelling.
#' *International Journal of Geographical Information Science*, 20(2), 193-213.
#' \doi{10.1080/13658810500433453}
#'
#' Lindsay, J.B. and Dhun, K. (2015). Modelling surface drainage patterns in altered
#' landscapes using LiDAR. *International Journal of Geographical Information Science*,
#' 29(3), 397-411. \doi{10.1080/13658816.2014.975715}
#' @return A [terra::SpatRaster] in the elevation unit of `dem`.
#' @examples
#' v <- example_valley()
#' filled <- condition_dem(v$dem)
#' terra::global(filled - v$dem, "max")
#' @export
condition_dem <- function(dem, method = c("fill", "breach"), engine = NULL,
                          breach_distance = NULL, max_cells = 2e7) {
  method <- match.arg(method)
  engine <- .engine(engine)
  r <- .read_dem(dem, max_cells)
  if (engine == "whitebox") return(.wbt_condition(r, method, breach_distance))
  if (method == "breach")
    stop("Breaching needs engine = \"whitebox\". The native engine can fill.",
         call. = FALSE)
  out <- terra::rast(r)
  terra::values(out) <- .route(terra::values(r, mat = FALSE), nrow(r), ncol(r),
                               terra::res(r)[1], terra::res(r)[2])$filled
  names(out) <- names(r)
  out
}

# Cells draining through each cell, itself included, and whether any of them
# lies on the edge of the data.
.accumulate <- function(to, edge) {
  n <- length(to)
  out <- is.na(to) | to == 0L
  jump <- to
  jump[out] <- which(out)
  hops <- as.integer(!out)
  repeat {
    more <- hops[jump]
    if (!any(more > 0L)) break
    hops <- hops + more
    jump <- jump[jump]
  }
  o <- which(!out)
  o <- o[order(hops[o], decreasing = TRUE, method = "radix")]
  cells <- as.numeric(!is.na(to))
  cut <- edge
  for (i in o) {
    j <- to[i]
    cells[j] <- cells[j] + cells[i]
    if (cut[i]) cut[j] <- TRUE
  }
  list(cells = cells, cut = cut)
}

#' Trace drainage across a whole elevation model
#'
#' Works out where every cell drains, once, so that the result can be reused for
#' many dams on the same terrain with [dam_catchment()] and [find_dam_sites()].
#'
#' @inheritParams dam_model
#' @inheritParams condition_dem
#' @return An object of class `flow_network`. `area_m2` is a
#'   [terra::SpatRaster] of the area draining through each cell.
#' @examples
#' v <- example_valley()
#' f <- flow_network(v$dem)
#' f
#' m <- dam_model(v$dem, v$dam, v$upstream)
#' suppressWarnings(dam_catchment(m, flow = f))
#' @export
flow_network <- function(dem, z_unit = "m", culverts = NULL, engine = NULL,
                         method = c("fill", "breach"), breach_distance = NULL,
                         max_cells = 2e7) {
  r <- .read_dem(dem, max_cells)
  z <- terra::values(r, mat = FALSE) * .z_factor(z_unit)
  .network(r, z, .as_gates(culverts, r, z), .engine(engine), match.arg(method),
           breach_distance)
}

.network <- function(r, z, gates, engine, method, breach_distance) {
  if (method == "breach" && engine == "native")
    stop("Breaching needs engine = \"whitebox\".", call. = FALSE)
  z <- .burn_gates(r, z, gates)
  if (engine == "native") {
    f <- .route(z, nrow(r), ncol(r), terra::res(r)[1], terra::res(r)[2])
  } else {
    d <- terra::rast(r)
    terra::values(d) <- z
    f <- .wbt_route(d, method, breach_distance)
  }
  a <- .accumulate(f$to, f$edge)
  area <- terra::rast(r)
  terra::values(area) <- ifelse(is.na(f$to), NA, a$cells * .cell_area(r))
  names(area) <- "area_m2"
  structure(list(area_m2 = area, to = f$to, edge = f$edge, cut = a$cut, gates = gates,
                 engine = engine, method = method), class = "flow_network")
}

#' @export
print.flow_network <- function(x, ...) {
  top <- max(terra::values(x$area_m2), na.rm = TRUE)
  cat("<flow_network>\n  Grid:              ", nrow(x$area_m2), " rows, ",
      ncol(x$area_m2), " columns\n  Largest drainage:  ",
      formatC(top / 1e4, format = "f", digits = 2, big.mark = ","), " ha\n  Engine:            ",
      x$engine, "\n", sep = "")
  invisible(x)
}

#' Area draining to a dam
#'
#' Traces the steepest path from every cell and keeps those whose water crosses
#' the dam from the upstream side. Use it to get the right area for
#' [storm_runoff()], because the drainage area changes when a dam moves.
#'
#' @details
#' Only surface shape is considered, plus any culverts given to [dam_model()].
#' Other pipes, pumps and drains that move water across a divide are not seen.
#' The dam itself does not divert flow.
#'
#' If the area reaches the edge of `dem`, more land may drain in from outside.
#' The result is then a minimum, `complete` is `FALSE` and a warning is given.
#'
#' With the native engine each hollow empties over its lowest rim. With
#' 'WhiteboxTools', terrain is first conditioned using `method`, then its D8
#' flow pointer is traced. The two can choose different routes across flat or
#' hollow ground.
#'
#' @inheritParams stage_storage
#' @inheritParams condition_dem
#' @param flow Optional result of [flow_network()] for the same elevation model,
#'   to save repeating the work. `engine`, `method` and `breach_distance` are
#'   then ignored, and the network must have been built with the same culverts.
#' @references Cordonnier, G., Bovy, B. and Braun, J. (2019). A versatile, linear
#'   complexity algorithm for flow routing in topographies with depressions.
#'   *Earth Surface Dynamics*, 7, 549-562. \doi{10.5194/esurf-7-549-2019}
#' @return A list of class `dam_catchment`: `area_m2`, `complete`, `outline` (a
#'   polygon as [terra::SpatVector]) and `engine`.
#' @examples
#' v <- example_valley()
#' m <- dam_model(v$dem, v$dam, v$upstream)
#' a <- suppressWarnings(dam_catchment(m))
#' a
#' storm_runoff(a$area_m2, 4, 0.6, area_unit = "m2")
#' @export
dam_catchment <- function(model, engine = NULL, method = c("fill", "breach"),
                          breach_distance = NULL, flow = NULL) {
  .check_model(model)
  method <- match.arg(method)
  r <- model$dem
  if (is.null(flow)) {
    engine <- .engine(engine)
    z <- terra::values(r, mat = FALSE) * .z_factor(model$z_unit)
    flow <- .network(r, z, model$gates, engine, method, breach_distance)
  } else {
    if (!inherits(flow, "flow_network"))
      stop("`flow` must come from flow_network().", call. = FALSE)
    if (!isTRUE(terra::compareGeom(flow$area_m2, r, stopOnError = FALSE)))
      stop("`flow` was made for a different elevation model.", call. = FALSE)
    if (!identical(flow$gates, model$gates))
      stop("`flow` and `model` use different culverts.", call. = FALSE)
  }
  to <- flow$to
  nc <- ncol(r)
  g <- .grid_line(r, model$dam)
  # Only steps that start near the dam can cross it.
  reach <- 2
  cols <- seq(max(1, floor(min(g[, 1])) - reach), min(nc, ceiling(max(g[, 1])) + reach))
  rows <- seq(max(1, floor(min(g[, 2])) - reach), min(nrow(r), ceiling(max(g[, 2])) + reach))
  i <- c(outer(cols, (rows - 1) * nc, "+"))
  i <- i[!is.na(to[i]) & to[i] > 0L]
  hit <- .crossings(.cell_rc(i, nc), .cell_rc(to[i], nc), g, model$side) > 0
  mark <- logical(length(to))
  mark[i[hit]] <- TRUE
  if (!any(mark)) stop("No flow path crosses this dam from the upstream side.",
                       call. = FALSE)
  inside <- .reaches(to, mark)
  complete <- !any(inside & flow$edge)
  if (!complete)
    warning("The drainage area reaches the edge of `dem`, so it is a minimum. ",
            "Use an elevation model that covers the whole catchment.", call. = FALSE)
  shape <- terra::rast(r)
  terra::values(shape) <- ifelse(inside, 1L, NA_integer_)
  names(shape) <- "catchment"
  outline <- terra::as.polygons(shape)
  area <- sum(inside) * model$cell_area
  terra::values(outline) <- data.frame(area_m2 = area, complete = complete)
  structure(list(area_m2 = area, complete = complete, outline = outline,
                 engine = flow$engine), class = "dam_catchment")
}

#' @export
print.dam_catchment <- function(x, ...) {
  n <- function(v) formatC(v, format = "f", digits = 2, big.mark = ",")
  cat("<dam_catchment>\n  Area:   ", n(x$area_m2 / 1e4), " ha (",
      n(convert_units(x$area_m2, "m2", "acre")), " acres)",
      if (!x$complete) ", at least", "\n  Engine: ", x$engine, "\n", sep = "")
  invisible(x)
}
