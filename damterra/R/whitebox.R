#' Check whether 'WhiteboxTools' can be used
#'
#' 'WhiteboxTools' is a separate program and is optional. Install the
#' 'whitebox' package, then run `whitebox::install_whitebox()` once to download
#' the program itself. If you already have the program, set the environment
#' variable `R_WHITEBOX_EXE_PATH` to its location.
#'
#' @references
#' Wu, Q. and Brown, A. (2025). whitebox: 'WhiteboxTools' R Frontend. R package version
#' 2.4.3. \doi{10.32614/CRAN.package.whitebox}
#'
#' Lindsay, J.B. (2016). Whitebox GAT: A case study in geomorphometric analysis.
#' *Computers & Geosciences*, 95, 75-84. \doi{10.1016/j.cageo.2016.07.003}
#' @return `TRUE` if both the package and the program are available, otherwise
#'   `FALSE`.
#' @examples
#' whitebox_ready()
#' @export
whitebox_ready <- function() {
  if (!requireNamespace("whitebox", quietly = TRUE)) return(FALSE)
  isTRUE(suppressMessages(suppressWarnings(whitebox::check_whitebox_binary(silent = TRUE))))
}

.wbt_need <- function() {
  if (!requireNamespace("whitebox", quietly = TRUE))
    stop("engine = \"whitebox\" needs the 'whitebox' package: ",
         "install.packages(\"whitebox\"), then whitebox::install_whitebox().",
         call. = FALSE)
  if (!whitebox_ready())
    stop("The WhiteboxTools program was not found. Run ",
         "whitebox::install_whitebox() once.", call. = FALSE)
}

# Write inputs, run one tool in a private folder, read its outputs. Missing data
# are given an explicit value because the tools need one.
.wbt <- function(tool, inputs, outputs, ...) {
  .wbt_need()
  dir <- tempfile("damterra_wbt_")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  dir <- normalizePath(dir, winslash = "/")
  path <- function(x) stats::setNames(as.list(paste0(dir, "/", names(x), ".tif")), names(x))
  into <- path(inputs)
  for (k in names(inputs))
    terra::writeRaster(inputs[[k]], into[[k]], datatype = "FLT8S", NAflag = -32768)
  out <- stats::setNames(paste0(dir, "/", outputs, ".tif"), outputs)
  fun <- utils::getFromNamespace(paste0("wbt_", tool), "whitebox")
  # Some releases of WhiteboxTools stop at random when their threads finish out of
  # order, so a run without output is tried again.
  for (attempt in 1:3) {
    msg <- utils::capture.output(
      ans <- try(suppressWarnings(suppressMessages(
        do.call(fun, c(into, as.list(out), list(...), list(verbose_mode = FALSE))))),
        silent = TRUE))
    if (all(file.exists(out))) break
  }
  if (!all(file.exists(out)))
    stop("WhiteboxTools could not finish `", tool, "`.\n",
         paste(utils::tail(c(as.character(ans), msg), 3), collapse = "\n"), call. = FALSE)
  lapply(out, function(f) {
    r <- terra::rast(f)
    # Hold values in memory because the folder is about to be removed.
    v <- terra::values(r, mat = FALSE)
    g <- terra::rast(inputs[[1]])
    terra::values(g) <- v
    g
  })
}

.wbt_condition <- function(r, method, breach_distance = NULL) {
  if (method == "fill") {
    out <- .wbt("fill_depressions_wang_and_liu", list(dem = r), "output", fix_flats = FALSE)$output
  } else {
    cell <- max(terra::res(r))
    if (is.null(breach_distance)) breach_distance <- 50 * cell
    .check_number(breach_distance, "breach_distance")
    out <- .wbt("breach_depressions_least_cost", list(dem = r), "output",
                dist = max(1, round(breach_distance / cell)), fill = TRUE)$output
  }
  names(out) <- names(r)
  out
}

.wbt_route <- function(r, method, breach_distance) {
  if (method == "fill") {
    z <- .wbt("fill_depressions_wang_and_liu", list(dem = r), "output", fix_flats = TRUE)$output
  } else {
    z <- .wbt_condition(r, method, breach_distance)
  }
  p <- terra::values(.wbt("d8_pointer", list(dem = z), "output")$output, mat = FALSE)
  # WhiteboxTools codes: 1 north-east, then clockwise by powers of two.
  code <- c(64, 128, 1, 32, 2, 16, 8, 4)
  nr <- nrow(r)
  nc <- ncol(r)
  ok <- is.finite(terra::values(r, mat = FALSE))
  to <- integer(length(p))
  edge <- logical(length(p))
  for (k in 1:8) {
    nb <- .neighbour(nr, nc, k)
    open <- is.na(nb) | !ok[nb]
    edge <- edge | open
    i <- which(p == code[k] & !open)
    to[i] <- nb[i]
  }
  to[!ok] <- NA_integer_
  list(to = to, edge = edge & ok)
}

# The Wang and Liu tool is used for filling because `fill_depressions` fails at
# random in WhiteboxTools 2.4.0. Build the dam into the terrain at each level and let WhiteboxTools fill it.
.wbt_pool <- function(model, level_m) {
  r <- model$dem
  nr <- nrow(r)
  nc <- ncol(r)
  z <- terra::values(r, mat = FALSE) * .z_factor(model$z_unit)
  # Wall: downstream cells touching the upstream face, corners included.
  face <- unique(model$links[, 1])
  g <- .grid_line(r, model$dam)
  a <- .cell_rc(face, nc)
  corner <- unlist(lapply(1:8, function(k) {
    b <- cbind(a[, 1] + .d8[k, 2], a[, 2] + .d8[k, 1])
    b <- b[.crossings(a, b, g, model$side) > 0, , drop = FALSE]
    (b[, 2] - 1) * nc + b[, 1]
  }))
  wall <- unique(c(model$links[, 2], corner))
  open <- .burn_gates(r, z, model$gates)
  area <- volume <- numeric(length(level_m))
  low <- logical(length(level_m))
  for (i in seq_along(level_m)) {
    h <- level_m[i]
    if (h <= model$base_m) next
    zz <- open
    zz[wall] <- pmax(zz[wall], h)
    d <- terra::rast(r)
    terra::values(d) <- zz
    f <- terra::values(.wbt("fill_depressions_wang_and_liu", list(dem = d), "output",
                            fix_flats = FALSE)$output, mat = FALSE)
    tol <- 1e-6 * max(1, abs(h))
    if (abs(f[model$seed] - h) > tol) {
      low[i] <- TRUE
      area[i] <- volume[i] <- NA_real_
      next
    }
    wet <- terra::rast(r)
    terra::values(wet) <- ifelse(zz < h & abs(f - h) <= tol, 1L, NA_integer_)
    p <- terra::values(terra::patches(wet, directions = 8), mat = FALSE)
    # Culverts were cut to let water through, but their cells stay ground.
    k <- which(p == p[model$seed] & z < h)
    area[i] <- length(k) * model$cell_area
    volume[i] <- sum(f[k] - z[k]) * model$cell_area
  }
  if (any(low))
    warning("WhiteboxTools found a corner-to-corner route round the dam at ",
            sum(low), " level(s), which are returned as NA.", call. = FALSE)
  list(area = area, volume = volume)
}

#' Score every cell as a dam site
#'
#' Runs the impoundment size index of 'WhiteboxTools', which imagines a dam of
#' up to a given length centred on each cell and reports the storage it would create. Use
#' it to find promising places, then test them with [dam_model()].
#'
#' @details
#' 'WhiteboxTools' counts dam length in cells. This function takes a real length
#' and converts it, so results do not change meaning with grid resolution. The
#' tool tries only four orientations and always builds to the greatest height
#' that the length allows, so its values are not comparable with a dam that you
#' draw or with a required volume.
#'
#' @inheritParams dam_model
#' @param dam_length Longest dam to consider, in map units.
#' @return A [terra::SpatRaster] with layers `mean_depth_m`, `max_depth_m`,
#'   `volume_m3`, `area_m2` and `dam_height_m`.
#' @examplesIf damterra::whitebox_ready()
#' v <- example_valley()
#' index <- impoundment_index(v$dem, dam_length = 200)
#' terra::plot(index$volume_m3)
#' @export
impoundment_index <- function(dem, dam_length, z_unit = "m", max_cells = 2e7) {
  r <- .read_dem(dem, max_cells)
  .check_number(dam_length, "dam_length")
  f <- .z_factor(z_unit)
  cells <- round(dam_length / mean(terra::res(r)))
  if (cells < 2) stop("`dam_length` is shorter than two cells.", call. = FALSE)
  out <- c("out_mean", "out_max", "out_volume", "out_area", "out_dam_height")
  x <- .wbt("impoundment_size_index", list(dem = r * f), out, damlength = cells)
  x <- terra::rast(unname(x))
  scale <- terra::linearUnits(r)^2
  x[[3]] <- x[[3]] * scale
  x[[4]] <- x[[4]] * scale
  names(x) <- c("mean_depth_m", "max_depth_m", "volume_m3", "area_m2", "dam_height_m")
  x
}
