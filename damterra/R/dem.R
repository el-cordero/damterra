.z_factor <- function(unit) {
  if (!is.character(unit) || length(unit) != 1L || !unit %in% c("m", "ft", "us-ft"))
    stop("`z_unit` must be \"m\", \"ft\" or \"us-ft\".", call. = FALSE)
  .unit_table$length[[unit]]
}

# Validate an elevation model. Values are read into memory later, so very
# large grids are refused with advice instead of exhausting the session.
.read_dem <- function(x, max_cells = 2e7) {
  if (is.character(x) && length(x) == 1L) {
    if (!file.exists(x)) stop("File not found: ", x, call. = FALSE)
    x <- terra::rast(x)
  }
  if (!inherits(x, "SpatRaster"))
    stop("`dem` must be a terra SpatRaster or a path to a raster file.", call. = FALSE)
  if (terra::nlyr(x) != 1L) stop("`dem` must have one layer.", call. = FALSE)
  crs <- terra::crs(x)
  if (!nzchar(crs) || isTRUE(terra::is.lonlat(x)) || !grepl("PROJCRS|PROJCS", crs))
    stop("`dem` needs a projected coordinate system. Reproject longitude and ",
         "latitude data first, for example with terra::project().", call. = FALSE)
  if (min(dim(x)[1:2]) < 5L)
    stop("`dem` is too small. Include terrain on every side of the dam.", call. = FALSE)
  if (terra::ncell(x) > max_cells)
    stop("`dem` has ", format(terra::ncell(x), big.mark = ","),
         " cells. Crop it to the study area with a buffer, or raise `max_cells`.",
         call. = FALSE)
  x
}

.cell_area <- function(r) prod(terra::res(r)) * terra::linearUnits(r)^2

.as_line <- function(x, r, name = "dam") {
  if (inherits(x, c("sf", "sfc"))) x <- terra::vect(x)
  if (inherits(x, "SpatVector")) {
    if (nrow(x) != 1L || terra::geomtype(x) != "lines")
      stop("`", name, "` must hold exactly one line.", call. = FALSE)
    if (nzchar(terra::crs(x)) && !terra::same.crs(x, r)) x <- terra::project(x, terra::crs(r))
    if (length(unique(terra::geom(x)[, "part"])) > 1L)
      stop("`", name, "` must be one unbroken line.", call. = FALSE)
    x <- unname(terra::crds(x))
  }
  if (is.data.frame(x)) x <- as.matrix(x)
  if (!is.matrix(x) || !is.numeric(x) || ncol(x) != 2L || any(!is.finite(x)))
    stop("`", name, "` must be a two-column matrix of x and y, or a line layer.", call. = FALSE)
  if (nrow(x) > 1L) x <- x[c(TRUE, rowSums(abs(diff(x))) > 0), , drop = FALSE]
  if (nrow(x) < 2L) stop("`", name, "` needs at least two different points.", call. = FALSE)
  unname(x)
}

.as_point <- function(x, r) {
  if (inherits(x, c("sf", "sfc"))) x <- terra::vect(x)
  if (inherits(x, "SpatVector")) {
    if (nrow(x) != 1L || terra::geomtype(x) != "points")
      stop("`upstream` must be exactly one point.", call. = FALSE)
    if (nzchar(terra::crs(x)) && !terra::same.crs(x, r)) x <- terra::project(x, terra::crs(r))
    x <- terra::crds(x)
  }
  x <- as.numeric(unlist(x))
  if (length(x) != 2L || any(!is.finite(x)))
    stop("`upstream` must be one x and y coordinate, or a point layer.", call. = FALSE)
  x
}
