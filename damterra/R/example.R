#' Synthetic example valley
#'
#' A winding valley on a 5 m grid with a dam already placed. The coordinates are
#' fictional and do not describe a real site.
#'
#' @return A list with `dem` (a [terra::SpatRaster] in metres), `dam` (two end
#'   points) and `upstream` (one point).
#' @examples
#' v <- example_valley()
#' terra::plot(v$dem)
#' lines(v$dam, lwd = 3)
#' @export
example_valley <- function() {
  r <- terra::rast(ncols = 360, nrows = 176, xmin = 500000, xmax = 501800,
                   ymin = 4000200, ymax = 4001080, crs = "EPSG:32611")
  xy <- terra::xyFromCell(r, seq_len(terra::ncell(r)))
  x <- xy[, 1] - 500000
  y <- xy[, 2] - 4000000
  mid <- 640 + 125 * sin((x - 430) / 245) + 42 * sin((x - 430) / 86)
  bank <- abs(y - mid)
  terra::values(r) <- 86 + x * 0.033 +
    (bank / 100)^1.32 * (8.5 + 2.8 * cos((x - 400) / 130)) +
    pmin(bank / 150, 1) * (3 * sin(x / 42 + y / 62) + 2 * sin(y / 29 - x / 83) +
                             1.2 * sin(y / 12 + x / 30))
  names(r) <- "elevation"
  list(dem = r, dam = rbind(c(500430, 4000475), c(500430, 4000805)),
       upstream = c(500700, 4000750))
}

#' Published test case from LOCASIN
#'
#' Two basins on real 5 m terrain in Bavaria, Germany, with the storage curves
#' that the MATLAB tool LOCASIN published for them. Use them to check damterra
#' against independent software.
#'
#' @details
#' LOCASIN treats its dam as a row of cells that hold no water. A damterra dam
#' has no thickness, so drawn through the middle of that row it holds about half
#' a row more. `wall` gives LOCASIN's dam cells. Raise them to `crest_m` to
#' compare the two on the same geometry, as in the example.
#'
#' The volumes in `curve` are LOCASIN's vertical-wall variant (`ShA_wall` in its
#' result file). LOCASIN leaves out water shallower than 0.05 m at the crest
#' level and does not test whether shallow patches are connected, which explains
#' small remaining differences.
#'
#' @param basin `1` or `2`.
#' @return A list with `dem`, `dam`, `upstream`, `crest_m`, `wall` (cell centres
#'   of the dam row) and `curve`, a data frame of `depth_m` below the crest
#'   datum, `level_m`, `area_m2` and `volume_m3`.
#' @source Test case of LOCASIN, <https://github.com/steschemacher/LOCASIN>,
#'   BSD 3-Clause License, copyright 2019 steschemacher. Terrain: Bayerische
#'   Vermessungsverwaltung.
#' @references Teschemacher, S., Bittner, D. and Disse, M. (2020). Automated
#'   location detection of retention and detention basins for water management.
#'   *Water*, 12(5), 1491. \doi{10.3390/w12051491}
#' @examples
#' b <- locasin_case(2)
#' dem <- b$dem
#' dem[terra::cellFromXY(dem, b$wall)] <- b$crest_m
#' m <- dam_model(dem, b$dam, b$upstream)
#' ours <- stage_storage(m, b$crest_m)$volume_m3
#' 100 * (ours / max(b$curve$volume_m3) - 1)
#' @export
locasin_case <- function(basin = 1) {
  if (!basin %in% 1:2 || length(basin) != 1L)
    stop("`basin` must be 1 or 2.", call. = FALSE)
  path <- function(f) system.file("extdata", "locasin", f, package = "damterra", mustWork = TRUE)
  dams <- utils::read.csv(path("dams.csv"))
  d <- dams[dams$basin == basin, ]
  wall <- utils::read.csv(path("walls.csv"))
  curve <- utils::read.csv(path("curves.csv"))
  curve <- curve[curve$basin == basin, c("depth_m", "area_m2", "volume_m3")]
  curve$level_m <- d$crest_m - max(curve$depth_m) + curve$depth_m
  rownames(curve) <- NULL
  list(dem = terra::rast(path("dem5.tif")),
       dam = rbind(c(d$x1, d$y1), c(d$x2, d$y2)),
       upstream = c(d$up_x, d$up_y), crest_m = d$crest_m,
       wall = as.matrix(wall[wall$basin == basin, c("x", "y")]),
       curve = curve[c("depth_m", "level_m", "area_m2", "volume_m3")])
}

#' All dams evaluated by LOCASIN
#'
#' The 106 dams that LOCASIN evaluated on the terrain of [locasin_case()], with the
#' area, storage and embankment fill it calculated for each. This is a much larger check
#' than the two final basins.
#'
#' @return `locasin_dams()`: a list with `dem`, and `dams`, a data frame with the
#'   position of each dam on the stream (`x`, `y`), `crest_m`, `length_m`, `area_m2`,
#'   `volume_m3` (behind a vertical wall), `net_volume_m3` (behind a sloping embankment) and
#'   `fill_m3` (3 m crest, 2:1 slopes). `locasin_dam()`: one of them as a [dam_model()], with LOCASIN's own
#'   dam cells raised to the crest.
#' @param id Row of the table to open.
#' @inherit locasin_case source references
#' @examples
#' d <- locasin_dams()$dams
#' m <- locasin_dam(10)
#' stage_storage(m, d$crest_m[10])$volume_m3 / d$volume_m3[10]
#' @export
locasin_dams <- function() {
  path <- function(f) system.file("extdata", "locasin", f, package = "damterra", mustWork = TRUE)
  list(dem = terra::rast(path("dem5.tif")), dams = utils::read.csv(path("candidates.csv")))
}

#' @rdname locasin_dams
#' @export
locasin_dam <- function(id) {
  a <- locasin_dams()
  if (length(id) != 1L || !id %in% a$dams$id)
    stop("`id` must be from 1 to ", nrow(a$dams), ".", call. = FALSE)
  crest <- a$dams$crest_m[id]
  cells <- utils::read.csv(system.file("extdata", "locasin", "candidate_cells.csv",
                                       package = "damterra", mustWork = TRUE))
  cells <- cells$cell[cells$id == id]
  dem <- a$dem
  dem[cells] <- crest
  # Straight line through the row of cells, lengthened to ground at the crest.
  p <- stats::prcomp(terra::xyFromCell(dem, cells))
  s <- range(p$x[, 1])
  line <- rbind(p$center + p$rotation[, 1] * s[1], p$center + p$rotation[, 1] * s[2])
  line <- extend_dam(dem, line, crest + 1e-6, max_extend = 100)
  suppressMessages(dam_model(dem, line))
}
