values_of <- function(r) terra::values(r, mat = FALSE)

grid_from <- function(z, res = 1, crs = "EPSG:32611") {
  r <- terra::rast(nrows = nrow(z), ncols = ncol(z), xmin = 0, xmax = ncol(z) * res,
                   ymin = 0, ymax = nrow(z) * res, crs = crs)
  terra::values(r) <- c(t(z))
  r
}

# Flat 3 x 3 m basin with its bed at 1 m and walls at 11 m, open to the east.
# The dam runs along a cell edge, so every answer can be worked out by hand.
box <- function() {
  z <- matrix(11, 9, 9)
  z[4:6, 4:6] <- 1
  z[5, 7:9] <- 0
  z
}
box_dam <- rbind(c(6, 1.5), c(6, 7.5))
box_up <- c(4.5, 4.5)

# Straight valley rising along its axis at `bed`, with V-shaped sides rising at
# `side`. A dam across it holding water of depth d has these exact values:
#   volume = d^3 / (3 * side * bed),  area = d^2 / (side * bed)
v_valley <- function(res, d, bed, side, turn = 0, len = 1.3) {
  reach <- d / bed * len
  half <- d / side * len
  pad <- 6 * res
  size <- max(reach, 2 * half) + 2 * pad
  n <- ceiling(2 * size / res)
  r <- terra::rast(nrows = n, ncols = n, xmin = -size, xmax = size, ymin = -size,
                   ymax = size, crs = "EPSG:32611")
  xy <- terra::xyFromCell(r, seq_len(terra::ncell(r)))
  along <- xy[, 1] * cos(turn) + xy[, 2] * sin(turn)
  across <- -xy[, 1] * sin(turn) + xy[, 2] * cos(turn)
  terra::values(r) <- 100 + bed * along + side * abs(across)
  end <- half * c(-sin(turn), cos(turn))
  list(dem = r, dam = rbind(end, -end), upstream = reach / 3 * c(cos(turn), sin(turn)),
       level = 100 + d, volume = d^3 / (3 * side * bed), area = d^2 / (side * bed))
}

# Textbook priority flood, used as a slow reference for filling hollows.
fill_reference <- function(z) {
  nr <- nrow(z)
  nc <- ncol(z)
  level <- matrix(Inf, nr, nc)
  done <- matrix(FALSE, nr, nc)
  edge <- row(z) %in% c(1, nr) | col(z) %in% c(1, nc)
  level[edge] <- z[edge]
  for (step in seq_along(z)) {
    k <- which.min(ifelse(done, Inf, level))
    done[k] <- TRUE
    i <- (k - 1) %% nr + 1
    j <- (k - 1) %/% nr + 1
    for (a in max(1, i - 1):min(nr, i + 1)) for (b in max(1, j - 1):min(nc, j + 1))
      if (!done[a, b]) level[a, b] <- min(level[a, b], max(z[a, b], level[k]))
  }
  level
}

open_pdf <- function() {
  f <- tempfile(fileext = ".pdf")
  grDevices::pdf(f)
  f
}
