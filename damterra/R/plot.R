# One set of colours for every figure: neutral ground, blue water, one accent for dams.
.ink <- list(text = "#15242C", quiet = "#5B6B75", line = "#D4DCE0", water = "#0B5F8A",
             pale = "#CFE4EF", dam = "#D2450E", ground = "#E6E1D6", edge = "#7C6F58",
             depth = c("#C5E2F0", "#7FBCDB", "#3A8DBD", "#155F92", "#0B3C63"))

.theme <- function(...) {
  graphics::par(..., bg = "white", fg = .ink$text, col.axis = .ink$quiet, col.lab = .ink$quiet,
                col.main = .ink$text, las = 1, tcl = 0, mgp = c(2.2, 0.45, 0), cex.axis = 0.8,
                cex.lab = 0.82, family = "sans", xpd = FALSE)
}

# Empty panel with light gridlines, quiet labels and a title at the left.
.frame <- function(x, y, xlab, ylab, main = NULL, grid = TRUE, ylabels = TRUE) {
  if (diff(x) == 0) x <- x + c(-1, 1) * max(1e-6, abs(x[1])) * 0.05
  if (diff(y) == 0) y <- y + c(-1, 1) * max(1e-6, abs(y[1])) * 0.05
  graphics::plot.new()
  graphics::plot.window(x, y, xaxs = "i", yaxs = "i")
  xt <- graphics::axTicks(1)
  yt <- graphics::axTicks(2)
  u <- graphics::par("usr")
  if (grid && ylabels) graphics::segments(u[1], yt, u[2], yt, col = .ink$line, lwd = 0.8)
  graphics::axis(1, xt, format(xt, big.mark = ",", trim = TRUE), lwd = 0)
  if (ylabels) graphics::axis(2, yt, format(yt, big.mark = ",", trim = TRUE), lwd = 0)
  graphics::segments(u[1], u[3], u[2], u[3], col = .ink$quiet, lwd = 1, xpd = NA)
  graphics::title(xlab = xlab, line = 1.9)
  graphics::title(ylab = ylab, line = 2.7)
  if (!is.null(main))
    graphics::title(main = main, adj = 0, font.main = 2, cex.main = 0.95, line = 0.7)
}

#' Plot a dam and its reservoir
#'
#' @param x A model from [dam_model()].
#' @param level_m Water level to draw, in metres. The default is the highest
#'   usable level.
#' @param type `"map"` for the reservoir on shaded terrain with contours, `"section"` for
#'   the valley cross-section along the dam, `"profile"` for the long section up the
#'   valley, or `"curve"` for storage against water level.
#' @param design Dam from [dam_design()] to draw in the sections and as a footprint on the
#'   map, or `NULL` to leave it out.
#' @param units `"metric"` or `"us"`.
#' @param ... Not used.
#' @return `x`, invisibly.
#' @examples
#' v <- example_valley()
#' m <- dam_model(v$dem, v$dam, v$upstream)
#' plot(m, 112)
#' plot(m, 112, type = "section", design = dam_design())
#' plot(m, 112, type = "profile", design = dam_design())
#' plot(m, 112, type = "curve", units = "us")
#' @export
plot.dam_model <- function(x, level_m = x$limit_m,
                           type = c("map", "section", "profile", "curve"), design = NULL,
                           units = c("metric", "us"), ...) {
  type <- match.arg(type)
  us <- match.arg(units) == "us"
  if (!is.null(design)) .check_design(design)
  given <- design
  if (!is.null(design) && type != "curve") design <- .settle(design, x)
  now <- .check_level(x, level_m)
  f <- if (us) 1 / 0.3048 else 1
  len <- if (us) "ft" else "m"
  if (type == "map") {
    .plot_map(x, level_m, us, design = given)
    return(invisible(x))
  }
  old <- .theme(mar = c(3.4, 4.2, 2.2, 1.2))
  on.exit(graphics::par(old))
  crest <- if (!is.null(design)) .crest(design, level_m)
  if (type == "section") {
    p <- x$profile
    y <- range(p$ground_m, level_m, crest)
    y <- y + c(-0.08, 0.1) * diff(y)
    .frame(range(p$distance_m) * f, y * f, paste0("Distance along dam axis (", len, ")"),
           paste0("Elevation (", len, ")"), "Valley cross-section at the dam axis")
    wet <- x$contact[x$contact$level < level_m, ]
    if (nrow(wet))
      graphics::rect(wet$from * f, y[1] * f, wet$to * f, level_m * f, col = .ink$pale, border = NA)
    if (!is.null(crest)) {
      graphics::segments(p$distance_m[1] * f, crest * f, max(p$distance_m) * f, crest * f,
                         col = .ink$dam, lwd = 2)
      deep <- p$distance_m[which.min(p$ground_m)]
      graphics::text(deep * f, crest * f, "Crest", pos = 3, offset = 0.3, cex = 0.75, col = .ink$dam)
    }
    .draw_ground(p$distance_m * f, p$ground_m * f, y[1] * f)
    graphics::segments(wet$from * f, level_m * f, wet$to * f, level_m * f, col = .ink$water, lwd = 2)
  } else if (type == "profile") {
    p <- valley_profile(x, level_m)
    top <- max(level_m, crest)
    deep <- if (is.null(design)) 0 else design$embedment_m
    y <- range(p$ground_m, top, p$ground_m[1] - deep)
    y <- y + c(-0.08, 0.12) * diff(y)
    wide <- if (is.null(design)) 0 else -min(.section_line(design, crest - x$base_m)[, 1])
    span <- c(-max(1.15 * wide, 0.04 * max(p$distance_m)), max(p$distance_m) * 1.02)
    .frame(span * f, y * f, paste0("Distance upstream of dam axis (", len, ")"),
           paste0("Elevation (", len, ")"), "Reservoir long section")
    d <- p$distance_m
    wet <- p$ground_m < level_m
    graphics::polygon(c(d[wet], rev(d[wet])) * f, c(p$ground_m[wet], rep(level_m, sum(wet))) * f,
                      col = .ink$pale, border = NA)
    base <- p$ground_m[1]
    thin <- !is.null(design) && .thin_wall(design) && design$crest_width_m < 0.01 * diff(span)
    if (!is.null(design) && !thin) {
      e <- .section_line(design, crest - base)
      graphics::polygon(e[, 1] * f, (crest - e[, 2]) * f,
                        col = "#EBC4B3", border = .ink$dam, lwd = 1.5)
    } else {
      graphics::segments(0, base * f, 0, (if (thin) crest else level_m) * f, col = .ink$dam, lwd = 3)
    }
    from <- if (is.null(design)) 0 else max(.face_line(design, TRUE, crest - level_m)[, 1])
    graphics::segments(from * f, level_m * f, max(d[wet]) * f, level_m * f, col = .ink$water, lwd = 2)
    .draw_ground(c(span[1], d) * f, c(base, p$ground_m) * f, y[1] * f)
    # The part below ground, drawn over it.
    if (deep > 0) {
      w <- if (thin) 0 else design$crest_width_m / 2
      left <- if (thin) w else -min(.section_line(design, crest - base)[, 1])
      right <- if (thin) w else max(.section_line(design, crest - base)[, 1])
      if (thin) graphics::segments(0, base * f, 0, (base - deep) * f, col = .ink$dam, lwd = 3) else
        graphics::rect(-left * f, (base - deep) * f, right * f, base * f, col = "#EBC4B3", border = .ink$dam)
    }
  } else {
    s <- x$steps
    lower <- ((s$level - x$base_m) * s$cells - s$ground) * x$cell_area
    k <- if (us) 1 / convert_units(1, "acre-ft", "m3") else 1 / 1000
    vol <- c(rbind(lower, s$volume)) * k
    h <- c(rbind(s$level, s$top)) * f
    .frame(c(0, max(vol) * 1.04), range(h) + c(0, 0.05) * diff(range(h)),
           if (us) "Storage (acre-ft)" else "Storage (thousand m\u00b3)",
           paste0("Water surface elevation (", len, ")"), "Elevation-storage curve")
    graphics::lines(vol, h, lwd = 2.2, col = .ink$water)
    graphics::segments(0, level_m * f, now$volume_m3 * k, level_m * f, col = .ink$dam, lty = 2)
    graphics::points(now$volume_m3 * k, level_m * f, pch = 21, bg = "white", col = .ink$dam,
                     lwd = 2, cex = 1.3)
  }
  invisible(x)
}

.draw_ground <- function(x, y, base) {
  graphics::polygon(c(x[1], x, x[length(x)]), c(base, y, base), col = .ink$ground, border = NA)
  graphics::lines(x, y, col = .ink$edge, lwd = 1.6)
}

# Part of the terrain to show: the dam and pool with a margin. With `aspect` (width over
# height), more terrain is shown on the short side, as far as there is any.
.map_view <- function(x, level_m, aspect = NULL) {
  r <- x$dem
  xy <- rbind(x$dam, terra::xyFromCell(r, x$cell[x$level < level_m]))
  pad <- 0.18 * max(diff(range(xy[, 1])), diff(range(xy[, 2])))
  box <- c(range(xy[, 1]) + c(-pad, pad), range(xy[, 2]) + c(-pad, pad))
  if (!is.null(aspect)) {
    e <- as.vector(terra::ext(r))
    grow <- function(a, want, lim) {
      a <- a + c(-1, 1) * max(0, want - diff(a)) / 2
      a <- a + max(0, lim[1] - a[1]) - max(0, a[2] - lim[2])
      c(max(a[1], lim[1]), min(a[2], lim[2]))
    }
    box[1:2] <- grow(box[1:2], aspect * diff(box[3:4]), e[1:2])
    box[3:4] <- grow(box[3:4], diff(box[1:2]) / aspect, e[3:4])
  }
  terra::intersect(terra::ext(r), terra::ext(box))
}

# Reservoir map with legend, scale bar and north arrow, framed on the dam and pool.
.plot_map <- function(x, level_m, us = FALSE, title = TRUE, aspect = NULL, edge = 0.8,
                      design = NULL) {
  r <- x$dem
  d <- pool_depth(x, level_m)
  wet <- any(x$level < level_m)
  view <- .map_view(x, level_m, aspect)
  r <- terra::crop(r, view, snap = "out")
  f <- if (us) 1 / 0.3048 else 1
  unit <- if (us) "ft" else "m"
  .plot_terrain(r, .z_factor(x$z_unit) * f,
                if (title) sprintf("Reservoir at water surface elevation %s %s",
                                   format(round(level_m * f, 1), nsmall = 1), unit), right = 4.6, edge = edge)
  if (wet) {
    d <- terra::crop(d, view, snap = "out") * f
    k <- max(1, ceiling(max(dim(d)[1:2]) / 1200))
    if (k > 1) d <- terra::aggregate(d, k, fun = "max", na.rm = TRUE)
    v <- terra::values(d, mat = FALSE)
    top <- max(v, na.rm = TRUE)
    ramp <- grDevices::colorRampPalette(.ink$depth)(100)
    col <- ramp[pmin(100, pmax(1, ceiling(100 * v / top)))]
    .draw_grid(d, col)
    .depth_key(top, ramp, unit)
  }
  if (!is.null(design)) {
    f <- tryCatch(dam_footprint(x, level_m, design), error = function(e) NULL)
    if (!is.null(f)) {
      g <- terra::geom(f)
      for (k in split(seq_len(nrow(g)), paste(g[, "geom"], g[, "part"], g[, "hole"])))
        graphics::polygon(g[k, "x"], g[k, "y"], border = .ink$dam, lwd = 1.2,
                          col = if (!g[k[1], "hole"]) "#EBC4B3E0" else NA)
    }
  }
  graphics::lines(x$dam, col = "white", lwd = 7)
  graphics::lines(x$dam, col = .ink$dam, lwd = 3.5)
  if (length(x$gates)) {
    g <- terra::xyFromCell(x$dem, c(t(x$gates)))
    odd <- seq(1, nrow(g), 2)
    graphics::segments(g[odd, 1], g[odd, 2], g[odd + 1, 1], g[odd + 1, 2], lwd = 3, col = .ink$text)
  }
  .plot_scale(r, us)
}

.draw_grid <- function(r, col, smooth = FALSE) {
  e <- as.vector(terra::ext(r))
  graphics::rasterImage(grDevices::as.raster(matrix(col, nrow(r), byrow = TRUE)),
                        e[1], e[3], e[2], e[4], interpolate = smooth)
}

.depth_key <- function(top, ramp, unit) {
  u <- graphics::par("usr")
  w <- diff(u[1:2])
  h <- diff(u[3:4])
  x <- u[2] + c(0.03, 0.055) * w
  y <- u[3] + c(0.06, 0.6) * h
  graphics::rasterImage(grDevices::as.raster(matrix(rev(ramp), ncol = 1)), x[1], y[1], x[2], y[2],
                        interpolate = TRUE, xpd = NA)
  t <- pretty(c(0, top), 5)
  t <- t[t <= top]
  at <- y[1] + t / top * diff(y)
  graphics::segments(x[1], at, x[2], at, col = "white", lwd = 0.8, xpd = NA)
  graphics::text(x[2] + 0.015 * w, at, t, adj = c(0, 0.5), cex = 0.72, col = .ink$quiet, xpd = NA)
  graphics::text(x[1], y[2] + 0.045 * h, paste0("Depth (", unit, ")"), adj = c(0, 0), cex = 0.74,
                 col = .ink$text, xpd = NA)
}

# Shaded relief with contours, thinned to a sensible size for a screen. Drawn here
# and not by terra, whose versions differ in how they leave the plot region.
.plot_terrain <- function(r, factor, title, right = edge, edge = 0.8) {
  k <- max(1, ceiling(max(dim(r)[1:2]) / 1200))
  if (k > 1) r <- terra::aggregate(r, k, na.rm = TRUE)
  r <- r * factor
  names(r) <- "z"
  s <- terra::terrain(r / terra::linearUnits(r), c("slope", "aspect"), unit = "radians")
  tilt <- tan(terra::values(s[["slope"]], mat = FALSE))
  # Lift gentle terrain so that it still shows relief.
  lift <- min(8, max(1, 0.6 / max(0.02, stats::quantile(tilt, 0.9, na.rm = TRUE))))
  light <- Reduce(`+`, lapply(c(270, 315, 0), function(a)
    terra::shade(atan(tan(s[["slope"]]) * lift), s[["aspect"]], 45, a))) / 3
  l <- terra::values(light, mat = FALSE)
  q <- stats::quantile(l, c(0.02, 0.98), na.rm = TRUE)
  l <- (l - q[1]) / max(1e-9, diff(q))
  col <- grDevices::colorRampPalette(c("#A3AEB1", "#CFD5D5", "#EDEDE8", "#FCFBF8"))(100)[
    pmin(100, pmax(1, ceiling(100 * l)))]
  col[is.na(col)] <- "#E4E6E3"
  col[!is.finite(terra::values(r, mat = FALSE))] <- NA
  graphics::par(mar = c(edge, edge, if (is.null(title)) edge else 2.4, right), bg = "white",
                fg = .ink$text)
  e <- as.vector(terra::ext(r))
  graphics::plot.new()
  # Fit the region to the terrain, so that keys sit beside it.
  pin <- graphics::par("pin")
  ratio <- (e[2] - e[1]) / (e[4] - e[3])
  mai <- graphics::par("mai")
  fin <- graphics::par("fin")
  w <- min(pin[1], pin[2] * ratio)
  h <- w / ratio
  graphics::par(plt = c(mai[2] / fin[1], (mai[2] + w) / fin[1], 1 - (mai[3] + h) / fin[2],
                        1 - mai[3] / fin[2]))
  graphics::plot.window(e[1:2], e[3:4], xaxs = "i", yaxs = "i")
  .draw_grid(r, col, smooth = TRUE)
  if (!is.null(title))
    graphics::mtext(title, side = 3, line = 0.6, adj = 0, font = 2, cex = 0.95 * graphics::par("cex"),
                    col = .ink$text)
  g <- r
  if (terra::ncell(g) > 2e5) g <- terra::aggregate(g, ceiling(sqrt(terra::ncell(g) / 2e5)), na.rm = TRUE)
  m <- terra::as.matrix(g, wide = TRUE)
  graphics::contour(terra::xFromCol(g, seq_len(ncol(g))), rev(terra::yFromRow(g, seq_len(nrow(g)))),
                    t(m[rev(seq_len(nrow(g))), ]), add = TRUE, col = "#6B5F4B66", nlevels = 14,
                    labcex = 0.5, lwd = 0.7)
}

.plot_scale <- function(r, us = FALSE) {
  scale <- terra::linearUnits(r) / (if (us) 0.3048 else 1)
  u <- graphics::par("usr")
  third <- diff(u[1:2]) * scale / 4
  sizes <- c(1, 2, 5) * 10^rep(-3:6, each = 3)
  bar <- max(sizes[sizes <= third]) / scale
  w <- diff(u[1:2])
  h <- diff(u[3:4])
  x <- u[2] - 0.03 * w - bar
  y <- u[3] + 0.035 * h
  graphics::rect(x - 0.012 * w, y - 0.022 * h, x + bar + 0.012 * w, y + 0.06 * h, col = "#FFFFFFD9",
                 border = NA)
  graphics::rect(x, y, x + bar / 2, y + 0.011 * h, col = .ink$text, border = .ink$text, lwd = 0.8)
  graphics::rect(x + bar / 2, y, x + bar, y + 0.011 * h, col = "white", border = .ink$text, lwd = 0.8)
  graphics::text(x + bar / 2, y + 0.034 * h, paste(format(round(bar * scale, 3), big.mark = ","),
                                                   if (us) "ft" else "m"), cex = 0.7, col = .ink$text)
  # North arrow. Projected grids point close to true north.
  nx <- u[2] - 0.035 * w
  ny <- u[4] - 0.13 * h
  a <- 0.012 * w
  graphics::polygon(nx + c(-a, 0, 0), ny + c(0, 0.022 * h, 0.075 * h), col = .ink$text, border = .ink$text)
  graphics::polygon(nx + c(a, 0, 0), ny + c(0, 0.022 * h, 0.075 * h), col = "white", border = .ink$text)
  graphics::text(nx, ny + 0.1 * h, "N", cex = 0.75, font = 2, col = .ink$text)
}
