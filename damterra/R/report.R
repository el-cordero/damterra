# Small helpers for a self-contained page.
.esc <- function(x) {
  x <- gsub("&", "&amp;", as.character(x), fixed = TRUE)
  gsub(">", "&gt;", gsub("<", "&lt;", x, fixed = TRUE), fixed = TRUE)
}
.sig <- function(x, d = 3) vapply(x, function(v) {
  if (!is.finite(v)) return("\u2013")
  v <- signif(v, d)
  k <- if (v == 0) 0 else max(0, d - 1 - floor(log10(abs(v))))
  formatC(v, format = "f", digits = min(k, 4), big.mark = ",")
}, "")
.fixed <- function(x, d = 1) ifelse(is.finite(x), formatC(x, format = "f", digits = d, big.mark = ","),
                                    "\u2013")

.base64 <- function(file) {
  x <- as.integer(readBin(file, "raw", file.size(file)))
  n <- length(x)
  x <- c(x, integer((3 - n %% 3) %% 3))
  a <- matrix(x, 3)
  b <- rbind(a[1, ] %/% 4, a[1, ] %% 4 * 16 + a[2, ] %/% 16, a[2, ] %% 16 * 4 + a[3, ] %/% 64,
             a[3, ] %% 64)
  out <- c(LETTERS, letters, 0:9, "+", "/")[b + 1L]
  pad <- (3 - n %% 3) %% 3
  if (pad) out[length(out) - seq_len(pad) + 1L] <- "="
  paste(out, collapse = "")
}

.html_table <- function(head, rows, on = NULL, unit = NULL) {
  th <- vapply(seq_along(head), function(i)
    paste0("<th>", .esc(head[i]), if (!is.null(unit) && nzchar(unit[i]))
      paste0("<small>", .esc(unit[i]), "</small>"), "</th>"), "")
  tr <- vapply(seq_len(nrow(rows)), function(i)
    paste0("<tr", if (i %in% on) " class=\"on\"", ">",
           paste0("<td>", vapply(rows[i, ], .esc, ""), "</td>", collapse = ""), "</tr>"), "")
  paste0("<div class=\"scroll\"><table><thead><tr>", paste(th, collapse = ""),
         "</tr></thead><tbody>", paste(tr, collapse = "\n"), "</tbody></table></div>")
}

# Chart area with gridlines and labels. Returns the scales and the drawing so far.
.svg_panel <- function(x, y, xlab, ylab, w = 640, h = 260, left = 52, bottom = 42, top = 12,
                       right = 14, alt = "") {
  sx <- function(v) round(left + (v - x[1]) / diff(x) * (w - left - right), 1)
  sy <- function(v) round(h - bottom - (v - y[1]) / diff(y) * (h - bottom - top), 1)
  tick <- function(r, n) {
    t <- pretty(r, n)
    t[t >= r[1] - 1e-9 * diff(r) & t <= r[2] + 1e-9 * diff(r)]
  }
  xt <- tick(x, max(3, round((w - left) / 95)))
  yt <- tick(y, max(3, round(h / 48)))
  lab <- function(v) format(v, big.mark = ",", trim = TRUE, scientific = FALSE)
  open <- paste0("<svg viewBox=\"0 0 ", w, " ", h, "\" role=\"img\" aria-label=\"", .esc(alt), "\">",
    paste0("<line class=\"grid\" x1=\"", left, "\" x2=\"", w - right, "\" y1=\"", sy(yt), "\" y2=\"",
           sy(yt), "\"/>", collapse = ""))
  close <- paste0(
    "<line class=\"axis\" x1=\"", left, "\" x2=\"", w - right, "\" y1=\"", h - bottom, "\" y2=\"",
    h - bottom, "\"/>",
    paste0("<text x=\"", left - 8, "\" y=\"", sy(yt) + 4, "\" text-anchor=\"end\">", lab(yt), "</text>",
           collapse = ""),
    paste0("<text x=\"", sx(xt), "\" y=\"", h - bottom + 17, "\" text-anchor=\"middle\">", lab(xt),
           "</text>", collapse = ""),
    "<text x=\"", (left + w - right) / 2, "\" y=\"", h - 6, "\" text-anchor=\"middle\">", .esc(xlab),
    "</text><text transform=\"translate(12 ", (h - bottom + top) / 2,
    ") rotate(-90)\" text-anchor=\"middle\">", .esc(ylab), "</text></svg>")
  list(x = sx, y = sy, open = open, close = close, left = left, right = w - right, base = h - bottom)
}
.svg_path <- function(x, y, class, closed = FALSE)
  paste0("<path class=\"", class, "\" d=\"M", paste(x, y, sep = ",", collapse = "L"),
         if (closed) "Z", "\"/>")

.figure <- function(svg, caption = NULL) paste0("<figure>",
  if (!is.null(caption)) paste0("<figcaption>", .esc(caption), "</figcaption>"), svg, "</figure>")

.thin_line <- function(x, y, n = 400) {
  if (length(x) <= n) return(list(x = x, y = y))
  k <- unique(round(seq(1, length(x), length.out = n)))
  list(x = x[k], y = y[k])
}

.svg_section <- function(m, level, crest, f, len, w, h) {
  p <- m$profile
  g <- .thin_line(p$distance_m * f, p$ground_m * f)
  y <- range(p$ground_m, crest) * f
  y <- y + c(-0.06, 0.1) * diff(y)
  s <- .svg_panel(range(g$x), y, paste0("Distance along dam axis (", len, ")"),
                  paste0("Elevation (", len, ")"), w, h, alt = "Valley cross-section at the dam axis")
  wet <- m$contact[m$contact$level < level, ]
  c0 <- crest * f
  below <- p$distance_m[p$ground_m < crest] * f
  paste0(s$open,
    if (nrow(wet)) paste0("<rect class=\"pool\" x=\"", s$x(wet$from * f), "\" width=\"",
      round(s$x(wet$to * f) - s$x(wet$from * f) + 0.4, 1), "\" y=\"", s$y(level * f), "\" height=\"",
      s$base - s$y(level * f), "\"/>", collapse = ""),
    if (length(below)) paste0(.svg_path(s$x(range(below)), rep(s$y(c0), 2), "dam"),
      "<text class=\"crest-text\" x=\"", s$x(mean(range(below))), "\" y=\"", s$y(max(c0, level * f)) - 6,
      "\" text-anchor=\"middle\">Crest ", .fixed(c0), " ", len, "</text>"),
    .svg_path(s$x(c(g$x[1], g$x, g$x[length(g$x)])), c(s$base, s$y(g$y), s$base), "ground", TRUE),
    if (nrow(wet)) .svg_path(s$x(range(wet$from, wet$to) * f), rep(s$y(level * f), 2), "level"),
    .svg_path(s$x(g$x), s$y(g$y), "surface"), s$close)
}

.svg_profile <- function(m, level, design, f, len, w, h) {
  p <- valley_profile(m, level)
  crest <- .crest(design, level)
  deep <- design$embedment_m
  base <- p$ground_m[1]
  half <- design$crest_width_m / 2
  body <- .section_line(design, crest - base)
  toe <- -min(body[, 1])
  far <- max(p$distance_m)
  y <- range(p$ground_m, crest, level, base - deep) * f
  y <- y + c(-0.06, 0.12) * diff(y)
  s <- .svg_panel(c(-max(1.1 * toe, 0.04 * far), far * 1.02) * f, y,
                  paste0("Distance upstream of dam axis (", len, ")"), paste0("Elevation (", len, ")"),
                  w, h, alt = "Reservoir long section")
  g <- .thin_line(c(-max(1.1 * toe, 0.04 * far), p$distance_m) * f, c(base, p$ground_m) * f)
  wet <- p$ground_m < level
  heel <- max(body[, 1])
  shore <- max(.face_line(design, TRUE, crest - level)[, 1])
  # Walls and sheets are drawn no thinner than a line.
  thin <- .thin_wall(design)
  paste0(s$open,
    if (any(wet)) .svg_path(s$x(c(p$distance_m[wet], rev(p$distance_m[wet])) * f),
      s$y(c(p$ground_m[wet], rep(level, sum(wet))) * f), "pool", TRUE),
    if (!thin) .svg_path(s$x(body[, 1] * f), s$y((crest - body[, 2]) * f), "bank", TRUE),
    if (any(wet) && max(p$distance_m[wet]) > shore)
      .svg_path(s$x(c(shore, max(p$distance_m[wet])) * f), rep(s$y(level * f), 2), "level"),
    .svg_path(s$x(c(g$x[1], g$x, g$x[length(g$x)])), c(s$base, s$y(g$y), s$base), "ground", TRUE),
    .svg_path(s$x(g$x), s$y(g$y), "surface"),
    if (deep > 0 && !thin) .svg_path(s$x(c(-toe, heel, heel, -toe) * f),
                                     s$y(c(base, base, base - deep, base - deep) * f), "bank", TRUE),
    if (thin) paste0("<rect class=\"sheet\" x=\"", s$x(0) - max(3.4, s$x(half * f) - s$x(-half * f)) / 2,
                     "\" width=\"", max(3.4, s$x(half * f) - s$x(-half * f)), "\" y=\"", s$y(crest * f),
                     "\" height=\"", s$y((base - deep) * f) - s$y(crest * f), "\"/>"),
    s$close)
}

.svg_curve <- function(x, y, at, xlab, ylab, w, h, alt, unit_y) {
  r <- range(y)
  s <- .svg_panel(c(0, max(x) * 1.04), r + c(0, 0.06) * diff(r), xlab, ylab, w, h, alt = alt)
  paste0(s$open, .svg_path(s$x(x), s$y(y), "curve"),
         .svg_path(s$x(c(0, at[1], at[1])), c(s$y(at[2]), s$y(at[2]), s$base), "guide"),
         "<circle class=\"spot\" r=\"4.5\" cx=\"", s$x(at[1]), "\" cy=\"", s$y(at[2]), "\"/>", s$close)
}

.svg_ranges <- function(u, f, len, w, h) {
  s <- u$summary[-1, ]
  mid <- u$summary$depth_mid_m[1] * f
  r <- range(c(s$depth_low_m, s$depth_high_m) * f, mid, na.rm = TRUE)
  r <- r + c(-0.06, 0.06) * max(diff(r), 0.05 * abs(mid))
  p <- .svg_panel(r, c(0.4, nrow(s) + 0.6), paste0("Water depth at the dam (", len, ")"), "", w, h,
                  left = 130, alt = "Range of water depth by source of uncertainty")
  # The vertical scale has no numbers here, so drop its gridlines and labels.
  p$open <- sub("<line class=\"grid\".*$", "", p$open)
  close <- gsub("<text x=\"122\"[^<]*</text>", "", p$close)
  y <- rev(seq_len(nrow(s)))
  row <- vapply(seq_len(nrow(s)), function(i) {
    all <- s$source[i] == "Combined"
    t <- if (all) 11 else 8
    paste0("<text class=\"name\" x=\"118\" y=\"", p$y(y[i]) + 4, "\" text-anchor=\"end\">",
           .esc(s$source[i]), "</text>",
           if (is.finite(s$depth_low_m[i])) paste0("<rect class=\"bar", if (all) " all", "\" x=\"",
             p$x(s$depth_low_m[i] * f), "\" width=\"",
             max(2, round(p$x(s$depth_high_m[i] * f) - p$x(s$depth_low_m[i] * f), 1)), "\" y=\"",
             p$y(y[i]) - t / 2, "\" height=\"", t, "\"/>"))
  }, "")
  paste0(p$open, .svg_path(rep(p$x(mid), 2), c(12, p$base), "guide"), paste(row, collapse = ""), close)
}

# A picture whose height fits the terrain shown. `right` is the margin for the key.
.map_png <- function(draw, ratio, right = 0.05, width = 1900, res = 200) {
  line <- 0.2 * res
  height <- min(2400, max(500, ceiling((width - (right + 0.05) * line) / ratio + 0.1 * line)))
  f <- tempfile(fileext = ".png")
  on.exit(unlink(f))
  grDevices::png(f, width, height, res = res)
  dev <- grDevices::dev.cur()
  tryCatch({
    graphics::par(family = "sans")
    draw()
  }, finally = grDevices::dev.off(dev))
  paste0("<img alt=\"\" src=\"data:image/png;base64,", .base64(f), "\">")
}

#' Write a site report
#'
#' Produces a formatted report on one dam as a single web page: key figures, site plan,
#' storage requirements, sections, elevation-area-storage relation, dam
#' quantities, assumptions and limitations. Sections on drainage, affected land,
#' scenarios, alternative sites and uncertainty appear when their results are supplied. The page
#' needs no other files, opens in any browser and prints to PDF on letter or A4 paper.
#'
#' @inheritParams stage_storage
#' @param file Path of the page to write, ending in `.html`.
#' @param level_m Water level to report. The default is the level for the last of
#'   `volume` that fits, or else the highest usable level.
#' @param volume Optional required volumes.
#' @param unit Unit of `volume`, see [convert_units()].
#' @param labels Optional names for the volumes, such as `"10-year storm"`.
#' @param design Dam type and dimensions from [dam_design()].
#' @param catchment Optional result of [dam_catchment()].
#' @param land Optional result of [flooded_land()] at the reported level.
#' @param sites Optional result of [find_dam_sites()].
#' @param scenarios Optional result of [compare_dams()], to set alternatives side by side.
#' @param uncertainty Optional result of [dam_uncertainty()].
#' @param title Title of the report.
#' @param project,author,terrain Optional text for the header and the basis section:
#'   project name, author, and source of the elevation data.
#' @param units `"us"` for feet, acres, acre-feet and cubic yards, or `"metric"`.
#' @param volume_unit Unit for storage in the report. The default is `"acre-ft"` or `"m3"`.
#' @return The path to the page, invisibly.
#' @examples
#' v <- example_valley()
#' m <- dam_model(v$dem, v$dam, v$upstream)
#' f <- tempfile(fileext = ".html")
#' dam_report(m, f, volume = c(30, 65), unit = "MG", labels = c("10-year", "100-year"),
#'            title = "Example valley")
#' # browseURL(f)
#' @export
dam_report <- function(model, file, level_m = NULL, volume = NULL, unit = "m3", labels = NULL,
                       design = dam_design(), catchment = NULL, land = NULL, sites = NULL,
                       uncertainty = NULL, scenarios = NULL, title = "Proposed dam and reservoir", project = NULL,
                       author = NULL, terrain = NULL, units = c("us", "metric"),
                       volume_unit = NULL) {
  .check_model(model)
  .check_design(design)
  us <- match.arg(units) == "us"
  if (!is.character(file) || length(file) != 1L || !grepl("\\.html?$", file, ignore.case = TRUE))
    stop("`file` must be a path ending in .html.", call. = FALSE)
  if (!is.null(catchment) && !inherits(catchment, "dam_catchment"))
    stop("`catchment` must come from dam_catchment().", call. = FALSE)
  if (!is.null(sites) && !inherits(sites, "dam_sites"))
    stop("`sites` must come from find_dam_sites().", call. = FALSE)
  if (!is.null(scenarios) && !inherits(scenarios, "dam_comparison"))
    stop("`scenarios` must come from compare_dams().", call. = FALSE)
  if (!is.null(uncertainty) && !inherits(uncertainty, "dam_uncertainty"))
    stop("`uncertainty` must come from dam_uncertainty().", call. = FALSE)
  if (is.null(volume_unit)) volume_unit <- if (us) "acre-ft" else "m3"
  need <- NULL
  if (!is.null(volume)) {
    need <- stage_for_volume(model, volume, unit)
    need$m3 <- volume * .unit_size(unit, "volume")
    if (is.null(labels)) labels <- paste("Requirement", seq_along(volume))
    if (length(labels) != length(volume))
      stop("`labels` needs one name per volume.", call. = FALSE)
  }
  if (is.null(level_m)) {
    fits <- which(need$status == "ok")
    level_m <- if (length(fits)) need$level_m[max(fits)] else model$limit_m
  }
  now <- .check_level(model, level_m)
  if (now$area_m2 == 0) stop("The reservoir is empty at this level.", call. = FALSE)

  # Units as printed.
  f <- if (us) 1 / 0.3048 else 1
  len <- if (us) "ft" else "m"
  ar <- 1 / .unit_size(if (us) "acre" else "ha", "area")
  arn <- if (us) "acres" else "ha"
  vo <- 1 / .unit_size(volume_unit, "volume")
  von <- c(m3 = "m\u00b3", ML = "ML", hm3 = "million m\u00b3", ft3 = "ft\u00b3", gal = "gal",
           MG = "Mgal", `acre-ft` = "acre-ft")[[volume_unit]]
  fi <- if (us) 1 / 0.9144^3 else 1
  fin <- if (us) "yd\u00b3" else "m\u00b3"
  design <- .settle(design, model)
  bank <- embankment(model, level_m, design)
  # The usual section stands in for a surface where other water levels are compared.
  section <- design
  section["surface"] <- list(NULL)
  # What the dam is made of, in the unit usual for its type.
  words <- .design_words(design)
  sheet <- design$type == "sheet"
  sq <- if (us) 1 / 0.3048^2 else 1
  sqn <- if (us) "ft\u00b2" else "m\u00b2"
  made <- function(q) if (sheet) q$sheet_m2 * sq else q$fill_m3 * fi
  maden <- if (sheet) sqn else fin
  s <- function(name, ...) paste0("<section><h2>", .esc(name), "</h2><div class=\"body\">", ..., "</div></section>")
  note <- function(...) paste0("<p class=\"note\">", ..., "</p>")
  key <- function(name, value, unit = "") paste0("<div><dt>", name, "</dt><dd>", value,
    if (nzchar(unit)) paste0("<small>", unit, "</small>"), "</dd></div>")

  reason <- c("lower dam end" = "the lower end of the alignment",
              "bypass around dam" = "flow around an abutment",
              "edge of DEM" = "the extent of the elevation data",
              "gap in DEM" = "a gap in the elevation data")[[model$limit_reason]]
  lead <- paste0("At a water surface elevation of ", .fixed(level_m * f), " ", len,
    ", the reservoir stores ", .sig(now$volume_m3 * vo), " ", von, " and covers ",
    .sig(now$area_m2 * ar), " ", arn, ". The ", words$name, " is ", .fixed(bank$height_m * f), " ", len,
    " high and requires about ", .sig(made(bank), 2), " ", maden, " of ",
    c(embankment = "fill", wall = "wall material", sheet = "sheet piling")[[design$type]], ".")
  summary <- s("Summary", "<p class=\"lead\">", lead, "</p>",
    if (model$limit_reason %in% c("edge of DEM", "gap in DEM"))
      "<p class=\"caution\">The elevation data end before the reservoir does. Maximum storage is therefore not established.</p>",
    if (!bank$closed)
      "<p class=\"caution\">The crest does not meet ground at both abutments within the length examined. Quantities are understated.</p>",
    if (bank$freeboard_m < 0)
      paste0("<p class=\"caution\">The water surface is ", .fixed(-bank$freeboard_m * f), " ", len,
             " above the crest. The dam does not hold this level.</p>"),
    "<dl class=\"figures\">",
    key("Water surface elevation", .fixed(level_m * f), len),
    key("Water depth at dam", .fixed(now$depth_m * f), len),
    key("Storage", .sig(now$volume_m3 * vo), von),
    key("Reservoir area", .sig(now$area_m2 * ar), arn),
    key("Crest elevation", .fixed(bank$crest_m * f), len),
    key("Crest length", .sig(bank$crest_length_m * f), len),
    key(words$fill, .sig(made(bank)), maden),
    if (sheet) key("Exposed face area", .sig(bank$face_m2 * sq), sqn) else
      key(if (design$type == "wall") "Net storage per unit of wall" else "Net storage per unit of fill",
          .sig(bank$storage_ratio), ": 1"),
    if (!is.null(catchment)) paste0(
      key("Drainage area", paste0(if (!catchment$complete) "\u003E&#8201;", .sig(catchment$area_m2 * ar)), arn),
      key("Storage as runoff depth", .sig(now$volume_m3 / catchment$area_m2 *
                                            (if (us) 1 / 0.0254 else 1000)), if (us) "in" else "mm"),
      key("Mean reservoir depth", .fixed(now$volume_m3 / now$area_m2 * f), len),
      if (sheet) key("Penetration", .sig(design$embedment_m * f), len) else
        key(paste(words$title, "footprint"), .sig(bank$footprint_m2 * ar), arn)),
    "</dl>")

  view <- as.vector(.map_view(model, level_m, 1.62))
  plan <- s("Site plan", "<figure>",
            .map_png(function() .plot_map(model, level_m, us, FALSE, aspect = 1.62, edge = 0.05,
                                           design = design),
                     (view[2] - view[1]) / (view[4] - view[3]), right = 4.6),
            "</figure>", note("Reservoir at the reported water surface elevation. Orange line: dam axis",
                              if (!sheet) paste0(", with the ", words$name, " footprint"), ". ",
                              "Shaded relief and contours from the elevation model."))

  storage <- if (!is.null(need)) {
    ok <- need$status == "ok"
    e <- if (any(ok)) embankment(model, need$level_m[ok], design)
    fill <- crest <- rep(NA_real_, nrow(need))
    if (any(ok)) {
      fill[ok] <- made(e)
      crest[ok] <- e$crest_m
    }
    s("Storage requirements", .html_table(
      c("Requirement", "Volume", "Water surface elevation", "Depth at dam", "Reservoir area",
        "Crest elevation", words$short, "Result"),
      cbind(labels, .sig(need$m3 * vo, 4), .fixed(need$level_m * f), .fixed(need$depth_m * f),
            .sig(need$area_m2 * ar), .fixed(crest * f), .sig(fill),
            ifelse(ok, "Met", ifelse(need$status == "exceeds limit",
                                     paste("Short by", .sig(need$short_m3 * vo)),
                                     "Spills to side basin"))),
      on = which(ok & abs(need$level_m - level_m) < 1e-6),
      unit = c("", von, len, len, arn, len, maden, "")),
      note("Maximum water surface elevation at this alignment: ", .fixed(model$limit_m * f), " ", len,
           " (", .sig(model$capacity_m3 * vo), " ", von, "), limited by ", reason, "."))
  }

  sections <- s("Sections",
    .figure(.svg_section(model, level_m, bank$crest_m, f, len, 760, 250), "Valley cross-section at the dam axis"),
    .figure(.svg_profile(model, level_m, design, f, len, 760, 250), "Reservoir long section"),
    note("Distances along the axis start at its first point. The long section follows the main stream. ",
         "Vertical scales are exaggerated."))

  h <- seq(model$base_m, model$limit_m, length.out = 80)
  c0 <- stage_storage(model, h, engine = "native")
  top <- model$limit_m - model$base_m
  steps <- pretty(c(0, top * f), 9)
  steps <- steps[steps > 0 & steps < top * f * 0.985] / f
  d <- compare_depths(model, c(steps, top), design = section,
                      catchment_m2 = if (!is.null(catchment)) catchment$area_m2)
  curve <- s("Elevation, area and storage",
    "<div class=\"two\">",
    .figure(.svg_curve(c0$volume_m3 * vo, c0$level_m * f, c(now$volume_m3 * vo, level_m * f),
                       paste0("Storage (", von, ")"), paste0("Elevation (", len, ")"), 400, 260,
                       "Storage against elevation"), "Storage"),
    .figure(.svg_curve(c0$area_m2 * ar, c0$level_m * f, c(now$area_m2 * ar, level_m * f),
                       paste0("Reservoir area (", arn, ")"), paste0("Elevation (", len, ")"), 400, 260,
                       "Reservoir area against elevation"), "Reservoir area"),
    "</div>",
    .html_table(c("Depth at dam", "Elevation", "Area", "Storage", "Mean depth", "Crest length", words$short,
                  if (sheet) "Dam height" else paste("Net storage :", tolower(words$short))),
                cbind(.fixed(d$depth_m * f), .fixed(d$level_m * f), .sig(d$area_m2 * ar),
                      .sig(d$storage_m3 * vo), .fixed(d$mean_depth_m * f), .sig(d$crest_length_m * f),
                      .sig(made(d)), if (sheet) .fixed(d$height_m * f) else .sig(d$storage_ratio, 2)),
                unit = c(len, len, arn, von, len, len, maden, if (sheet) len else "")),
    note("Dashed lines mark the reported level. Quantities assume the dam section given under Basis, ",
         "with the crest ", .sig(design$freeboard_m * f, 2), " ", len, " above each water level."))

  affected <- if (!is.null(land)) {
    if (!all(c("class", "area_m2", "share") %in% names(land)))
      stop("`land` must come from flooded_land().", call. = FALSE)
    s("Affected land", .html_table(c("Class", "Flooded area", "Share of reservoir"),
      cbind(land$class, .sig(land$area_m2 * ar), paste0(.fixed(100 * land$share), "%")),
      unit = c("", arn, "")))
  }

  several <- if (!is.null(scenarios)) {
    t <- scenarios
    ok <- t$status == "ok"
    q <- ifelse(t$type == "sheet", paste(.sig(t$sheet_m2 * sq), sqn), paste(.sig(t$fill_m3 * fi), fin))
    q[!ok] <- "-"
    all <- attr(t, "models")
    e <- as.vector(.dams_view(all, t$level_m))
    s("Scenarios", "<figure>",
      .map_png(function() .plot_dams(all, t$level_m, t$name, us, title = NULL, edge = 0.05,
                                            colours = attr(t, "colours")),
               (e[2] - e[1]) / (e[4] - e[3])), "</figure>",
      .html_table(c("Scenario", "Dam", "Water surface elevation", "Depth at dam", "Storage", "Reservoir area",
                    "Crest length", "Fill, wall or sheet", "Maximum storage"),
        cbind(t$name, c(embankment = "Embankment", wall = "Wall", sheet = "Sheet pile")[t$type],
              .fixed(t$level_m * f), .fixed(t$depth_m * f), .sig(t$storage_m3 * vo), .sig(t$area_m2 * ar),
              .sig(t$crest_length_m * f), q, .sig(t$capacity_m3 * vo)),
        unit = c("", "", len, len, von, arn, len, "", von)),
      note(if (all(ok)) "" else "Dashes: the scenario cannot store the required volume. ",
           "Shaded areas on the map are the reservoirs at the levels listed."))
  }

  options <- if (!is.null(sites) && !is.null(sites$table)) {
    t <- sites$table
    how <- table(factor(ifelse(sites$crossings$status %in% c("selected", "meets criteria"), "met",
                               sites$crossings$status)))
    e <- as.vector(terra::ext(sites$dem))
    s("Alternative sites", "<figure>",
      .map_png(function() plot(sites, title = FALSE, units = if (us) "us" else "metric", edge = 0.05),
               (e[2] - e[1]) / (e[4] - e[3])), "</figure>",
      .html_table(c("Rank", "Storage", "Depth at dam", "Dam length", "Reservoir area", "Fill",
                    "Net storage : fill", "Drainage area"),
        cbind(paste0(t$rank, ifelse(t$nondominated, " *", "")), .sig(t$storage_m3 * vo),
              .fixed(t$depth_m * f), .sig(t$length_m * f), .sig(t$area_m2 * ar), .sig(t$fill_m3 * fi),
              .sig(t$storage_ratio, 2), .sig(t$catchment_m2 * ar)),
        unit = c("", von, len, len, arn, fin, "", arn)),
      note("* Not bettered by another listed site on depth, length and reservoir area together. ",
           nrow(sites$crossings), " stream crossings were evaluated and ",
           sum(sites$crossings$status %in% c("selected", "meets criteria")), " met the criteria."))
  }

  sure <- if (!is.null(uncertainty)) {
    x <- uncertainty$summary
    a <- x[nrow(x), ]
    p <- uncertainty$settings
    given <- c(if (p$terrain_sd_m > 0) paste0("terrain elevation \u00b1", .sig(p$terrain_sd_m * f, 2), " ", len),
               if (p$position_sd > 0) paste0("dam alignment \u00b1", .sig(p$position_sd *
                 terra::linearUnits(model$dem) * f, 2), " ", len),
               if (p$volume_cv > 0) paste0("required volume \u00b1", .sig(100 * p$volume_cv, 2), "%"))
    s("Uncertainty", "<p>To store ", .sig(uncertainty$volume_m3 * vo), " ", von,
      ", the water depth at the dam is ", .fixed(a$depth_low_m * f), " to ", .fixed(a$depth_high_m * f), " ",
      len, " in ", round(100 * uncertainty$interval), "% of simulations.",
      if (a$holds < 0.995) paste0(" The dam could not store the volume in ", round(100 * (1 - a$holds)),
                                  "% of simulations, which are excluded from the range."), "</p>",
      .figure(.svg_ranges(uncertainty, f, len, 760, 60 + 34 * (nrow(x) - 1))),
      note("One standard deviation of each input: ", paste(given, collapse = "; "), ". ", p$runs,
           " simulations per source. The dashed line is the base case."))
  }

  crs <- tryCatch(terra::crs(model$dem, describe = TRUE), error = function(e) NULL)
  size <- terra::res(model$dem) * terra::linearUnits(model$dem) * f
  item <- function(a, b) paste0("<dt>", a, "</dt><dd>", b, "</dd>")
  basis <- s("Basis and limitations", "<dl class=\"basis\">",
    if (!is.null(terrain)) item("Elevation data", .esc(terrain)),
    item("Grid", paste0(.sig(size[1], 3), " ", len, " cells, ", format(ncol(model$dem), big.mark = ","),
                        " \u00d7 ", format(nrow(model$dem), big.mark = ","))),
    if (!is.null(crs) && !is.na(crs$name)) item("Coordinate system", paste0(.esc(crs$name),
      if (!is.na(crs$code)) paste0(" (", .esc(crs$authority), ":", .esc(crs$code), ")"))),
    item("Dam axis", paste0(.sig(model$length_m * f), " ", len, " as drawn, ",
                            if (nrow(model$dam) > 2) paste(nrow(model$dam) - 2, "bend(s)") else "straight")),
    item("Dam section", paste0(words$title, ". ", words$width, " ",
      # Thin sheets read better in millimetres or inches.
      if (design$crest_width_m < 0.1) paste(.sig(design$crest_width_m * (if (us) 1 / 0.0254 else 1000), 2),
                                            if (us) "in" else "mm") else
        paste(.sig(design$crest_width_m * f, 3), len), ", ",
      if (.thin_wall(design)) "vertical faces" else paste0(.face_words(design, TRUE), " upstream and ",
                                                           .face_words(design, FALSE), " downstream face",
                                                           if (!is.null(design$surface)) ", measured from the surface of the dam"),
      if (is.null(design$crest_m)) paste0(", freeboard ", .sig(design$freeboard_m * f, 3), " ", len) else
        paste0(", crest fixed at ", .fixed(design$crest_m * f), " ", len),
      if (design$embedment_m > 0) paste0(", ", words$below, " ", .sig(design$embedment_m * f, 3), " ", len))),
    if (length(model$gates)) item("Open culverts", nrow(model$gates)),
    if (!is.null(catchment)) item("Drainage area", if (catchment$complete) "Traced from the elevation model" else
      "Traced from the elevation model. It reaches the edge of the data, so it is a minimum"),
    item("Software", paste0("damterra ", utils::packageVersion("damterra"), ", terra ",
                            utils::packageVersion("terra"), ", ", R.version.string)), "</dl>",
    "<ul><li>Storage is computed for a level water surface behind the dam axis, from the elevation model as supplied.</li>",
    if (!sheet) "<li>Net storage deducts the volume occupied by the upstream part of the dam.</li>",
    paste0("<li>", c(embankment = "Fill excludes stripping, cutoff, settlement and spillway works.",
                     wall = "Wall volume counts material above the ground. Foundation, cutoff and spillway works are excluded.",
                     sheet = "Sheet area runs from the crest to the tip. Laps, anchors, walers, corrosion allowance and spillway works are excluded.")[[design$type]], "</li>"),
    "<li>Hydrologic routing, seepage, foundation conditions, stability, spillway capacity, dam-breach hazard and permitting are outside the scope of this analysis.</li>",
    "<li>Results are screening estimates for comparing options. They are not an engineering design and need field verification.</li></ul>")

  path <- function(x) system.file("report", x, package = "damterra", mustWork = TRUE)
  css <- paste(c(paste0("@font-face{font-family:Archivo;font-weight:100 900;font-stretch:62% 125%;",
                        "src:url(data:font/woff2;base64,", .base64(path("archivo.woff2")), ") format(\"woff2\")}"),
                 readLines(path("report.css"), encoding = "UTF-8")), collapse = "\n")
  when <- format(Sys.Date(), "%d %B %Y")
  meta <- c(if (!is.null(project)) paste0("<dt>Project</dt><dd>", .esc(project), "</dd>"),
            if (!is.null(author)) paste0("<dt>Prepared by</dt><dd>", .esc(author), "</dd>"),
            paste0("<dt>Date</dt><dd>", sub("^0", "", when), "</dd>"))
  page <- c("<!DOCTYPE html>", "<html lang=\"en\"><head><meta charset=\"utf-8\">",
    "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">",
    paste0("<title>", .esc(title), "</title><style>", css, "</style></head><body><div class=\"sheet\">"),
    paste0("<header><div><p class=\"kind\">Dam and reservoir screening report</p><h1>", .esc(title),
           "</h1></div><dl>", paste(meta, collapse = ""), "</dl></header>"),
    summary, plan, storage, sections, curve, affected, several, options, sure, basis,
    "<footer>Prepared with damterra. Screening estimate, not for construction.</footer></div></body></html>")
  # Written as bytes, so that symbols survive in any locale.
  con <- file(file, "wb")
  on.exit(close(con))
  writeLines(enc2utf8(page), con, useBytes = TRUE)
  invisible(file)
}
