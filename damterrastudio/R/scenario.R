# Scenarios: each holds one dam (axis, upstream side, culverts, type and dimensions) and
# the water level chosen for it. Everything is metric and in the coordinates of the terrain.

# Apart from the water, and from each other in lightness as well as hue.
scenario_colours <- c("#D2450E", "#6A3FA0", "#0E8F62", "#C2257A", "#A97900", "#2F4FC1", "#7A3B1E", "#53626B")

type_names <- c(embankment = "Embankment", wall = "Wall", sheet = "Sheet pile")

# Dimensions are kept for each type, so that switching back and forth loses nothing.
start_design <- function(units) {
  ft <- 0.3048
  dims <- function(width, up, down, deep) c(width = width, up = up, down = down, deep = deep)
  if (units == "us")
    list(type = "embankment", freeboard_m = 3 * ft, fixed = FALSE, crest_m = NA_real_,
         dims = list(embankment = dims(10 * ft, 3, 2.5, 0), wall = dims(5 * ft, 0, 0.75, 3 * ft),
                     sheet = dims(0.375 * 0.0254, 0, 0, 10 * ft))) else
    list(type = "embankment", freeboard_m = 1, fixed = FALSE, crest_m = NA_real_,
         dims = list(embankment = dims(3, 3, 2.5, 0), wall = dims(1.5, 0, 0.75, 1),
                     sheet = dims(0.01, 0, 0, 3)))
}

as_design <- function(d) {
  x <- as.list(d$dims[[d$type]])
  exact <- function(v) signif(v, 10)
  tryCatch(damterra::dam_design(exact(d$freeboard_m), exact(x$width), x$up, x$down, type = d$type,
                                crest_m = if (d$fixed && is.finite(d$crest_m)) exact(d$crest_m),
                                embedment_m = exact(x$deep)),
           error = function(e) damterra::dam_design(type = d$type))
}

new_scenario <- function(name, colour, design, dam = NULL, side = NULL, culverts = NULL, pick = 2L,
                         level = NULL, visible = TRUE) {
  list(name = name, colour = colour, visible = visible, dam = dam, side = side, culverts = culverts,
       design = design, pick = pick, level = level)
}

# The first colour not in use, or the least used one.
next_colour <- function(used) {
  n <- table(factor(used, scenario_colours))
  scenario_colours[which.min(n)]
}
free_name <- function(name, taken) {
  if (!name %in% taken) return(name)
  base <- sub(" \\([0-9]+\\)$", "", name)
  k <- 2
  while (paste0(base, " (", k, ")") %in% taken) k <- k + 1
  paste0(base, " (", k, ")")
}
next_name <- function(taken) {
  k <- 1
  while (paste("Scenario", k) %in% taken) k <- k + 1
  paste("Scenario", k)
}

# Keeps the last results of slow steps. `key` holds everything the result depends on.
keeper <- function(size = 24) {
  keys <- values <- list()
  function(key, make) {
    i <- which(vapply(keys, identical, NA, key))
    if (length(i)) return(values[[i[1]]])
    v <- make()
    n <- seq_len(min(size, length(keys) + 1))
    keys <<- c(list(key), keys)[n]
    values <<- c(list(v), values)[n]
    v
  }
}

# Scenario file -----------------------------------------------------------------

scenario_json <- function(scenarios, active, terrain, needs = NULL) {
  rows <- function(m) if (is.null(m)) NULL else lapply(seq_len(nrow(m)), function(i) unname(m[i, ]))
  out <- list(
    format = "damterra-scenarios", version = 1L,
    software = paste("damterrastudio", utils::packageVersion("damterrastudio")),
    terrain = list(name = terrain$name, z_unit = terrain$z_unit, crs = terra::crs(terrain$dem)),
    active = match(active, names(scenarios)),
    requirements = if (is.data.frame(needs)) lapply(seq_len(nrow(needs)), function(i)
      list(label = needs$label[i], volume_m3 = needs$required_m3[i])),
    scenarios = lapply(unname(scenarios), function(s) list(
      name = s$name, colour = s$colour, visible = s$visible, axis = rows(s$dam), upstream_side = s$side,
      culverts = rows(s$culverts), requirement = s$pick, level_m = s$level,
      design = list(type = s$design$type, freeboard_m = s$design$freeboard_m, crest_fixed = s$design$fixed,
                    crest_m = if (is.finite(s$design$crest_m)) s$design$crest_m,
                    dimensions = lapply(s$design$dims, as.list)))))
  jsonlite::toJSON(out, auto_unbox = TRUE, digits = NA, null = "null", pretty = TRUE)
}

# Reads a scenario file. Coordinates come out in the system of `dem`.
read_scenarios <- function(path, dem, units = "metric") {
  bad <- function(...) stop("This is not a valid scenario file. ", ..., call. = FALSE)
  x <- tryCatch(jsonlite::fromJSON(path, simplifyVector = FALSE), error = function(e) bad("It cannot be read as JSON."))
  if (!is.list(x) || !identical(x$format, "damterra-scenarios")) bad("The format label is missing.")
  if (!isTRUE(x$version <= 1)) stop("The scenario file was written by a newer version.", call. = FALSE)
  if (!length(x$scenarios)) bad("It contains no scenarios.")
  crs <- x$terrain$crs
  move <- function(xy) {
    if (is.null(crs) || !nzchar(crs) || isTRUE(terra::same.crs(crs, terra::crs(dem)))) return(xy)
    out <- unname(move_points(xy, crs, terra::crs(dem)))
    if (!all(is.finite(out))) stop("The coordinates cannot be converted to the system of the elevation model.", call. = FALSE)
    out
  }
  matrix_of <- function(rows, k) {
    if (!length(rows)) return(NULL)
    m <- tryCatch(do.call(rbind, lapply(rows, function(r) as.numeric(unlist(r)))), error = function(e) NULL,
                  warning = function(e) NULL)
    if (is.null(m) || ncol(m) != k || !all(is.finite(m))) bad("A coordinate is not valid.")
    unname(m)
  }
  number <- function(v, default) if (is.numeric(v) && length(v) == 1L && is.finite(v)) as.numeric(v) else default
  usual <- start_design(units)
  out <- lapply(x$scenarios, function(s) {
    axis <- matrix_of(s$axis, 2)
    if (!is.null(axis) && nrow(axis) < 2) bad("An axis needs at least two points.")
    gates <- matrix_of(s$culverts, 4)
    d <- s$design
    type <- if (isTRUE(d$type %in% names(type_names))) d$type else "embankment"
    dims <- lapply(stats::setNames(names(type_names), names(type_names)), function(t) {
      v <- usual$dims[[t]]
      for (k in names(v)) v[[k]] <- max(0, number(d$dimensions[[t]][[k]], v[[k]]))
      v
    })
    new_scenario(
      name = if (is.character(s$name) && length(s$name) == 1L && nzchar(s$name)) substr(s$name, 1, 60) else "Scenario",
      colour = if (isTRUE(s$colour %in% scenario_colours)) s$colour else scenario_colours[1],
      design = list(type = type, freeboard_m = max(0, number(d$freeboard_m, usual$freeboard_m)),
                    fixed = isTRUE(d$crest_fixed), crest_m = number(d$crest_m, NA_real_), dims = dims),
      dam = if (!is.null(axis)) move(axis), side = if (isTRUE(s$upstream_side %in% c(-1, 1))) as.numeric(s$upstream_side),
      culverts = if (!is.null(gates)) cbind(move(gates[, 1:2, drop = FALSE]), move(gates[, 3:4, drop = FALSE])),
      pick = if (is.numeric(s$requirement)) as.integer(max(1, s$requirement)), level = number(s$level_m, NULL),
      visible = !identical(s$visible, FALSE))
  })
  needs <- Filter(function(r) is.character(r$label) && is.finite(number(r$volume_m3, NA_real_)), x$requirements)
  list(scenarios = out, active = min(length(out), max(1, number(x$active, 1))), terrain = x$terrain$name,
       needs = if (length(needs)) data.frame(label = vapply(needs, function(r) gsub("[,\n]", " ", r$label), ""),
                                             volume_m3 = vapply(needs, function(r) as.numeric(r$volume_m3), 0)))
}

# Section through the dam at its highest point, at true scale --------------------

section_figure <- function(design, height_m, water_m, u) {
  colour <- "var(--axis)"
  w <- 306
  half <- design$crest_width_m / 2
  a <- half + design$slope_down * height_m
  b <- half + design$slope_up * height_m
  deep <- design$embedment_m
  k <- min((w - 24) / max(a + b, 1e-6), 96 / (height_m + deep))
  mid <- w / 2 + (a - b) / 2 * k
  top <- 20
  ground <- top + height_m * k
  h <- ground + max(deep * k, 6) + 22
  x <- function(v) round(mid + v * k, 1)
  y <- function(v) round(ground - v * k, 1)
  num <- function(v) paste(one_decimal(v * u$len), u$len_short)
  thin <- design$slope_up == 0 && design$slope_down == 0
  wide <- max(3, 2 * half * k)
  body <- if (thin)
    sprintf("<rect class=\"body%s\" x=\"%s\" y=\"%s\" width=\"%s\" height=\"%s\"/>", if (design$type == "sheet") " solid" else "", x(0) - wide / 2, y(height_m),
            round(wide, 1), round((height_m + deep) * k, 1)) else
    paste0(sprintf("<path class=\"body\" d=\"M%s,%sL%s,%sL%s,%sL%s,%sZ\"/>", x(-a), y(0), x(-half), y(height_m),
                   x(half), y(height_m), x(b), y(0)),
           if (deep > 0) sprintf("<rect class=\"body below\" x=\"%s\" y=\"%s\" width=\"%s\" height=\"%s\"/>",
                                 x(-a), y(0), round((a + b) * k, 1), round(deep * k, 1)))
  shore <- if (thin) wide / 2 / k else half + design$slope_up * max(0, height_m - water_m)
  slope <- function(v) if (v == 0) "vertical" else paste0(format(v), ":1")
  HTML(paste0("<svg class=\"section-figure\" viewBox=\"0 0 ", w, " ", round(h), "\" role=\"img\" aria-label=\"Section through the dam at its highest point\">",
    "<rect class=\"soil\" x=\"0\" y=\"", y(0), "\" width=\"", w, "\" height=\"", round(h - 18 - y(0), 1), "\"/>",
    if (water_m > 0) sprintf("<path class=\"pond\" d=\"M%s,%sL%s,%sL%s,%sL%s,%sZ\"/><path class=\"surface\" d=\"M%s,%sL%s,%s\"/>",
      x(shore), y(min(water_m, height_m)), w, y(min(water_m, height_m)), w, y(0), if (thin) x(shore) else x(b), y(0),
      x(shore), y(min(water_m, height_m)), w, y(min(water_m, height_m))),
    body, sprintf("<path class=\"soil-line\" d=\"M0,%sL%s,%s\"/>", y(0), w, y(0)),
    "<text x=\"", min(w - 60, max(60, x(0))), "\" y=\"13\" text-anchor=\"middle\">Height ", num(height_m), "</text>",
    if (thin) paste0("<text x=\"", w / 2, "\" y=\"", round(h - 4), "\" text-anchor=\"middle\">Vertical faces",
                     if (deep > 0) paste0(", ", num(deep), " below ground"), "</text>") else
      paste0("<text x=\"0\" y=\"", round(h - 4), "\">Downstream ", slope(design$slope_down), "</text>",
             "<text x=\"", w, "\" y=\"", round(h - 4), "\" text-anchor=\"end\">Upstream ", slope(design$slope_up), "</text>",
             "<text x=\"", w / 2, "\" y=\"", round(h - 4), "\" text-anchor=\"middle\">Base ", num(a + b), "</text>"),
    "</svg>"))
}
