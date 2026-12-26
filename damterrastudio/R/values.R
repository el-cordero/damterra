# Units as shown to the person. Everything inside is metric.
unit_set <- function(system, volume) {
  us <- system == "us"
  list(
    us = us,
    len = if (us) 1 / 0.3048 else 1, len_name = if (us) "feet" else "metres",
    len_short = if (us) "ft" else "m",
    area = damterra::convert_units(1, "m2", if (us) "acre" else "ha"),
    area_name = if (us) "acres" else "hectares",
    vol = damterra::convert_units(1, "m3", volume), vol_unit = volume,
    vol_name = volume_names[[volume]], vol_short = volume_short[[volume]],
    rain = if (us) "in" else "mm",
    fill = damterra::convert_units(1, "m3", if (us) "yd3" else "m3"),
    fill_short = if (us) "yd\u00b3" else "m\u00b3"
  )
}
volume_names <- c(MG = "million gallons", `acre-ft` = "acre-feet", ft3 = "cubic feet",
                  m3 = "cubic metres", ML = "megalitres", hm3 = "million cubic metres")
volume_short <- c(MG = "Mgal", `acre-ft` = "acre-ft", ft3 = "ft\u00b3", m3 = "m\u00b3", ML = "ML",
                  hm3 = "hm\u00b3")

show_number <- function(x, digits = 3) {
  vapply(x, function(v) {
    if (!is.finite(v)) return("\u2013")
    # Large results are rounded too, so that no false precision is shown.
    v <- signif(v, digits)
    d <- if (v == 0) 0 else max(0, digits - 1 - floor(log10(abs(v))))
    formatC(v, format = "f", digits = min(d, 4), big.mark = ",")
  }, "")
}

# Required volumes as entered: a fourth digit only where it matters.
as_given <- function(x) vapply(x, function(v)
  show_number(v, if (isTRUE(abs(signif(v, 3) - v) < 1e-6 * abs(v))) 3 else 4), "")
one_decimal <- function(x) ifelse(is.finite(x), formatC(x, format = "f", digits = 1, big.mark = ","), "\u2013")
whole <- function(x) formatC(x, format = "d", big.mark = ",")
# Shortest number that is as good as the exact one, so that switching units back
# and forth returns what was typed.
tidy_number <- function(x, digits = 6) {
  vapply(x, function(v) {
    for (d in 1:digits) if (abs(signif(v, d) - v) <= abs(v) * 10^-(digits - 1)) return(signif(v, d))
    signif(v, digits)
  }, 0)
}
tidy <- function(x) vapply(tidy_number(x), format, "", digits = 7, scientific = FALSE, trim = TRUE)

# One entry per line: a number, or a name, a comma and a number.
parse_rows <- function(text, what) {
  rows <- trimws(strsplit(if (is.null(text)) "" else text, "\n", fixed = TRUE)[[1]])
  rows <- rows[nzchar(rows)]
  if (!length(rows)) stop("Enter at least one ", what, ".", call. = FALSE)
  if (length(rows) > 60) stop("Enter no more than 60 lines.", call. = FALSE)
  value <- sub(".*,", "", rows)
  # "Big storm, 1,200" and "1,200" both use a comma inside the number.
  grouped <- grepl("(^|,\\s*|\\s)[0-9]{1,3}(,[0-9]{3})+(\\.[0-9]+)?$", rows)
  value[grouped] <- regmatches(rows[grouped],
                               regexpr("[0-9]{1,3}(,[0-9]{3})+(\\.[0-9]+)?$", rows[grouped]))
  number <- suppressWarnings(as.numeric(gsub("[, ]", "", value)))
  bad <- which(!is.finite(number) | number <= 0)
  if (length(bad))
    stop("Line ", bad[1], " requires a positive value, for example \"10-year, 65\".", call. = FALSE)
  name <- trimws(sub(",?\\s*$", "", substr(rows, 1, nchar(rows) - nchar(value))))
  blank <- !nzchar(name)
  name[blank] <- paste(tools_title(what), which(blank))
  data.frame(label = make.unique(name, sep = " "), value = number)
}
tools_title <- function(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2))

design_code <- function(d, num) paste0("dam_design(type = ", deparse(d$type), ", freeboard_m = ", num(d$freeboard_m),
  ", crest_width_m = ", num(d$crest_width_m), ", slope_up = ", num(d$slope_up), ", slope_down = ", num(d$slope_down),
  ", embedment_m = ", num(d$embedment_m), if (!is.null(d$crest_m)) paste0(", crest_m = ", num(d$crest_m)), ")")

# R code that repeats the analysis ---------------------------------------------
studio_script <- function(terrain, dam, up, culverts, needs, storm, level_m,
                          design = damterra::dam_design(), scenarios = list(), names = NULL) {
  # Shortest text that reads back as exactly the same number.
  num <- function(x) paste(vapply(x, function(v) {
    for (d in c(7, 15, 17)) if (as.numeric(t <- format(v, digits = d)) == v) break
    t
  }, ""), collapse = ", ")
  mat <- function(m) paste0("rbind(", paste0("c(", apply(m, 1, num), ")", collapse = ",\n             "), ")")
  c(
    paste0("# Prepared with damterrastudio ", utils::packageVersion("damterrastudio"),
           " and damterra ", utils::packageVersion("damterra"), " on ", format(Sys.Date())),
    "library(damterra)", "",
    if (terrain$example) "dem <- example_valley()$dem" else
      c("# Path to the elevation model.",
        paste0("dem <- terra::rast(", deparse(sub(" \\(reprojected.*", "", terrain$name)), ")"),
        if (grepl("reprojected to UTM", terrain$name))
          paste0("dem <- terra::project(dem, \"EPSG:",
                 terra::crs(terrain$dem, describe = TRUE)$code, "\", method = \"bilinear\")")),
    paste0("dam <- ", mat(dam)),
    paste0("upstream <- c(", num(up), ")"),
    if (length(culverts)) paste0("culverts <- ", mat(culverts)),
    "",
    paste0("m <- dam_model(dem, dam, upstream, z_unit = ", deparse(terrain$z_unit),
           if (length(culverts)) ", culverts = culverts", ")"),
    "print(m)", "",
    paste0("design <- ", design_code(design, num)), "",
    if (!is.null(storm)) c(
      if (is.null(storm$area_m2)) c("catchment <- dam_catchment(m)", "area_m2 <- catchment$area_m2") else
        paste0("area_m2 <- ", num(storm$area_m2)),
      paste0("storm <- storm_runoff(area_m2, rain = c(", num(storm$rain), "), coefficient = ",
             num(storm$coefficient), ",\n                      credit = ", num(storm$credit_m3),
             ", area_unit = \"m2\", rain_unit = ", deparse(storm$rain_unit),
             ", volume_unit = \"m3\")"),
      "required_m3 <- storm$required") else if (!is.null(needs))
        paste0("required_m3 <- c(", num(needs$required_m3), ")"),
    if (!is.null(needs)) c(
      "result <- stage_for_volume(m, required_m3)",
      paste0("result <- cbind(event = c(", paste(vapply(needs$label, deparse, ""), collapse = ", "),
             "), result)"),
      "print(us_units(result))"),
    "", paste0("level_m <- ", num(level_m)),
    "embankment(m, level_m, design)", "compare_depths(m, design = design)",
    "plot(m, level_m, design = design)", "plot(m, level_m, type = \"section\", design = design)",
    "plot(m, level_m, type = \"profile\", design = design)", "",
    if (length(scenarios) > 1) c(
      "# All scenarios side by side",
      paste0("models <- list(\n  ", paste0(vapply(names(scenarios), function(id) {
        m <- scenarios[[id]]$model
        paste0(deparse(names[[id]]), " = dam_model(dem, ", mat(m$dam), ",\n    c(", num(m$upstream), "), z_unit = ",
               deparse(terrain$z_unit), if (!is.null(scenarios[[id]]$culverts)) paste0(", culverts = ", mat(scenarios[[id]]$culverts)), ")")
      }, ""), collapse = ",\n  "), ")"),
      paste0("designs <- list(\n  ", paste0(vapply(scenarios, function(x) design_code(x$design, num), ""),
                                          collapse = ",\n  "), ")"),
      paste0("levels_m <- c(", num(vapply(scenarios, function(x) x$row$level_m, 0)), ")"),
      "compared <- compare_dams(models, level_m = levels_m, design = designs)", "print(compared)", "plot(compared)", ""),
    "# Outputs",
    paste0("# dam_report(m, \"site-report.html\", level_m = level_m, design = design",
           if (!is.null(needs)) ", volume = required_m3", ")"),
    "# terra::writeRaster(pool_depth(m, level_m), \"water-depth-m.tif\")",
    "# terra::writeVector(pool_outline(m, level_m), \"reservoir.gpkg\")"
  )
}
