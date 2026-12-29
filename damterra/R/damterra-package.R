#' damterra: terrain-based screening of dams and reservoirs
#'
#' \if{html}{\figure{logo.png}{options: style='float: right' alt='damterra logo' width='120'}}
#' The usual workflow is [dam_model()] to define a dam axis on an elevation
#' model, then [stage_storage()] for the elevation-area-storage relation or
#' [stage_for_volume()] to solve for the water level that stores a required volume.
#' [embankment()] measures the dam itself, [dam_catchment()] the contributing drainage
#' area, and [find_dam_sites()] screens a landscape for alternatives. [dam_report()]
#' writes the results as a formatted report.
#'
#' @section Units:
#' Calculations and outputs are metric, and every column name carries its
#' unit. Use [us_units()] to convert a result table to feet, acres and million
#' gallons, and [convert_units()] for single values. Input coordinates always
#' stay in the coordinate system of the elevation model.
#'
#' @section Engines:
#' Functions with an `engine` argument run a method written in R by default
#' (`"native"`). Set `engine = "whitebox"` to use 'WhiteboxTools' instead, or
#' change the default for a session with
#' `options(damterra.engine = "whitebox")`. See [whitebox_ready()].
#'
#' @section Limits:
#' The pool is a level water surface behind a barrier with no thickness. Flow
#' over time, seepage, spillways and stability are not modelled.
#'
#' @keywords internal
"_PACKAGE"

.engine <- function(engine) {
  if (is.null(engine)) engine <- getOption("damterra.engine", "native")
  if (!is.character(engine) || length(engine) != 1L ||
      !engine %in% c("native", "whitebox"))
    stop("`engine` must be \"native\" or \"whitebox\".", call. = FALSE)
  engine
}

.check_number <- function(x, name, zero = FALSE, scalar = TRUE) {
  ok <- is.numeric(x) && length(x) > 0L && (!scalar || length(x) == 1L) &&
    all(is.finite(x)) && all(x >= 0) && (zero || all(x > 0))
  if (!ok)
    stop("`", name, "` must be ", if (scalar) "one " else "",
         if (zero) "non-negative" else "positive", " finite number",
         if (scalar) "" else "s", ".", call. = FALSE)
  invisible(x)
}
