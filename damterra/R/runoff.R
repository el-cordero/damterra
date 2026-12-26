#' Convert storm rainfall to runoff volume
#'
#' Multiplies area, rainfall depth and an event runoff coefficient. There is
#' no timing or routing. An optional credit subtracts storage that is already
#' available. Only count storage that this drainage can reach during the storm.
#'
#' @param area Contributing area.
#' @param rain Storm depths, one value per event.
#' @param coefficient Share of rainfall that becomes runoff, from 0 to 1.
#' @param credit Existing storage to subtract from every event.
#' @param area_unit,rain_unit,volume_unit Units, see [convert_units()].
#'   `volume_unit` applies to both `credit` and the result.
#' @return A data frame with one row per event: the inputs, `runoff`, `credit`
#'   actually used and the remaining volume `required`, all volumes in
#'   `volume_unit`.
#' @examples
#' storm_runoff(100, c(2, 3, 4), 0.65)
#' storm_runoff(100, c(2, 3, 4), 0.65, credit = 0.5)
#' storm_runoff(40, 75, 0.5, area_unit = "ha", rain_unit = "mm",
#'              volume_unit = "m3")
#' @export
storm_runoff <- function(area, rain, coefficient, credit = 0,
                         area_unit = "acre", rain_unit = "in",
                         volume_unit = "MG") {
  .check_number(area, "area")
  .check_number(rain, "rain", zero = TRUE, scalar = FALSE)
  .check_number(coefficient, "coefficient", zero = TRUE)
  if (coefficient > 1) stop("`coefficient` must be between 0 and 1.", call. = FALSE)
  .check_number(credit, "credit", zero = TRUE)
  runoff <- area * .unit_size(area_unit, "area") * rain *
    .unit_size(rain_unit, "length") * coefficient /
    .unit_size(volume_unit, "volume")
  data.frame(area, area_unit, rain, rain_unit, coefficient, runoff,
             credit = pmin(runoff, credit), required = pmax(0, runoff - credit),
             volume_unit)
}
