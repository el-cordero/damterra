# Size of one unit in the metric base unit of its kind.
.unit_table <- list(
  length = c(mm = 1e-3, cm = 1e-2, m = 1, km = 1e3, `in` = 0.0254, ft = 0.3048,
             `us-ft` = 1200 / 3937, mi = 1609.344),
  area = c(m2 = 1, ha = 1e4, km2 = 1e6, ft2 = 0.3048^2, acre = 4046.8564224,
           mi2 = 1609.344^2),
  volume = c(m3 = 1, ML = 1e3, hm3 = 1e6, ft3 = 0.3048^3,
             yd3 = 0.9144^3, gal = 0.003785411784, MG = 3785.411784,
             `acre-ft` = 4046.8564224 * 0.3048)
)

.unit_kind <- function(unit) {
  if (!is.character(unit) || length(unit) != 1L)
    stop("Give one unit as text.", call. = FALSE)
  hit <- vapply(.unit_table, function(k) unit %in% names(k), logical(1))
  if (!any(hit))
    stop("Unknown unit \"", unit, "\". Available: ",
         paste(unlist(lapply(.unit_table, names)), collapse = ", "), ".",
         call. = FALSE)
  names(.unit_table)[hit]
}

.unit_size <- function(unit, kind) {
  if (.unit_kind(unit) != kind)
    stop("\"", unit, "\" is not a unit of ", kind, ".", call. = FALSE)
  .unit_table[[kind]][[unit]]
}

#' Convert lengths, areas and volumes
#'
#' @param x Numeric values.
#' @param from,to Units of the same kind. Lengths: `mm`, `cm`, `m`, `km`, `in`,
#'   `ft` (international), `us-ft` (US survey) and `mi`. Areas: `m2`, `ha`,
#'   `km2`, `ft2`, `acre` and `mi2`. Volumes: `m3`, `ML` (megalitres), `hm3`
#'   (million cubic metres), `ft3`, `yd3`, `gal` (US gallons), `MG` (million US
#'   gallons) and `acre-ft`.
#' @return Numeric values in the new unit.
#' @examples
#' convert_units(1, "acre-ft", "gal")
#' convert_units(c(10, 20), "ft", "m")
#' @export
convert_units <- function(x, from, to) {
  kind <- .unit_kind(from)
  if (.unit_kind(to) != kind)
    stop("Cannot convert \"", from, "\" to \"", to, "\".", call. = FALSE)
  x * .unit_size(from, kind) / .unit_size(to, kind)
}

#' Convert a damterra table to US units
#'
#' Changes every column whose name ends in `_m`, `_mm`, `_m2` or `_m3` to
#' feet, inches, acres and the chosen volume unit, and renames it to match. The
#' upright area of a dam (`face_m2`) becomes square feet and embankment fill
#' (`fill_m3`) cubic yards.
#'
#' @param x A data frame returned by a damterra function.
#' @param volume Volume unit, one of `"MG"` (million US gallons), `"acre-ft"`,
#'   `"gal"` or `"ft3"`.
#' @return The data frame with converted, renamed columns.
#' @examples
#' v <- example_valley()
#' m <- dam_model(v$dem, v$dam, v$upstream)
#' us_units(stage_for_volume(m, c(30, 65), "MG"))
#' @export
us_units <- function(x, volume = c("MG", "acre-ft", "gal", "ft3")) {
  if (!is.data.frame(x)) stop("`x` must be a data frame.", call. = FALSE)
  volume <- match.arg(volume)
  for (own in list(c("face_m2", "m2", "ft2"), c("fill_m3", "m3", "yd3"),
                   c("foundation_m3", "m3", "yd3"), c("sheet_m2", "m2", "ft2"))) {
    j <- which(names(x) == own[1])
    if (!length(j)) next
    x[[j]] <- convert_units(x[[j]], own[2], own[3])
    names(x)[j] <- sub(own[2], own[3], own[1])
  }
  rules <- list(c("_m3$", "m3", volume), c("_m2$", "m2", "acre"),
                c("_mm$", "mm", "in"), c("_m$", "m", "ft"))
  for (r in rules) {
    j <- grep(r[1], names(x))
    for (k in j) x[[k]] <- convert_units(x[[k]], r[2], r[3])
    names(x)[j] <- sub(r[1], paste0("_", gsub("-", "", r[3])), names(x)[j])
  }
  x
}
