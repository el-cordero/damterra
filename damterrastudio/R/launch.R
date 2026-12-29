#' damterrastudio: interactive screening of dam and reservoir sites
#'
#' \if{html}{\figure{logo.png}{options: style='float: right' alt='damterrastudio logo' width='120'}}
#' Start the application with [launch_studio()]. All calculations are done by the
#' 'damterra' package, so everything in the application can also be scripted.
#'
#' @keywords internal
#' @import shiny
"_PACKAGE"

#' Start damterra studio
#'
#' Opens the application in a web browser. It runs locally, and elevation data and
#' results remain on your computer. If the optional basemap is switched on, its provider
#' receives requests for the area in view.
#'
#' @param dem Elevation model to open: a path or a [terra::SpatRaster]. The
#'   default is a synthetic example valley. Other files can be loaded from within the
#'   application.
#' @param z_unit Elevation unit of `dem`: `"m"`, `"ft"` or `"us-ft"`.
#' @param units Units to start with, `"us"` or `"metric"`.
#' @param scenarios Optional scenario file saved from the application, to continue with.
#' @param max_upload_mb Largest file that can be opened from the application, in
#'   megabytes.
#' @param launch.browser Whether to open a browser window.
#' @param port Port number, or `NULL` for any free one.
#' @return A Shiny application object, which starts when printed.
#' @examples
#' if (interactive()) launch_studio()
#' @export
launch_studio <- function(dem = NULL, z_unit = "m", units = c("us", "metric"),
                          scenarios = NULL, max_upload_mb = 2000, launch.browser = interactive(),
                          port = NULL) {
  units <- match.arg(units)
  if (!is.null(scenarios) && (!is.character(scenarios) || length(scenarios) != 1L || !file.exists(scenarios)))
    stop("`scenarios` must be the path of a saved scenario file.", call. = FALSE)
  if (!is.null(scenarios)) scenarios <- normalizePath(scenarios)
  start <- if (is.null(dem)) example_terrain() else open_terrain(dem, z_unit)
  shinyApp(
    studio_ui(units), studio_server(start, units, scenarios),
    onStart = function() {
      old <- options(shiny.maxRequestSize = max_upload_mb * 1024^2)
      onStop(function() options(old))
    },
    options = list(host = "127.0.0.1", port = port, launch.browser = launch.browser)
  )
}
