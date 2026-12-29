studio_files <- function() {
  htmltools::htmlDependency("damterrastudio", utils::packageVersion("damterrastudio"),
                            src = c(file = system.file("www", package = "damterrastudio")),
                            script = "studio.js", stylesheet = "studio.css",
                            all_files = TRUE)
}

# Line icons for the rail, drawn on a 24-unit square.
icons <- c(
  terrain = "M2.5 19c3-1 4.5-9 7-9s3 5 5 5 3-3 7-3M2.5 14c2.5-1 4-8.5 7-8.5 2.5 0 3 4 5 4.5 2.5.5 4-2 7-2",
  dam = "M3 5l6 13M21 5l-6 13M7.3 10.5h9.4M8.6 14.2h6.8",
  storage = "M3 5v9.5c0 2.5 2 4.5 4.5 4.5h9c2.5 0 4.5-2 4.5-4.5V5M3 11c1.5 0 1.5 1.2 3 1.2S7.5 11 9 11s1.5 1.2 3 1.2S13.5 11 15 11s1.5 1.2 3 1.2S19.5 11 21 11",
  sites = "M10.5 17a6.5 6.5 0 1 0 0-13 6.5 6.5 0 0 0 0 13zM15.3 15.3L21 21M10.5 7.7v5.6M7.7 10.5h5.6",
  range = "M4 6h9M4 6V4.5M4 6v1.5M13 6V4.5M13 6v1.5M8 12h12M8 12v-1.5M8 12v1.5M20 12v-1.5M20 12v1.5M6 18h8M6 18v-1.5M6 18v1.5M14 18v-1.5M14 18v1.5",
  compare = "M4 20V10h4v10zM10 20V4h4v16zM16 20v-7h4v7z",
  export = "M6 3h8l4 4v14H6zM14 3v4h4M9 12h6M9 16h6")

draw_button <- function(mode, label, class = "btn") {
  tags$button(type = "button", class = class, `data-draw` = mode, `aria-pressed` = "false", label)
}
note <- function(...) tags$p(class = "note", ...)
buttons <- function(...) tags$div(class = "buttons", ...)
pick <- function(id, label, choices, selected = NULL) {
  selectInput(id, label, choices, selected, selectize = FALSE)
}
part <- function(title, ...) tags$div(class = "part", if (!is.null(title)) tags$h3(title), ...)
pair <- function(...) tags$div(class = "pair", ...)
# Opens the user guide at the section on a subject.
help_link <- function(id, label = "Guide") tags$button(type = "button", class = "help", `data-help` = id,
  title = "Open the user guide", label)
icon_line <- function(d) HTML(paste0("<svg viewBox=\"0 0 20 20\" aria-hidden=\"true\"><path d=\"", d, "\"/></svg>"))
label_out <- function(id) textOutput(id, inline = TRUE)

studio_ui <- function(units) {
  sheet <- function(id, title, ..., hidden = TRUE) {
    tags$section(class = "sheet", id = paste0("sheet_", id), role = "tabpanel",
                 `aria-labelledby` = paste0("tab_", id), hidden = if (hidden) NA,
                 tags$div(class = "sheet-head", tags$h2(title), help_link(id)), ...)
  }
  tab <- function(id, label, on = FALSE) {
    tags$button(type = "button", role = "tab", id = paste0("tab_", id), `data-tab` = id,
                `aria-selected` = if (on) "true" else "false",
                HTML(paste0("<svg viewBox=\"0 0 24 24\" aria-hidden=\"true\"><path d=\"", icons[[id]],
                            "\"/></svg>")), tags$span(label))
  }
  v0 <- start_values(units)
  volumes <- if (units == "us") c("Acre-feet" = "acre-ft", "Million gallons" = "MG") else
    c("Cubic metres" = "m3", "Megalitres" = "ML")
  icon <- paste0("damterrastudio-", utils::packageVersion("damterrastudio"), "/icon.svg")
  htmltools::tagList(
    tags$head(tags$title("damterra studio"),
              tags$link(rel = "icon", type = "image/svg+xml", href = icon),
              tags$meta(name = "viewport", content = "width=device-width, initial-scale=1")),
    fluidPage_plain(
      tags$main(class = "studio",
        tags$header(class = "top",
          tags$h1(tags$img(src = icon, width = 31, height = 36, alt = ""), HTML("damterra <span>studio</span>")),
          uiOutput("terrain_line", class = "terrain-line"),
          tags$div(class = "top-right",
            radioButtons("units", NULL, c("US" = "us", "Metric" = "metric"), units, inline = TRUE),
            tags$button(type = "button", class = "btn quiet", `data-help` = "start", "User guide"),
            downloadLink("get_report_top", "Create report", class = "btn go"))),
        tags$nav(class = "rail", role = "tablist", `aria-orientation` = "vertical",
                 `aria-label` = "Analysis steps",
          tab("terrain", "Terrain"), tab("dam", "Dam", TRUE), tab("storage", "Storage"),
          tab("sites", "Screening"), tab("range", "Uncertainty"), tab("compare", "Scenarios"),
          tab("export", "Outputs")),
        tags$div(class = "side",
          tags$div(class = "scenario-bar",
            tags$i(class = "swatch active-colour"),
            selectInput("scenario", "Active scenario", c("Scenario 1" = "s1"), selectize = FALSE),
            actionButton("copy_scenario", "Copy", title = "Copy the active scenario and continue with the copy"),
            actionButton("new_scenario", "New", title = "Start an empty scenario")),
          sheet_terrain(sheet), sheet_dam(sheet, v0), sheet_storage(sheet, volumes, v0),
          sheet_sites(sheet, v0), sheet_range(sheet, v0), sheet_compare(sheet), sheet_export(sheet)),
        tags$div(class = "map",
          leaflet::leafletOutput("map", height = "100%"),
          tags$div(class = "tools",
            tags$div(class = "tool-group", draw_button("dam", "Draw alignment"),
              draw_button("add", "Add vertex"), draw_button("remove", "Delete vertex")),
            tags$div(class = "tool-group",
              actionButton("undo", icon_line("M7.5 4L3.5 8l4 4M4 8h8a4.5 4.5 0 0 1 0 9H8"), title = "Undo (Ctrl+Z)",
                           `aria-label` = "Undo", class = "icon", disabled = NA),
              actionButton("redo", icon_line("M12.5 4l4 4-4 4M16 8H8a4.5 4.5 0 0 0 0 9h4"), title = "Redo (Ctrl+Shift+Z)",
                           `aria-label` = "Redo", class = "icon", disabled = NA)),
            tags$div(class = "tool-group", actionButton("swap_side", "Reverse upstream side"),
              actionButton("extend", "Extend to abutments")),
            tags$div(class = "tool-group", actionButton("toggle_all", "All scenarios", `aria-pressed` = "false",
                                                        title = "Show or hide the other scenarios on the map"))),
          tags$div(id = "depth_key", hidden = NA),
          tags$div(id = "map_hint", role = "status", hidden = NA)),
        tags$div(class = "dock",
          uiOutput("status", `aria-live` = "polite"),
          tags$div(class = "strip", uiOutput("strip"), uiOutput("strip_fill")),
          tags$div(class = "charts",
            tags$div(class = "switch", role = "group", `aria-label` = "Section shown",
              tags$button(type = "button", `data-view` = "cross", `aria-pressed` = "true", "Cross-section"),
              tags$button(type = "button", `data-view` = "long", `aria-pressed` = "false", "Long section")),
            tags$div(id = "water"))))),
    guide_dialog(), studio_files())
}

# A page without Bootstrap's container, but with its form scripts.
fluidPage_plain <- function(...) bootstrapPage(...)

sheet_terrain <- function(sheet) sheet("terrain", "Terrain and reference data",
  uiOutput("terrain_facts"),
  part("Elevation model",
    fileInput("dem_file", "Load raster (GeoTIFF, IMG or ASCII grid)",
              accept = c(".tif", ".tiff", ".img", ".asc", ".vrt"), buttonLabel = "Browse",
              placeholder = "No file selected"),
    pick("z_unit", "Vertical units", c("Metres" = "m", "Feet (international)" = "ft",
                                       "Feet (US survey)" = "us-ft")),
    note("Use bare-earth data that extends beyond the reservoir on all sides. Files are processed ",
         "on this computer and are not uploaded."),
    buttons(actionButton("crop_view", "Clip to map extent"),
            actionButton("use_example", "Load example valley"))),
  part("Reference layers",
    fileInput("layer_file", "Add vector layer",
              accept = c(".gpkg", ".geojson", ".json", ".kml", ".zip"), buttonLabel = "Browse",
              placeholder = "GeoPackage, GeoJSON, KML, zipped shapefile"),
    uiOutput("layer_list"),
    uiOutput("land_choice"),
    uiOutput("land_fields")),
  part("Map display",
    pick("basemap", "Basemap", c("None (offline)" = "none", "Aerial imagery" = "imagery",
                                 "Street map" = "streets")),
    note("Basemap tiles are requested from an online provider, which can identify the area in view."),
    sliderInput("opacity", "Terrain shading", 0, 100, 100, 5, post = "%", ticks = FALSE)),
  part("Elevation contours",
    checkboxInput("contours", "Show contours", TRUE),
    conditionalPanel("input.contours",
      pair(pick("contour_step", label_out("contour_step_label"), c("Automatic" = "auto", 1, 2, 5, 10, 20, 50, 100)),
           pick("contour_style", "Colour", c("Automatic" = "auto", "Yellow, outlined" = "yellow",
             "White, outlined" = "white", "Brown" = "brown", "Black" = "black"))),
      sliderInput("contour_weight", "Line weight", 0.5, 3, 1, 0.25, ticks = FALSE),
      checkboxInput("contour_labels", "Label index contours", TRUE),
      note("Automatic colour uses outlined yellow lines on aerial imagery and brown lines on shaded terrain."))))

sheet_dam <- function(sheet, v0) sheet("dam", "Dam", hidden = FALSE,
  part("Alignment",
    uiOutput("dam_facts"),
    uiOutput("vertices"),
    tags$details(class = "more",
      tags$summary("Enter coordinates as text"),
      textAreaInput("axis_text", label_out("axis_text_label"), "", rows = 4),
      buttons(actionButton("apply_axis", "Apply coordinates"))),
    buttons(actionButton("clear_dam", "Delete dam"))),
  part("Dam type and section",
    radioButtons("dam_type", "Type", stats::setNames(names(type_names), type_names), inline = TRUE),
    uiOutput("section_figure"),
    radioButtons("crest_rule", "Crest", c("Freeboard above water" = "follow", "Fixed elevation" = "fixed"),
                 inline = TRUE),
    pair(conditionalPanel("input.crest_rule == 'follow'",
           numericInput("freeboard", label_out("freeboard_label"), v0$freeboard, 0, step = 0.5)),
         conditionalPanel("input.crest_rule == 'fixed'",
           numericInput("crest_level", label_out("crest_level_label"), "", step = 0.5)),
         numericInput("crest_width", label_out("crest_width_label"), v0$crest, 0, step = 1)),
    conditionalPanel("input.dam_type != 'sheet'",
      pair(numericInput("slope_up", "Upstream slope, H:1", 3, 0, step = 0.25),
           numericInput("slope_down", "Downstream slope, H:1", 2.5, 0, step = 0.25))),
    pair(numericInput("embedment", label_out("embedment_label"), 0, 0, step = 0.5), tags$div()),
    uiOutput("bank_facts")),
  part("Contributing drainage area",
    checkboxInput("show_catchment", "Delineate and display", FALSE),
    uiOutput("catchment_facts"),
    uiOutput("engine_choice")),
  part("Embankment crossings and culverts",
    note("Roads and railways appear in elevation data as solid barriers. Define known culverts so that ",
         "the reservoir can extend beyond them."),
    buttons(actionButton("look_culverts", "Detect candidates"),
            draw_button("culvert", "Draw culvert")),
    uiOutput("culvert_list")))

sheet_storage <- function(sheet, volumes, v0) sheet("storage", "Storage requirement",
  part(NULL,
    radioButtons("basis", "Basis", c("Specified volumes" = "volume", "Design storms" = "storm"),
                 inline = TRUE),
    pick("volume_unit", "Volume units", volumes)),
  conditionalPanel("input.basis == 'volume'",
    textAreaInput("volumes", "Required volumes (label, value)", v0$volumes, rows = 4)),
  conditionalPanel("input.basis == 'storm'",
    textAreaInput("rain", label_out("rain_label"), v0$rain, rows = 4),
    pair(numericInput("coefficient", "Runoff coefficient", 0.5, 0, 1, 0.05),
         numericInput("credit", label_out("credit_label"), 0, 0)),
    radioButtons("area_from", "Drainage area", c("Delineated for this alignment" = "dam",
                                                 "Specified" = "typed")),
    conditionalPanel("input.area_from == 'typed'",
      numericInput("area", label_out("area_label"), "", 0)),
    note("Runoff volume is rainfall depth multiplied by drainage area and the event runoff ",
         "coefficient, less available storage.")),
  uiOutput("needs_table"),
  uiOutput("land_table"))

# Starting values in the units the application opens with.
start_values <- function(units) {
  us <- units == "us"
  list(volumes = if (us) "Low, 90\nDesign, 200\nHigh, 340" else "Low, 110000\nDesign, 250000\nHigh, 420000",
       rain = if (us) "2-year, 2.1\n10-year, 3.4\n100-year, 5.2" else "2-year, 55\n10-year, 85\n100-year, 130",
       freeboard = if (us) 3 else 1, crest = if (us) 10 else 3, length = if (us) 1200 else 350,
       depth = if (us) 100 else 30, terrain = if (us) 0.5 else 0.15, range = if (us) 300 else 100,
       position = if (us) 15 else 5)
}

sheet_sites <- function(sheet, v0) sheet("sites", "Site screening",
  note("Evaluates alignments along the stream network and ranks those that satisfy the storage ",
       "requirement and constraints."),
  uiOutput("site_target"),
  part("Constraints",
    pair(numericInput("max_length", label_out("max_length_label"), v0$length, 1),
         numericInput("max_depth", label_out("max_depth_label"), v0$depth, 1)),
    pair(numericInput("min_catchment", label_out("min_catchment_label"), "", 0),
         numericInput("max_catchment", label_out("max_catchment_label"), "", 0)),
    uiOutput("avoid_choice"),
    uiOutput("land_limit_choice"),
    checkboxInput("only_view", "Restrict to map extent", FALSE),
    checkboxInput("apart", "Exclude overlapping reservoirs", FALSE)),
  part("Ranking",
    pair(pick("rank_by", "Criterion", c("Storage : fill" = "storage_ratio",
        "Dam material" = "fill_m3", "Water depth" = "depth_m", "Dam length" = "length_m",
        "Reservoir area" = "area_m2", "All criteria" = "all")),
      numericInput("site_n", "Sites to report", 8, 1, 30))),
  buttons(actionButton("find", "Run screening", class = "go")),
  uiOutput("site_table"))

sheet_range <- function(sheet, v0) sheet("range", "Uncertainty analysis",
  note("Monte Carlo simulation of the required water depth, with errors in terrain elevation, dam ",
       "alignment and required volume."),
  uiOutput("range_target"),
  part("Standard deviation of inputs",
    pair(numericInput("terrain_sd", label_out("terrain_sd_label"), v0$terrain, 0, step = 0.1),
         numericInput("terrain_range", label_out("terrain_range_label"), v0$range, 1)),
    pair(numericInput("position_sd", label_out("position_sd_label"), v0$position, 0),
         numericInput("volume_cv", "Required volume (%)", 15, 0, 200)),
    numericInput("runs", "Simulations per source", 60, 10, 1000, 10),
    note("Use the vertical accuracy (RMSEz) reported with the elevation data. Correlation length is the ",
         "distance over which elevation errors are related.")),
  buttons(actionButton("run_range", "Run analysis", class = "go")),
  uiOutput("range_result"))

sheet_compare <- function(sheet) sheet("compare", "Scenarios",
  note("A scenario holds one dam: its alignment, culverts, type, dimensions and water level. Copy a ",
       "scenario to try a variation without changing the original."),
  buttons(actionButton("copy_scenario2", "Copy active scenario", class = "go"),
          actionButton("new_scenario2", "New scenario")),
  uiOutput("scenario_list"),
  part("On the map",
    checkboxInput("show_all", "Show all scenarios", FALSE),
    checkboxInput("show_pools", "Include their reservoirs", TRUE),
    note("Select a dam on the map to make its scenario active. Clear a check box in the list to leave a ",
         "scenario off the map.")),
  part("Comparison",
    pick("compare_at", "Compare at", c("Water level of each scenario" = "own")),
    uiOutput("saved_table")),
  part("Scenario file",
    note("Scenarios last until the application is closed. Save them to a file to continue later or to share them."),
    buttons(downloadLink("get_scenarios", "Save scenarios", class = "btn")),
    fileInput("scenario_file", "Open scenario file", accept = ".json", buttonLabel = "Browse",
              placeholder = "No file selected")))

sheet_export <- function(sheet) {
  row <- function(id, name, format, text) tags$li(
    tags$div(tags$b(name), tags$span(text)), downloadLink(id, format, class = "btn small",
                                                          `aria-label` = paste(name, format)))
  sheet("export", "Outputs",
    part("Site report",
      textInput("report_title", "Title", "", placeholder = "Proposed dam and reservoir"),
      pair(textInput("report_project", "Project", ""), textInput("report_author", "Prepared by", "")),
      textInput("report_terrain", "Elevation data source", "", placeholder = "For example, USGS 3DEP 1 m, 2023"),
      buttons(downloadLink("get_report", "Create report", class = "btn go")),
      note("A formatted page with key figures, site plan, sections, storage relation, quantities, ",
           "assumptions and limitations. Includes screening, uncertainty and affected land if they have ",
           "been run, and the other scenarios if there are any. Print it from the browser to produce a PDF.")),
    part("Data",
      tags$ul(class = "files",
        row("get_gpkg", "GIS layers", "GPKG", "Axis, footprint, reservoir, drainage area, sites, scenarios"),
        row("get_depth", "Water depth", "TIF", "Depth grid at the current level, metres"),
        row("get_needs", "Storage requirements", "CSV", "Results for each volume or storm"),
        row("get_curve", "Elevation-area-storage", "CSV", "With dam quantities"),
        row("get_saved", "Scenario comparison", "CSV", "All scenarios side by side"),
        row("get_map", "Site plan", "PNG", "Reservoir on shaded relief"),
        row("get_script", "R script", "R", "Reproduces this analysis with damterra"))),
    note("Results are level-pool screening estimates. Routing, spillways, seepage, stability and ",
         "permitting are outside the scope of this analysis."))
}
