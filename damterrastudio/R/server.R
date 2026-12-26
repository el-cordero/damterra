# Run something that may fail, telling the person what went wrong.
try_tell <- function(expr, prefix = NULL) {
  tryCatch(expr, error = function(e) {
    showNotification(paste(c(prefix, plain_words(e)), collapse = " "), type = "error",
                     duration = 9)
    NULL
  })
}
# Messages from the package name its arguments. Use the terms on the screen.
plain_words <- function(e) {
  x <- conditionMessage(e)
  if (grepl("cannot open this file", x)) return("The file format is not supported.")
  if (grepl("No pool can form", x))
    return(paste("No reservoir forms on this side of the alignment. Reverse the upstream side or",
                 "extend the axis to higher ground."))
  if (grepl("dam reaches the edge", x))
    return("The alignment reaches the edge of the elevation data. Load a larger extent or shorten the axis.")
  swap <- c("`dem`" = "the elevation data", "`upstream`" = "the upstream side", "`dam`" = "the alignment",
            "`max_length`" = "maximum dam length", "`max_depth_m`" = "maximum water depth",
            "`n`" = "the number of sites", "`max_cells`" = "the size limit", "`land`" = "the land classification",
            "`min_catchment_m2`" = "minimum drainage area", "`max_catchment_m2`" = "maximum drainage area")
  for (k in names(swap)) x <- gsub(k, swap[[k]], x, fixed = TRUE)
  paste0(toupper(substr(x, 1, 1)), substring(x, 2))
}
tell <- function(...) showNotification(paste0(...), duration = 5)

studio_server <- function(start, units = "us", scenario_file = NULL) function(input, output, session) {
  send <- function(type, ...) session$sendCustomMessage(paste0("studio-", type), list(...))
  first <- new_scenario("Scenario 1", scenario_colours[1], start_design(units), start$dam,
                        if (!is.null(start$dam)) side_of(start$dam, start$up))
  # The active scenario is held in `dam`, `side`, `culverts`, `design`, `pick` and `level`,
  # and copied into `scn` whenever one of them changes.
  rv <- reactiveValues(terrain = c(start, stamp = 1), scn = list(s1 = first), active = "s1",
                       dam = first$dam, side = first$side, culverts = NULL, design = first$design,
                       pick = 2L, aim = 2L, level = NULL, ideas = NULL, sites = NULL, site = NULL,
                       range = NULL, layers = list(), undo = 0L, redo = 0L)
  need_axis <- "Define a dam alignment first."
  need_volume <- "Enter a storage requirement on the Storage panel first."

  # Units -------------------------------------------------------------------------
  u <- reactive(unit_set(input$units, input$volume_unit))
  last_units <- reactiveVal(NULL)
  # Lists are converted from the values first entered, so that switching units several
  # times does not wear them down.
  entered <- new.env()
  retext <- function(id, what, from, to) {
    rows <- tryCatch(parse_rows(input[[id]], what), error = function(e) NULL)
    if (is.null(rows)) return()
    base <- if (id == "rain") "mm" else "m3"
    x <- damterra::convert_units(rows$value, from, base)
    if (identical(entered[[id]]$text, input[[id]])) x <- entered[[id]]$x
    text <- paste0(rows$label, ", ", tidy(damterra::convert_units(x, base, to)), collapse = "\n")
    entered[[id]] <- list(text = text, x = x)
    updateTextAreaInput(session, id, value = text)
  }
  observeEvent(input$units, {
    before <- last_units()
    last_units(input$units)
    if (is.null(before) || before == input$units) return()
    us <- input$units == "us"
    now <- if (us) c("Acre-feet" = "acre-ft", "Million gallons" = "MG") else
      c("Cubic metres" = "m3", "Megalitres" = "ML")
    old_volume <- input$volume_unit
    new_volume <- if (us) (if (old_volume == "ML") "MG" else "acre-ft") else
      (if (old_volume == "MG") "ML" else "m3")
    updateSelectInput(session, "volume_unit", choices = now, selected = new_volume)
    change <- function(id, from, to) {
      v <- input[[id]]
      if (length(v) && is.finite(v))
        updateNumericInput(session, id, value = tidy_number(damterra::convert_units(v, from, to), 4))
    }
    len <- if (us) c("m", "ft") else c("ft", "m")
    for (id in c("max_length", "max_depth", "terrain_sd", "terrain_range", "position_sd"))
      change(id, len[1], len[2])
    area <- if (us) c("ha", "acre") else c("acre", "ha")
    for (id in c("area", "min_catchment", "max_catchment")) change(id, area[1], area[2])
    change("credit", old_volume, new_volume)
    retext("volumes", "volume", old_volume, new_volume)
    retext("rain", "storm", if (us) "mm" else "in", if (us) "in" else "mm")
  })
  # Same quantity, other volume unit.
  last_volume <- reactiveVal(NULL)
  observeEvent(input$volume_unit, {
    before <- last_volume()
    last_volume(input$volume_unit)
    us_units <- c("MG", "acre-ft")
    if (is.null(before) || before == input$volume_unit ||
        (before %in% us_units) != (input$volume_unit %in% us_units)) return()
    retext("volumes", "volume", before, input$volume_unit)
    if (length(input$credit) && is.finite(input$credit))
      updateNumericInput(session, "credit",
        value = tidy_number(damterra::convert_units(input$credit, before, input$volume_unit)))
  })
  label <- function(id, text) output[[id]] <- renderText(text())
  with_len <- function(text) function() paste0(text, " (", u()$len_short, ")")
  with_len_of <- function(text) function() paste0(text(), " (", u()$len_short, ")")
  with_area <- function(text) function() paste0(text, " (", u()$area_name, ")")
  label("rain_label", function() paste0("Rainfall depth, ", if (u()$us) "inches" else "mm", " (label, value)"))
  label("credit_label", function() paste0("Available storage (", u()$vol_short, ")"))
  label("area_label", with_area("Drainage area"))
  label("max_length_label", with_len("Max. dam length"))
  label("max_depth_label", with_len("Max. water depth"))
  label("min_catchment_label", with_area("Min. drainage"))
  label("max_catchment_label", with_area("Max. drainage"))
  label("terrain_sd_label", with_len("Elevation, RMSEz"))
  label("terrain_range_label", with_len("Correlation length"))
  label("position_sd_label", with_len("Dam alignment"))
  label("freeboard_label", with_len("Freeboard"))
  label("crest_level_label", with_len("Crest elevation"))
  label("crest_width_label", function() switch(rv$design$type,
    embankment = paste0("Crest width (", u()$len_short, ")"), wall = paste0("Top thickness (", u()$len_short, ")"),
    sheet = paste0("Thickness (", if (u()$us) "in" else "mm", ")")))
  label("embedment_label", with_len_of(function() c(embankment = "Stripping depth", wall = "Foundation depth",
                                                    sheet = "Penetration")[[rv$design$type]]))
  label("contour_step_label", with_len("Interval"))
  label("axis_text_label", function() paste0("One vertex per line: easting, northing (", crs_unit(), ")"))

  # Terrain -----------------------------------------------------------------------
  map_unit <- function(metres) metres / terra::linearUnits(rv$terrain$dem)
  crs_unit <- function() {
    k <- terra::linearUnits(rv$terrain$dem)
    if (abs(k - 1) < 1e-9) "m" else if (abs(k - 0.3048) < 1e-5) "ft" else "map units"
  }
  stamp <- 1
  # Scenarios stay when the terrain is clipped or replaced by other data for the same area.
  set_terrain <- function(t, same = !rv$terrain$example && !t$example) {
    force(same)
    old <- rv$terrain
    stamp <<- stamp + 1
    t$stamp <- stamp
    rv$terrain <- t
    rv$ideas <- rv$sites <- rv$range <- rv$site <- NULL
    keep <- if (same) lapply(store(), move_scenario, old$dem, t$dem) else list()
    if (!any(vapply(keep, function(s) !is.null(s$dam), NA))) keep <- list()
    if (!length(keep)) {
      keep <- list(new_scenario("Scenario 1", scenario_colours[1], rv$design, t$dam,
                                if (!is.null(t$dam)) side_of(t$dam, t$up)))
      names(keep) <- new_id()
    }
    rv$scn <- keep
    on <- if (rv$active %in% names(keep)) rv$active else names(keep)[1]
    if (!inside(keep[[on]]$dam, t$dem)) {
      # Start on a dam that lies on this terrain, or on an empty scenario.
      here <- names(keep)[vapply(keep, function(s) !is.null(s$dam) && inside(s$dam, t$dem), NA)]
      on <- if (length(here)) here[1] else add_scenario(new_scenario(
        next_name(vapply(keep, `[[`, "", "name")), next_colour(vapply(keep, `[[`, "", "colour")), rv$design))
    }
    activate(on)
    forget()
  }
  inside <- function(dam, dem) is.null(dam) || !anyNA(terra::extract(dem, dam)[, 1])
  move_scenario <- function(s, from, to) {
    if (is.null(s$dam) || isTRUE(terra::same.crs(from, to))) return(s)
    go <- function(xy) unname(move_points(xy, terra::crs(from), terra::crs(to)))
    s$dam <- go(s$dam)
    if (!is.null(s$culverts)) s$culverts <- cbind(go(s$culverts[, 1:2, drop = FALSE]), go(s$culverts[, 3:4, drop = FALSE]))
    s
  }
  output$map <- leaflet::renderLeaflet({
    m <- leaflet::leaflet(options = leaflet::leafletOptions(zoomSnap = 0.25, maxZoom = 23,
                                                            preferCanvas = FALSE))
    m <- leaflet::setView(m, 0, 0, 2)
    htmlwidgets::onRender(m, "function(el, x) { window.damStudio.ready(this); }")
  })
  outputOptions(output, "map", suspendWhenHidden = FALSE)
  observe({
    req(input$map_ready)
    t <- rv$terrain
    withProgress(message = "Rendering terrain", value = 0.4, {
      p <- terrain_picture(t)
      send("terrain", url = p$url, bounds = p$bounds, same = identical(shown_area, p$bounds))
      shown_area <<- p$bounds
    })
  })
  shown_area <- NULL
  contour_lines <- reactive(terrain_contours(rv$terrain, if (u()$us) 0.3048 else 1,
                                             step = suppressWarnings(as.numeric(input$contour_step))))
  observe({
    req(input$map_ready)
    lines <- if (isTRUE(input$contours)) contour_lines()
    if (is.character(lines)) {
      tell(lines)
      lines <- NULL
    }
    session$sendCustomMessage("studio-contours", list(json = lines$json, unit = u()$len_short))
  })
  observe(send("contour-style", colour = input$contour_style, weight = input$contour_weight,
               labels = isTRUE(input$contour_labels)))
  grid_size <- reactive({
    r <- rv$terrain$dem
    size <- terra::res(r) * terra::linearUnits(r)
    list(cell = paste(show_number(size[1] * u()$len), u()$len_short),
         cells = paste(whole(ncol(r)), "\u00d7", whole(nrow(r))), span = dim(r)[2:1] * size)
  })
  output$terrain_line <- renderUI({
    g <- grid_size()
    tagList(tags$b(rv$terrain$name), tags$span(paste(g$cell, "grid")))
  })
  output$terrain_facts <- renderUI({
    g <- grid_size()
    crs <- terra::crs(rv$terrain$dem, describe = TRUE)
    tags$dl(class = "facts",
      tags$dt("Elevation model"), tags$dd(rv$terrain$name),
      tags$dt("Coordinate system"), tags$dd(if (is.na(crs$name)) "Projected" else crs$name),
      tags$dt("Cell size"), tags$dd(g$cell),
      tags$dt("Grid size"), tags$dd(g$cells),
      tags$dt("Extent"), tags$dd(paste(show_number(g$span[1] * u()$len, 4), "\u00d7",
                                       show_number(g$span[2] * u()$len, 4), u()$len_short)))
  })
  observeEvent(input$dem_file, {
    f <- input$dem_file
    t <- withProgress(message = "Loading elevation model", value = 0.4, try_tell({
      t <- open_terrain(f$datapath[1], input$z_unit, sub("\\.[^.]+$", "", f$name[1]))
      if (terra::ncell(t$dem) > 2e7)
        tell("The model exceeds 20 million cells. Zoom to the study area and select Clip to map extent.")
      t
    }, "The file could not be loaded."))
    if (!is.null(t)) set_terrain(t)
  })
  observeEvent(input$z_unit, {
    if (!rv$terrain$example && input$z_unit != rv$terrain$z_unit) {
      t <- rv$terrain
      t$z_unit <- input$z_unit
      stamp <<- t$stamp <- stamp + 1
      rv$terrain <- t
    }
  }, ignoreInit = TRUE)
  observeEvent(input$use_example, set_terrain(example_terrain()))
  observeEvent(input$crop_view, {
    req(input$view)
    t <- rv$terrain
    v <- terra::ext(input$view[c(1, 3, 2, 4)])
    e <- terra::project(v, from = "EPSG:4326", to = terra::crs(t$dem))
    e <- terra::intersect(e, terra::ext(t$dem))
    if (is.null(e)) return(tell("The elevation model lies outside the map extent."))
    t$dem <- terra::crop(t$dem, e, snap = "out")
    if (!inside(rv$dam, t$dem))
      return(tell("The dam alignment lies outside the map extent. Zoom out to include it."))
    out <- sum(!vapply(store(), function(s) inside(s$dam, t$dem), NA))
    set_terrain(t, TRUE)
    if (out > 0) tell(out, if (out == 1) " scenario lies" else " scenarios lie", " outside the clipped area and cannot be computed there.")
  })
  # Shading would hide the basemap, so it makes room when one is chosen, unless it was
  # set by hand.
  auto_shade <- 100
  observeEvent(input$basemap, {
    send("basemap", name = input$basemap)
    if (isTRUE(input$opacity != auto_shade) && input$opacity < 100 && input$basemap != "none") return()
    auto_shade <<- c(none = 100, imagery = 0, streets = 40)[[input$basemap]]
    updateSliderInput(session, "opacity", value = auto_shade)
  })
  observeEvent(input$opacity, send("opacity", value = input$opacity / 100))

  observeEvent(input$layer_file, {
    f <- input$layer_file
    v <- try_tell(read_layer(f$datapath[1], f$name[1]), "The layer could not be added.")
    if (!is.null(v)) rv$layers[[f$name[1]]] <- v
  })
  observe({
    req(input$map_ready)
    all <- lapply(rv$layers, function(v) {
      v <- move_layer(v, "EPSG:4326")
      terra::values(v) <- NULL
      v
    })
    parts <- Filter(Negate(is.null), lapply(all, geojson))
    # Join the layers into one collection.
    json <- if (length(parts)) paste0("{\"type\":\"FeatureCollection\",\"features\":[",
      paste(vapply(parts, function(p) jsonlite::toJSON(jsonlite::fromJSON(p, simplifyVector = FALSE)$features,
                                                       auto_unbox = TRUE, digits = 8), "") |>
              sub(pattern = "^\\[", replacement = "") |> sub(pattern = "\\]$", replacement = ""),
            collapse = ","), "]}")
    send("shape", name = "layers", json = json)
  })
  # One polygon layer can classify the land.
  polygon_layers <- reactive(names(Filter(function(v) terra::geomtype(v) == "polygons", rv$layers)))
  output$land_choice <- renderUI({
    ok <- Filter(function(n) length(names(rv$layers[[n]])) > 0, polygon_layers())
    if (!length(ok)) return(NULL)
    now <- isolate(input$land_layer)
    pick("land_layer", "Land classification", c("None" = "", ok), if (length(now) && now %in% ok) now)
  })
  output$land_fields <- renderUI({
    n <- input$land_layer
    if (!length(n) || !nzchar(n) || is.null(rv$layers[[n]])) return(NULL)
    pick("land_field", "Class attribute", names(rv$layers[[n]]))
  })
  land <- reactive({
    n <- input$land_layer
    f <- input$land_field
    if (!length(n) || !nzchar(n) || is.null(rv$layers[[n]]) || !length(f) ||
        !f %in% names(rv$layers[[n]])) return(NULL)
    list(layer = rv$layers[[n]], field = f)
  })
  affected <- reactive({
    m <- model()
    l <- slow_level()
    g <- land()
    if (is.null(m) || is.null(g) || is.null(l) || l < m$base_m || l > m$limit_m) return(NULL)
    if (damterra::stage_storage(m, l, engine = "native")$area_m2 == 0) return(NULL)
    tryCatch(damterra::flooded_land(m, l, g$layer, g$field), error = function(e) NULL)
  })
  output$land_table <- renderUI({
    a <- affected()
    if (is.null(a)) return(NULL)
    part("Affected land at the current level", tags$table(class = "list",
      tags$tr(tags$th("Class"), head_unit("Flooded area", u()$area_name), tags$th("Share")),
      lapply(seq_len(min(12, nrow(a))), function(i) tags$tr(tags$td(a$class[i]),
        tags$td(show_number(a$area_m2[i] * u()$area)),
        tags$td(paste0(one_decimal(100 * a$share[i]), "%"))))))
  })
  output$layer_list <- renderUI(if (length(rv$layers)) tags$table(class = "list",
    lapply(names(rv$layers), function(n) tags$tr(tags$td(n), tags$td(
      tags$button(type = "button", `data-send` = "drop_layer", `data-value` = n, "Remove"))))))
  observeEvent(input$drop_layer, rv$layers[[input$drop_layer]] <- NULL)

  # Scenarios -----------------------------------------------------------------------
  ids <- 1L
  new_id <- function() {
    ids <<- ids + 1L
    paste0("s", ids)
  }
  current <- function() list(dam = rv$dam, side = rv$side, culverts = rv$culverts, design = rv$design,
                             pick = rv$pick, level = rv$level)
  # All scenarios, with the active one up to date.
  store <- function() {
    all <- rv$scn
    all[[rv$active]][c("dam", "side", "culverts", "design", "pick", "level")] <- current()
    all
  }
  observe({
    now <- store()
    isolate(if (!identical(now, rv$scn)) rv$scn <- now)
  }, priority = 10)
  activate <- function(id) {
    force(id)
    s <- rv$scn[[id]]
    rv$active <- id
    rv$dam <- s$dam
    rv$side <- s$side
    rv$culverts <- s$culverts
    rv$design <- s$design
    rv$pick <- s$pick
    rv$level <- s$level
    if (!is.null(s$pick)) rv$aim <- s$pick
    rv$range <- rv$site <- NULL
  }
  add_scenario <- function(s) {
    id <- new_id()
    rv$scn <- c(rv$scn, stats::setNames(list(s), id))
    id
  }
  names_now <- function() vapply(rv$scn, `[[`, "", "name")
  colours_now <- function() vapply(rv$scn, `[[`, "", "colour")
  duplicate <- function(id = rv$active) {
    rv$scn <- store()
    s <- rv$scn[[id]]
    s$name <- free_name(paste(sub(" copy( \\([0-9]+\\))?$", "", s$name), "copy"), names_now())
    s$colour <- next_colour(colours_now())
    s$visible <- TRUE
    activate(add_scenario(s))
    tell(s$name, " is now active.")
  }
  begin_empty <- function() {
    rv$scn <- store()
    # The dimensions carry over. A crest elevation belongs to one place, so it does not.
    d <- rv$design
    d$fixed <- FALSE
    d$crest_m <- NA_real_
    activate(add_scenario(new_scenario(next_name(names_now()), next_colour(colours_now()), d, pick = rv$aim)))
    send("mode", name = "dam")
  }
  observeEvent(input$copy_scenario, duplicate())
  observeEvent(input$copy_scenario2, duplicate())
  observeEvent(input$copy_this, if (input$copy_this %in% names(rv$scn)) duplicate(input$copy_this))
  observeEvent(input$new_scenario, begin_empty())
  observeEvent(input$new_scenario2, begin_empty())
  open_scenario <- function(id) if (length(id) && id %in% names(rv$scn) && id != rv$active) {
    rv$scn <- store()
    activate(id)
  }
  observeEvent(input$scenario, open_scenario(input$scenario))
  observeEvent(input$open_scenario, open_scenario(input$open_scenario))
  observeEvent(input$drop_scenario, {
    id <- input$drop_scenario
    req(id %in% names(rv$scn))
    all <- store()
    name <- all[[id]]$name
    all[[id]] <- NULL
    if (!length(all)) all <- stats::setNames(list(new_scenario("Scenario 1", scenario_colours[1], rv$design)), new_id())
    rv$scn <- all
    if (!rv$active %in% names(all)) activate(names(all)[1])
    tell(name, " was deleted. Use Undo to restore it.")
  })
  observeEvent(input$rename_scenario, {
    x <- input$rename_scenario
    req(x$id %in% names(rv$scn))
    name <- substr(trimws(gsub("[\r\n]+", " ", x$name)), 1, 60)
    if (!nzchar(name)) name <- rv$scn[[x$id]]$name
    rv$scn[[x$id]]$name <- free_name(name, names_now()[names(rv$scn) != x$id])
  })
  observeEvent(input$see_scenario, {
    x <- input$see_scenario
    req(x$id %in% names(rv$scn))
    rv$scn[[x$id]]$visible <- isTRUE(x$on)
    if (isTRUE(x$on) && !isTRUE(input$show_all)) updateCheckboxInput(session, "show_all", value = TRUE)
  })
  observeEvent(input$toggle_all, updateCheckboxInput(session, "show_all", value = !isTRUE(input$show_all)))
  observe(send("pressed", id = "toggle_all", on = isTRUE(input$show_all)))
  observe({
    now <- names_now()
    updateSelectInput(session, "scenario", choices = stats::setNames(names(rv$scn), now), selected = rv$active)
    send("colour", value = rv$scn[[rv$active]]$colour)
  })

  # Undo and redo ---------------------------------------------------------------------
  # Steps cover alignments, culverts, dam sections and the list of scenarios.
  history <- new.env()
  history$past <- history$future <- list()
  history$at <- Sys.time()
  picture_of <- function() {
    all <- store()
    list(active = rv$active, scn = all)
  }
  shape_of <- function(x) lapply(x$scn, `[`, c("name", "colour", "dam", "side", "culverts", "design"))
  forget <- function() {
    history$past <- history$future <- list()
    history$last <- picture_of()
    rv$undo <- rv$redo <- 0L
  }
  watch_history <- function() {
    now <- picture_of()
    was <- history$last
    history$last <- now
    if (is.null(was)) return()
    a <- shape_of(was)
    b <- shape_of(now)
    if (identical(a, b)) return()
    # Working out the upstream side of a new dam is not a step of its own.
    if (identical(names(a), names(b)) && is.null(a[[was$active]]$side) && !is.null(a[[was$active]]$dam)) {
      a[[was$active]]$side <- b[[was$active]]$side
      if (identical(a, b)) return()
    }
    # Quick changes to dimensions count as one.
    plain <- function(x) lapply(x, `[`, c("name", "colour", "dam", "side", "culverts"))
    quick <- identical(plain(a), plain(b)) && Sys.time() - history$at < 1.5 && length(history$past) > 0
    history$at <- Sys.time()
    if (!quick) history$past <- utils::tail(c(history$past, list(was)), 60)
    history$future <- list()
    rv$undo <- length(history$past)
    rv$redo <- 0L
  }
  observe({
    store()
    isolate(watch_history())
  }, priority = 5)
  step_history <- function(from, to) {
    watch_history()
    n <- length(history[[from]])
    if (!n) return()
    x <- history[[from]][[n]]
    history[[from]] <- history[[from]][-n]
    history[[to]] <- c(history[[to]], list(picture_of()))
    rv$scn <- x$scn
    activate(x$active)
    history$last <- picture_of()
    history$at <- Sys.time() - 10
    rv$undo <- length(history$past)
    rv$redo <- length(history$future)
  }
  observeEvent(input$undo, step_history("past", "future"))
  observeEvent(input$redo, step_history("future", "past"))
  observe({
    send("enabled", id = "undo", on = rv$undo > 0)
    send("enabled", id = "redo", on = rv$redo > 0)
  })

  # The dam ------------------------------------------------------------------------
  set_dam <- function(dam, side = NULL) {
    rv$dam <- dam
    rv$side <- side
    rv$range <- rv$site <- NULL
    if (is.null(rv$pick)) {
      rv$level <- NULL
      rv$pick <- rv$aim
    }
  }
  # Changes to the shape of a dam keep the water level that was set by hand.
  reshape_dam <- function(dam, side = rv$side) {
    rv$dam <- dam
    rv$side <- side
    rv$range <- rv$site <- NULL
  }
  observeEvent(input$drawn_dam, {
    xy <- do.call(rbind, lapply(input$drawn_dam$points, unlist))
    set_dam(to_terrain(xy, rv$terrain$dem))
  })
  observeEvent(input$moved_dam, {
    xy <- do.call(rbind, lapply(input$moved_dam$points, unlist))
    new <- to_terrain(xy, rv$terrain$dem)
    # Vertices that did not move keep their exact coordinates.
    if (!is.null(rv$dam)) for (i in seq_len(nrow(new))) {
      d <- sqrt(rowSums(sweep(rv$dam, 2, new[i, ])^2))
      if (min(d) < 1e-3) new[i, ] <- rv$dam[which.min(d), ]
    }
    reshape_dam(new)
  })
  observeEvent(input$typed_vertex, {
    x <- input$typed_vertex
    d <- rv$dam
    v <- suppressWarnings(as.numeric(gsub("[, ]", "", x$value)))
    req(d, x$i <= nrow(d))
    if (!is.finite(v)) return(tell("Enter a number for the coordinate."))
    d[x$i, if (x$axis == "x") 1 else 2] <- v
    if (!inside(d, rv$terrain$dem)) {
      # Draw the table again, so that the old value returns.
      rv$again <- if (is.null(rv$again)) 1 else rv$again + 1
      return(tell("This point lies outside the elevation data."))
    }
    reshape_dam(d)
  })
  observeEvent(input$insert_vertex, {
    i <- as.integer(input$insert_vertex)
    d <- rv$dam
    req(d, i < nrow(d))
    reshape_dam(rbind(d[seq_len(i), ], (d[i, ] + d[i + 1, ]) / 2, d[-seq_len(i), , drop = FALSE]))
  })
  observeEvent(input$drop_vertex, {
    i <- as.integer(input$drop_vertex)
    d <- rv$dam
    req(d, i <= nrow(d))
    if (nrow(d) <= 2) return(tell("An alignment needs two vertices. Use Delete dam to remove it."))
    reshape_dam(d[-i, , drop = FALSE])
  })
  observeEvent(input$too_few, tell("An alignment needs two vertices. Use Delete dam to remove it."))
  observeEvent(input$apply_axis, {
    xy <- try_tell(parse_axis(input$axis_text, rv$terrain$dem), "The alignment was not changed.")
    if (!is.null(xy)) set_dam(xy)
  })
  observeEvent(input$clear_dam, {
    if (is.null(rv$dam)) return(tell("No alignment is defined."))
    set_dam(NULL)
    tell("The dam was deleted. Use Undo to restore it.")
  })
  observeEvent(input$swap_side, if (!is.null(rv$side)) {
    rv$side <- -rv$side
    rv$range <- NULL
  })
  output$vertices <- renderUI({
    d <- rv$dam
    rv$again
    if (is.null(d)) return(NULL)
    z <- terra::extract(rv$terrain$dem, d)[, 1] * z_metres(rv$terrain) * u()$len
    unit <- crs_unit()
    cell <- function(i, axis, v) tags$td(tags$input(type = "text", inputmode = "decimal", class = "coordinate",
      value = formatC(v, format = "f", digits = 1), `data-vertex` = i, `data-axis` = axis,
      `aria-label` = paste("Vertex", i, if (axis == "x") "easting" else "northing")))
    row_button <- function(what, i, sign, title, off = FALSE) tags$button(type = "button", class = "sign", `data-send` = what,
      `data-value` = i, title = title, `aria-label` = title, disabled = if (off) NA, sign)
    n <- nrow(d)
    tags$table(class = "list vertices",
      tags$tr(tags$th("No."), head_unit("Easting", unit), head_unit("Northing", unit),
              head_unit("Ground", u()$len_short), tags$th()),
      lapply(seq_len(n), function(i) tags$tr(`data-row` = i, tags$td(i), cell(i, "x", d[i, 1]), cell(i, "y", d[i, 2]),
        tags$td(one_decimal(z[i])), tags$td(class = "acts",
          row_button("insert_vertex", i, "+", paste("Insert a vertex after", i), i == n),
          row_button("drop_vertex", i, "\u00d7", paste("Delete vertex", i), n <= 2)))))
  })
  observe(updateTextAreaInput(session, "axis_text", value = if (is.null(rv$dam)) "" else
    paste0(formatC(rv$dam[, 1], format = "f", digits = 2), ", ", formatC(rv$dam[, 2], format = "f", digits = 2),
           collapse = "\n")))

  # A model, or a sentence that says why there is none. Recent ones are kept, because
  # working out the water side of a new dam would otherwise solve it twice.
  models <- keeper(30)
  solve_dam <- function(dam, side, culverts) {
    if (is.null(dam)) return(NULL)
    t <- rv$terrain
    models(list(t$stamp, dam, side, culverts), function() {
      m <- withProgress(message = "Computing reservoir", value = 0.5, tryCatch({
        gap <- 3 * max(terra::res(t$dem))
        up <- if (!is.null(side)) point_beside(dam, side, gap)
        suppressMessages(damterra::dam_model(t$dem, dam, up, z_unit = t$z_unit, culverts = culverts))
      }, error = plain_words))
      if (is.null(side) && inherits(m, "dam_model"))
        models(list(t$stamp, dam, side_of(dam, m$upstream), culverts), function() m)
      m
    })
  }
  fit <- reactive(solve_dam(rv$dam, rv$side, rv$culverts))
  model <- reactive({
    m <- fit()
    if (inherits(m, "dam_model")) m
  })
  # Remember the side that was worked out, so that moving a point keeps it.
  observe({
    m <- model()
    if (!is.null(m) && is.null(isolate(rv$side)))
      isolate(rv$side <- side_of(rv$dam, m$upstream))
  })
  observe({
    req(input$map_ready)
    dam <- rv$dam
    if (is.null(dam)) return(send("dam", points = list()))
    side <- rv$side
    p <- to_map(dam, rv$terrain$dem)
    send("dam", points = lapply(seq_len(nrow(p)), function(i) p[i, ]),
         teeth = if (!is.null(side)) geojson(dam_teeth(dam, side, terra::crs(rv$terrain$dem))))
  })
  # The ground covered by an embankment or wall at the current level.
  observe({
    req(input$map_ready)
    m <- model()
    l <- slow_level()
    f <- if (!is.null(m) && !is.null(l) && design()$type != "sheet")
      tryCatch(damterra::dam_footprint(m, l, design()), error = function(e) NULL)
    send("footprint", json = geojson(f))
  })
  observeEvent(input$extend, {
    m <- model()
    if (is.null(m)) return(tell(need_axis))
    # Aim a tenth deeper than now, and high enough for the freeboard.
    goal <- m$limit_m + max(0.1 * (m$limit_m - m$base_m), design()$freeboard_m)
    t <- rv$terrain
    out <- try_tell(damterra::extend_dam(t$dem, rv$dam, goal, z_unit = t$z_unit),
                    "The alignment was not changed.")
    if (!is.null(out)) reshape_dam(out)
  })
  output$dam_facts <- renderUI({
    if (is.null(rv$dam)) return(tags$p(class = "using", "No alignment defined. Select Draw alignment and mark the axis ",
                                       "from abutment to abutment."))
    m <- fit()
    if (is.character(m)) return(tags$div(class = "warn", m))
    why <- c("lower dam end" = "Limited by the lower abutment. Extend the alignment to increase capacity.",
             "bypass around dam" = "Limited by flow around an abutment.",
             "edge of DEM" = "Limited by the extent of the elevation data. Actual capacity is not established.",
             "gap in DEM" = "Limited by a gap in the elevation data. Actual capacity is not established.")
    tagList(
      tags$dl(class = "facts",
        tags$dt("Axis length"), tags$dd(paste(show_number(m$length_m * u()$len), u()$len_short)),
        tags$dt("Lowest ground at axis"), tags$dd(paste(one_decimal(m$base_m * u()$len), u()$len_short)),
        tags$dt("Maximum water surface"), tags$dd(paste(one_decimal(m$limit_m * u()$len), u()$len_short)),
        tags$dt("Maximum storage"), tags$dd(paste(show_number(m$capacity_m3 * u()$vol), u()$vol_short))),
      note(why[[m$limit_reason]]))
  })

  # Type and section of the dam ------------------------------------------------------
  # The dimensions live here in metres. Fields show them, and only a changed field writes back.
  thick_unit <- function() if (rv$design$type == "sheet") (if (u()$us) 1 / 0.0254 else 1000) else u()$len
  fields <- list(
    freeboard = list(get = function(d) d$freeboard_m, set = function(d, v) { d$freeboard_m <- v; d },
                     unit = function() u()$len),
    crest_level = list(get = function(d) d$crest_m, set = function(d, v) { d$crest_m <- v; d },
                       unit = function() u()$len),
    crest_width = list(get = function(d) d$dims[[d$type]][["width"]],
                       set = function(d, v) { d$dims[[d$type]][["width"]] <- v; d }, unit = function() thick_unit()),
    embedment = list(get = function(d) d$dims[[d$type]][["deep"]],
                     set = function(d, v) { d$dims[[d$type]][["deep"]] <- v; d }, unit = function() u()$len),
    slope_up = list(get = function(d) d$dims[[d$type]][["up"]],
                    set = function(d, v) { d$dims[[d$type]][["up"]] <- v; d }, unit = function() 1),
    slope_down = list(get = function(d) d$dims[[d$type]][["down"]],
                      set = function(d, v) { d$dims[[d$type]][["down"]] <- v; d }, unit = function() 1))
  as_shown <- function(id) {
    v <- fields[[id]]$get(rv$design) * fields[[id]]$unit()
    if (is.finite(v)) tidy_number(v, if (id == "crest_level") 6 else 4) else NA_real_
  }
  observe({
    for (id in names(fields)) {
      v <- as_shown(id)
      now <- isolate(input[[id]])
      if (!isTRUE(all.equal(as.numeric(now), v))) updateNumericInput(session, id, value = if (is.na(v)) "" else v)
    }
    d <- rv$design
    if (!identical(isolate(input$dam_type), d$type)) updateRadioButtons(session, "dam_type", selected = d$type)
    rule <- if (d$fixed) "fixed" else "follow"
    if (!identical(isolate(input$crest_rule), rule)) updateRadioButtons(session, "crest_rule", selected = rule)
  })
  lapply(names(fields), function(id) observeEvent(input[[id]], {
    v <- input[[id]]
    if (length(v) != 1L || !is.finite(v) || (v < 0 && id != "crest_level")) return()
    if (isTRUE(all.equal(as.numeric(v), as_shown(id)))) return()
    new <- fields[[id]]$set(rv$design, v / fields[[id]]$unit())
    x <- new$dims[[new$type]]
    if (sum(x[c("width", "up", "down")]) == 0) return(tell("The dam needs a width or a side slope."))
    rv$design <- new
  }, ignoreInit = TRUE))
  observeEvent(input$dam_type, if (input$dam_type != rv$design$type) rv$design$type <- input$dam_type, ignoreInit = TRUE)
  observeEvent(input$crest_rule, {
    fixed <- input$crest_rule == "fixed"
    if (fixed == rv$design$fixed) return()
    d <- rv$design
    d$fixed <- fixed
    # Begin with the crest where it is now.
    if (fixed && !is.finite(d$crest_m)) {
      l <- level()
      d$crest_m <- if (is.null(l)) NA_real_ else l + d$freeboard_m
    }
    rv$design <- d
  }, ignoreInit = TRUE)
  design <- reactive(as_design(rv$design))
  words <- reactive(quantity_words(design()$type, u()))
  bank <- reactive({
    m <- model()
    l <- slow_level()
    if (is.null(m) || is.null(l) || l <= m$base_m || l > m$limit_m) return(NULL)
    tryCatch(damterra::embankment(m, l, design()), error = function(e) NULL)
  })
  output$section_figure <- renderUI({
    b <- bank()
    m <- model()
    if (is.null(b) || b$height_m <= 0) return(NULL)
    section_figure(design(), b$height_m, min(b$height_m, max(0, b$level_m - m$base_m)), u())
  })
  output$bank_facts <- renderUI({
    b <- bank()
    if (is.null(b)) return(NULL)
    w <- words()
    fact <- function(name, value) list(tags$dt(name), tags$dd(value))
    tagList(
      tags$dl(class = "facts",
        fact("Crest elevation", paste(one_decimal(b$crest_m * u()$len), u()$len_short)),
        fact("Freeboard", paste(one_decimal(b$freeboard_m * u()$len), u()$len_short)),
        fact("Maximum height", paste(one_decimal(b$height_m * u()$len), u()$len_short)),
        fact(w$fill, paste(show_number(w$of(b)), w$unit)),
        if (w$sheet) fact("Exposed face area", paste(show_number(b$face_m2 * w$square), w$square_unit)) else list(
          fact("Footprint", paste(show_number(b$footprint_m2 * u()$area), u()$area_name)),
          if (b$foundation_m3 > 0) fact(if (design()$type == "wall") "Foundation volume" else "Stripping volume",
                                        paste(show_number(b$foundation_m3 * u()$fill), u()$fill_short)),
          fact("Storage displaced by upstream face", paste(show_number(b$displaced_m3 * u()$vol), u()$vol_short)))),
      if (b$freeboard_m < 0) tags$div(class = "warn", "The water surface is above the fixed crest."),
      if (!b$closed) tags$div(class = "warn", "The crest does not meet ground at both abutments. Quantities are understated."))
  })

  # Drainage ----------------------------------------------------------------------
  output$engine_choice <- renderUI(if (damterra::whitebox_ready())
    pick("engine", "Flow-routing method", c("damterra (depression filling)" = "native/fill",
                                            "WhiteboxTools (depression filling)" = "whitebox/fill",
                                            "WhiteboxTools (breaching)" = "whitebox/breach")))
  flows <- keeper(4)
  flow_for <- function(culverts) {
    t <- rv$terrain
    engine <- if (is.null(input$engine)) "native/fill" else input$engine
    flows(list(t$stamp, culverts, engine), function() {
      e <- strsplit(engine, "/")[[1]]
      withProgress(message = "Routing flow", value = 0.4,
        damterra::flow_network(t$dem, z_unit = t$z_unit, culverts = culverts, engine = e[1], method = e[2]))
    })
  }
  areas <- keeper(24)
  catchment_for <- function(m, dam, side, culverts) {
    areas(list(rv$terrain$stamp, dam, side, culverts, input$engine), function()
      tryCatch(suppressWarnings(damterra::dam_catchment(m, flow = flow_for(culverts))), error = plain_words))
  }
  catchment <- reactive({
    m <- model()
    if (is.null(m)) return(need_axis)
    catchment_for(m, rv$dam, rv$side, rv$culverts)
  })
  want_catchment <- reactive(isTRUE(input$show_catchment) ||
                               (identical(input$basis, "storm") && identical(input$area_from, "dam")))
  output$catchment_facts <- renderUI({
    if (!want_catchment() || is.null(model())) return(NULL)
    a <- catchment()
    if (is.character(a)) return(tags$div(class = "warn", a))
    tagList(tags$dl(class = "facts", tags$dt("Drainage area"),
                    tags$dd(paste0(if (!a$complete) "> ", show_number(a$area_m2 * u()$area), " ", u()$area_name))),
            if (!a$complete) tags$div(class = "warn",
              "The drainage area reaches the edge of the elevation data. The value is a minimum."))
  })
  observe({
    req(input$map_ready)
    json <- NULL
    if (isTRUE(input$show_catchment) && !is.null(model())) {
      a <- catchment()
      if (!is.character(a)) json <- geojson(a$outline)
    }
    send("shape", name = "catchment", json = json)
  })

  # Culverts ----------------------------------------------------------------------
  observeEvent(input$look_culverts, {
    t <- rv$terrain
    s <- withProgress(message = "Detecting embankment crossings", value = 0.5,
                      try_tell(damterra::suggest_culverts(t$dem, z_unit = t$z_unit)))
    if (is.null(s)) return()
    if (!nrow(s)) return(tell("No candidate crossings were detected."))
    s <- s[seq_len(min(12, nrow(s)))]
    g <- terra::geom(s)
    i <- seq(1, nrow(g), 2)
    rv$ideas <- list(lines = unname(cbind(g[i, c("x", "y"), drop = FALSE], g[i + 1, c("x", "y"), drop = FALSE])),
                     table = as.data.frame(s))
  })
  add_culvert <- function(row) {
    now <- rv$culverts
    if (!is.null(now) && any(rowSums(abs(sweep(now, 2, row))) < 1e-6)) return()
    rv$culverts <- rbind(now, row, deparse.level = 0)
  }
  observeEvent(input$drawn_culvert, {
    p <- to_terrain(do.call(rbind, lapply(input$drawn_culvert$points, unlist)), rv$terrain$dem)
    add_culvert(c(p[1, ], p[2, ]))
  })
  observeEvent(input$use_idea, add_culvert(rv$ideas$lines[as.integer(input$use_idea), ]))
  observeEvent(input$drop_culvert, {
    left <- rv$culverts[-as.integer(input$drop_culvert), , drop = FALSE]
    rv$culverts <- if (nrow(left)) left
  })
  output$culvert_list <- renderUI({
    ideas <- rv$ideas
    now <- rv$culverts
    act <- function(what, i, text) tags$button(type = "button", `data-send` = what, `data-value` = i, text)
    tagList(
      if (!is.null(now)) tags$table(class = "list",
        tags$tr(tags$th("Defined"), head_unit("Length", u()$len_short), tags$th()),
        lapply(seq_len(nrow(now)), function(i) tags$tr(tags$td(paste("Culvert", i)),
          tags$td(show_number(sqrt(sum((now[i, 3:4] - now[i, 1:2])^2)) *
                                terra::linearUnits(rv$terrain$dem) * u()$len)),
          tags$td(act("drop_culvert", i, "Remove"))))),
      if (!is.null(ideas)) tagList(
        note("Candidates are depressions behind narrow ridges, largest first. Many are natural. Verify against ",
             "imagery before adding a culvert."),
        tags$table(class = "list",
          tags$tr(tags$th("Candidate"), head_unit("Length", u()$len_short),
                  head_unit("Depression", u()$vol_short), tags$th()),
          lapply(seq_len(nrow(ideas$lines)), function(i) tags$tr(tags$td(i),
            tags$td(show_number(ideas$table$length_m[i] * u()$len)),
            tags$td(show_number(ideas$table$hollow_m3[i] * u()$vol)),
            tags$td(act("use_idea", i, "Add")))))))
  })
  observe({
    req(input$map_ready)
    dem <- rv$terrain$dem
    items <- function(l) lapply(seq_len(nrow(l)), function(i) {
      p <- to_map(rbind(l[i, 1:2], l[i, 3:4]), dem)
      list(n = i, line = list(p[1, ], p[2, ]))
    })
    send("marks", name = "ideas", title = "Candidate culvert", input = "use_idea",
         items = if (!is.null(rv$ideas)) items(rv$ideas$lines) else list())
    now <- rv$culverts
    json <- if (!is.null(now)) geojson(terra::vect(
      unname(cbind(rep(seq_len(nrow(now)), each = 2), 1, matrix(t(now), ncol = 2, byrow = TRUE))),
      type = "lines", crs = terra::crs(dem)))
    send("shape", name = "culverts", json = json)
  })

  # Volumes and answers -------------------------------------------------------------
  # `area` gives the drainage area when it is not typed in.
  storm_for <- function(area) {
    rows <- parse_rows(input$rain, "storm")
    share <- input$coefficient
    if (!length(share) || !is.finite(share) || share <= 0 || share > 1)
      stop("The runoff coefficient must be greater than 0 and not more than 1.", call. = FALSE)
    credit <- if (length(input$credit) && is.finite(input$credit)) max(0, input$credit) else 0
    typed <- identical(input$area_from, "typed")
    if (typed) {
      if (!length(input$area) || !is.finite(input$area) || input$area <= 0)
        stop("Enter the drainage area.", call. = FALSE)
      area <- input$area / u()$area
    } else area <- area()
    t <- damterra::storm_runoff(area, rows$value, share, credit / u()$vol, area_unit = "m2",
                                rain_unit = u()$rain, volume_unit = "m3")
    list(rows = rows, table = t, spec = list(area_m2 = if (typed) area, rain = rows$value,
      coefficient = share, credit_m3 = credit / u()$vol, rain_unit = u()$rain))
  }
  area_of <- function(m, ...) function() {
    if (is.null(m)) stop("Define a dam alignment to delineate its drainage area.", call. = FALSE)
    a <- catchment_for(m, ...)
    if (is.character(a)) stop(a, call. = FALSE)
    a$area_m2
  }
  storm <- reactive(storm_for(area_of(model(), rv$dam, rv$side, rv$culverts)))
  needs_from <- function(storm) tryCatch({
    if (identical(input$basis, "storm")) {
      s <- storm()
      data.frame(label = s$rows$label, required_m3 = s$table$required, rain = s$rows$value)
    } else {
      rows <- parse_rows(input$volumes, "volume")
      data.frame(label = rows$label, required_m3 = exact_volumes(rows))
    }
  }, error = plain_words)
  # Values that were converted for display are used as first entered.
  exact_volumes <- function(rows) {
    x <- entered$volumes
    if (!is.null(x) && identical(x$text, input$volumes) && length(x$x) == nrow(rows)) x$x else rows$value / u()$vol
  }
  needs <- reactive(needs_from(storm))
  answers <- reactive({
    m <- model()
    n <- needs()
    if (is.null(m) || is.character(n)) return(NULL)
    damterra::stage_for_volume(m, n$required_m3)
  })
  chosen <- reactive({
    n <- needs()
    if (is.character(n) || is.null(rv$pick)) return(NULL)
    min(rv$pick, nrow(n))
  })
  level_for <- function(m, answers, pick, level) {
    if (!is.null(pick) && !is.null(answers)) {
      i <- min(pick, nrow(answers))
      if (answers$status[i] == "ok") return(answers$level_m[i])
    }
    if (!is.null(level)) return(min(m$limit_m, max(m$base_m, level)))
    m$limit_m
  }
  level <- reactive({
    m <- model()
    if (!is.null(m)) level_for(m, answers(), chosen(), rv$level)
  })
  observeEvent(input$pick_need, {
    rv$pick <- rv$aim <- as.integer(input$pick_need)
    rv$level <- NULL
  })
  observeEvent(input$dragged_level, {
    rv$pick <- NULL
    rv$level <- input$dragged_level
  })
  held <- reactive({
    m <- model()
    if (!is.null(m)) damterra::stage_storage(m, level(), engine = "native")
  })

  output$needs_table <- renderUI({
    n <- needs()
    if (is.character(n)) return(tags$div(class = "warn", n))
    a <- answers()
    i <- chosen()
    wide <- identical(input$basis, "storm")
    part("Required water level",
      if (is.null(a)) note("Define a dam alignment to compute the water level for each requirement."),
      tags$table(class = "list",
        tags$tr(tags$th(if (wide) "Storm" else "Requirement"), head_unit("Volume", u()$vol_short),
                head_unit("Elevation", u()$len_short), head_unit("Depth", u()$len_short),
                head_unit("Area", u()$area_name)),
        lapply(seq_len(nrow(n)), function(k) tags$tr(
          class = if (identical(k, i)) "on", `data-send` = "pick_need", `data-value` = k,
          tags$td(tags$button(type = "button", `data-send` = "pick_need", `data-value` = k, n$label[k])),
          tags$td(as_given(n$required_m3[k] * u()$vol)),
          if (is.null(a)) lapply(1:3, function(x) tags$td("\u2013")) else if (a$status[k] == "ok")
            list(tags$td(one_decimal(a$level_m[k] * u()$len)), tags$td(one_decimal(a$depth_m[k] * u()$len)),
                 tags$td(show_number(a$area_m2[k] * u()$area)))
          else tags$td(class = "bad", colspan = 3, if (a$status[k] == "exceeds limit")
            paste("Short by", show_number(a$short_m3[k] * u()$vol), u()$vol_short) else "Spills to side basin")))),
      note(if (wide) "Volumes are net of available storage. ", "Select a row to set the water level."))
  })

  # One line on what is shown or what is wrong.
  output$status <- renderUI({
    line <- function(..., bad = FALSE) tags$div(class = if (bad) "bad", tags$span(paste0(...)))
    if (is.null(rv$dam)) return(line("No dam alignment defined. Select Draw alignment and mark the axis across the valley."))
    m <- fit()
    if (is.character(m)) return(line(m, bad = TRUE))
    b <- bank()
    if (!is.null(b) && b$freeboard_m < -1e-6)
      return(line("The water surface is ", one_decimal(-b$freeboard_m * u()$len), " ", u()$len_short,
                  " above the fixed crest. Raise the crest or lower the water level.", bad = TRUE))
    i <- chosen()
    n <- needs()
    a <- answers()
    if (is.null(i) || is.null(a)) return(NULL)
    if (a$status[i] == "ok") return(NULL)
    if (a$status[i] == "exceeds limit")
      line("This alignment cannot store the ", n$label[i], " requirement. Shortfall: ",
           show_number(a$short_m3[i] * u()$vol), " ", u()$vol_short, ".", bad = TRUE) else
      line("No single level stores exactly the ", n$label[i], " requirement, because the reservoir spills into a side basin.",
           bad = TRUE)
  })
  outputOptions(output, "status", suspendWhenHidden = FALSE)
  figure <- function(name, value, unit = NULL, main = FALSE)
    tags$div(class = if (main) "main", tags$dt(name), tags$dd(value, if (!is.null(unit)) tags$small(unit)))
  output$strip <- renderUI({
    s <- held()
    known <- function(x, how) if (is.null(s)) "\u2013" else how(x)
    tags$dl(
      figure("Water surface elev.", known(s$level_m * u()$len, one_decimal), u()$len_short),
      figure("Depth at dam", known(s$depth_m * u()$len, one_decimal), u()$len_short),
      figure("Storage", known(s$volume_m3 * u()$vol, show_number), u()$vol_short, TRUE),
      figure("Reservoir area", known(s$area_m2 * u()$area, show_number), u()$area_name))
  })
  output$strip_fill <- renderUI({
    b <- bank()
    shown <- function(x) if (is.null(b)) "\u2013" else show_number(x)
    tags$dl(
      figure("Crest length", shown(b$crest_length_m * u()$len), u()$len_short),
      figure(words()$fill, shown(words()$of(b)), words()$unit),
      if (words()$sheet) figure("Dam height", if (is.null(b)) "\u2013" else one_decimal(b$height_m * u()$len), u()$len_short) else
        figure(if (design()$type == "wall") "Net storage : wall" else "Net storage : fill", shown(b$storage_ratio)))
  })

  observe({
    req(input$map_ready)
    m <- model()
    if (is.null(m)) return(send("section"))
    s <- damterra::stage_storage(m, seq(m$base_m, m$limit_m, length.out = 160), engine = "native")
    a <- answers()
    n <- needs()
    ok <- if (!is.null(a)) which(a$status == "ok")
    ct <- m$contact
    session$sendCustomMessage("studio-section", list(
      base = m$base_m, limit = m$limit_m, length = m$length_m,
      distance = m$profile$distance_m, ground = m$profile$ground_m,
      contact = lapply(seq_len(nrow(ct)), function(k)
        list(ct$from[k], ct$to[k], if (is.finite(ct$level[k])) ct$level[k] else NA)),
      level = s$level_m, volume = s$volume_m3,
      marks = lapply(ok, function(k) list(level = a$level_m[k], volume = n$required_m3[k],
                                          label = n$label[k], n = k)),
      len = u()$len, lenName = u()$len_name, lenShort = u()$len_short, vol = u()$vol,
      volName = u()$vol_short, freeboard = design()$freeboard_m, crest = design()$crest_width_m,
      up = design()$slope_up, down = design()$slope_down, deep = design()$embedment_m,
      fixed = if (is.null(design()$crest_m)) NA else design()$crest_m, type = design()$type))
    send("level", value = isolate(level()))
  })
  observe({
    req(input$map_ready)
    l <- level()
    if (!is.null(l)) send("level", value = l)
  })
  slow_level <- debounce(level, 120)
  # The long section is traced only once somebody looks at it.
  long <- reactive({
    m <- model()
    if (!is.null(m)) tryCatch(damterra::valley_profile(m), error = function(e) NULL)
  })
  observe({
    req(input$map_ready, identical(input$section_view, "long"))
    p <- long()
    k <- if (!is.null(p)) unique(round(seq(1, nrow(p), length.out = min(400, nrow(p)))))
    session$sendCustomMessage("studio-long", list(distance = p$distance_m[k], ground = p$ground_m[k]))
  })
  observe({
    req(input$map_ready)
    m <- model()
    l <- slow_level()
    p <- if (!is.null(m) && !is.null(l) && l >= m$base_m && l <= m$limit_m) pool_picture(m, l)
    if (is.null(p)) send("pool", url = NULL) else send("pool", url = p$url, bounds = p$bounds,
                                                       top = show_number(p$top_m * u()$len), unit = u()$len_short)
  })

  # One volume that the other tabs work with.
  target <- reactive({
    n <- needs()
    if (is.character(n)) return(NULL)
    # The volume picked last, even if the water line has been dragged since.
    i <- min(rv$aim, nrow(n))
    list(label = n$label[i], m3 = n$required_m3[i], rain = n$rain[i])
  })
  target_note <- function() renderUI({
    t <- target()
    if (is.null(t)) return(tags$div(class = "warn", need_volume))
    tags$p(class = "using", HTML(paste0("Requirement: <b>", htmltools::htmlEscape(t$label), "</b>, ",
      as_given(t$m3 * u()$vol), " ", u()$vol_short)))
  })

  # Finding sites -------------------------------------------------------------------
  by_runoff <- reactive(identical(input$basis, "storm") && identical(input$area_from, "dam"))
  output$site_target <- renderUI({
    t <- target()
    if (is.null(t)) return(tags$div(class = "warn", need_volume))
    name <- htmltools::htmlEscape(t$label)
    tags$p(class = "using", HTML(if (by_runoff())
      paste0("Requirement: <b>", name, "</b> runoff from the drainage area of each site") else
      paste0("Requirement: <b>", name, "</b>, ", as_given(t$m3 * u()$vol), " ", u()$vol_short)))
  })
  output$avoid_choice <- renderUI({
    ok <- polygon_layers()
    if (length(ok)) pick("avoid", "Exclusion zone (must not be flooded)", c("None" = "", ok))
  })
  output$land_limit_choice <- renderUI({
    g <- land()
    if (is.null(g)) return(NULL)
    kinds <- sort(unique(as.character(g$layer[[g$field]][[1]])))
    if (length(kinds) > 40) return(NULL)
    tagList(tags$div(class = "tick-list",
              checkboxGroupInput("restricted", "Restricted land classes", kinds)),
            numericInput("restricted_area", paste0("Permitted flooding of each (", u()$area_name, ")"), 0, 0))
  })
  observeEvent(input$find, {
    t <- rv$terrain
    goal <- target()
    if (is.null(goal)) return(tell(need_volume))
    all <- c("storage_ratio", "depth_m", "length_m", "area_m2")
    s <- withProgress(message = "Screening alignments", value = 0, try_tell({
      args <- list(t$dem, max_length = map_unit(input$max_length / u()$len),
                   max_depth_m = input$max_depth / u()$len, n = input$site_n,
                   rank_by = if (input$rank_by == "all") all else input$rank_by,
                   z_unit = t$z_unit, culverts = rv$culverts, design = design(),
                   overlap = !isTRUE(input$apart), progress = function(x) setProgress(x))
      if (by_runoff()) {
        args$runoff <- goal$rain * input$coefficient
        args$runoff_unit <- u()$rain
      } else args$volume <- goal$m3
      if (length(input$min_catchment) && is.finite(input$min_catchment))
        args$min_catchment_m2 <- input$min_catchment / u()$area
      if (length(input$max_catchment) && is.finite(input$max_catchment))
        args$max_catchment_m2 <- input$max_catchment / u()$area
      if (!is.null(land()) && length(input$restricted)) {
        args$land <- land()$layer
        args$land_field <- land()$field
        limit <- if (length(input$restricted_area) && is.finite(input$restricted_area))
          max(0, input$restricted_area) / u()$area else 0
        args$land_limits <- stats::setNames(rep(limit, length(input$restricted)), input$restricted)
      }
      if (isTRUE(input$only_view)) {
        v <- terra::as.polygons(terra::ext(input$view[c(1, 3, 2, 4)]), crs = "EPSG:4326")
        args$within <- terra::project(terra::densify(v, 500), terra::crs(t$dem))
      }
      if (length(input$avoid) && nzchar(input$avoid)) args$avoid <- rv$layers[[input$avoid]]
      suppressWarnings(do.call(damterra::find_dam_sites, args))
    }))
    if (is.null(s)) return()
    if (is.null(s$table)) {
      rv$sites <- NULL
      why <- sort(table(s$crossings$status), decreasing = TRUE)
      return(tell("No alignment satisfies the requirement. Most frequent reason: ", names(why)[1],
                  ". Relax the length or depth constraint."))
    }
    rv$sites <- s
    rv$site <- NULL
    send("zoom", bounds = map_bounds(s$dams))
  })
  observe({
    req(input$map_ready)
    s <- rv$sites
    items <- if (!is.null(s)) lapply(seq_len(nrow(s$table)), function(i) {
      p <- to_map(terra::crds(s$dams[i]), rv$terrain$dem)
      q <- to_map(as.matrix(s$table[i, c("x", "y")]), rv$terrain$dem)
      list(n = i, line = lapply(seq_len(nrow(p)), function(k) p[k, ]), at = q[1, ])
    }) else list()
    send("marks", name = "sites", title = "Site", input = "open_site", items = items)
  })
  observeEvent(input$open_site, {
    i <- as.integer(input$open_site)
    s <- rv$sites
    req(s, i <= nrow(s$table))
    dam <- unname(terra::crds(s$dams[i]))
    set_dam(dam, side_of(dam, s$upstream[i, ]))
    rv$site <- i
  })
  observe({
    req(input$map_ready)
    s <- rv$sites
    items <- if (!is.null(s) && isTRUE(input$show_crossings)) {
      x <- s$crossings[s$crossings$status != "selected", ]
      p <- to_map(as.matrix(x[c("x", "y")]), rv$terrain$dem)
      lapply(seq_len(nrow(x)), function(i) list(at = p[i, ], ok = x$status[i] == "meets criteria",
                                                why = tools_title(x$status[i])))
    } else list()
    send("crossings", items = items)
  })
  output$site_table <- renderUI({
    s <- rv$sites
    if (is.null(s)) return(NULL)
    t <- s$table
    made <- s$design$type
    thin <- made == "sheet"
    w <- quantity_words(made, u())
    met <- sum(s$crossings$status %in% c("selected", "meets criteria"))
    part("Ranked sites",
      note(paste0(nrow(s$crossings), " crossings evaluated, ", met, " satisfy the criteria.")),
      tags$div(class = "scroll", tags$table(class = "list",
        tags$tr(tags$th("Site"), if (by_runoff()) head_unit("Storage", u()$vol_short),
                head_unit("Depth", u()$len_short), head_unit("Length", u()$len_short),
                head_unit("Area", u()$area_name),
                if (thin) head_unit("Wet face", w$square_unit) else head_unit(if (made == "wall") "Wall" else "Fill", u()$fill_short),
                if (!thin) tags$th(if (made == "wall") "Storage : wall" else "Storage : fill")),
        lapply(seq_len(nrow(t)), function(i) tags$tr(`data-send` = "open_site", `data-value` = i,
          class = if (identical(rv$site, i)) "on",
          tags$td(tags$button(type = "button", `data-send` = "open_site", `data-value` = i,
                              paste0(i, if (t$nondominated[i]) " *"))),
          if (by_runoff()) tags$td(show_number(t$storage_m3[i] * u()$vol)),
          tags$td(one_decimal(t$depth_m[i] * u()$len)), tags$td(show_number(t$length_m[i] * u()$len)),
          tags$td(show_number(t$area_m2[i] * u()$area)), tags$td(show_number(if (thin) t$face_m2[i] * w$square else t$fill_m3[i] * u()$fill)),
          if (!thin) tags$td(show_number(t$storage_ratio[i], 2)))))),
      checkboxInput("show_crossings", "Show all evaluated crossings on the map", isolate(isTRUE(input$show_crossings))),
      conditionalPanel("input.show_crossings", note("Blue rings satisfy the criteria. Grey points were rejected: ",
                                                    "hover to see the reason.")),
      note("Select a site to load its alignment. Asterisk: no other listed site is better on depth, length and ",
           "reservoir area together (Pareto-efficient)."))
  })

  # Range ---------------------------------------------------------------------------
  output$range_target <- target_note()
  observeEvent(input$run_range, {
    m <- model()
    t <- target()
    if (is.null(m)) return(tell(need_axis))
    if (is.null(t)) return(tell(need_volume))
    zero <- function(x) if (length(x) && is.finite(x)) max(0, x) else 0
    out <- withProgress(message = "Running simulations", value = 0, try_tell(
      damterra::dam_uncertainty(m, t$m3, terrain_sd_m = zero(input$terrain_sd) / u()$len,
        terrain_range = map_unit(max(1e-6, zero(input$terrain_range)) / u()$len),
        position_sd = map_unit(zero(input$position_sd) / u()$len),
        volume_cv = zero(input$volume_cv) / 100, runs = min(1000, max(10, zero(input$runs))),
        progress = function(x) setProgress(x))))
    if (!is.null(out)) rv$range <- list(result = out, label = t$label)
  })
  output$range_result <- renderUI({
    r <- rv$range
    if (is.null(r)) return(NULL)
    s <- r$result$summary
    a <- s[nrow(s), ]
    k <- u()$len
    alone <- s[-c(1, if (nrow(s) > 2) nrow(s)), ]
    width <- alone$depth_high_m - alone$depth_low_m
    top <- if (nrow(alone) > 1 && any(is.finite(width))) tolower(alone$source[which.max(width)])
    part("Required water depth",
      tags$dl(class = "facts",
        tags$dt("Requirement"), tags$dd(r$label),
        tags$dt("Base case depth"), tags$dd(paste(one_decimal(s$depth_mid_m[1] * k), u()$len_short)),
        tags$dt("90% range"), tags$dd(if (!is.finite(a$depth_low_m)) "Not met in any simulation" else
          paste(one_decimal(a$depth_low_m * k), "to", one_decimal(a$depth_high_m * k), u()$len_short)),
        if (!is.null(top)) list(tags$dt("Largest contribution"), tags$dd(tools_title(top)))),
      if (a$holds < 0.995) tags$div(class = "warn",
        paste0("The alignment could not store the volume in ", round(100 * (1 - a$holds)), "% of simulations. ",
               "These are excluded from the range. Extend the alignment to higher ground to include them.")),
      range_bars(s, k, u()$len_short))
  })

  # Comparing -----------------------------------------------------------------------
  # The result for any scenario: a model and one row of figures, or the reason for none.
  outcomes_kept <- keeper(60)
  outcome <- function(s, at = "own") {
    if (is.null(s$dam)) return("No alignment")
    if (!inside(s$dam, rv$terrain$dem)) return("Outside the elevation data")
    m <- solve_dam(s$dam, s$side, s$culverts)
    if (!inherits(m, "dam_model")) return(m)
    n <- needs_from(function() storm_for(area_of(m, s$dam, s$side, s$culverts)))
    a <- if (is.data.frame(n)) damterra::stage_for_volume(m, n$required_m3)
    if (at == "own") l <- level_for(m, a, s$pick, s$level) else {
      i <- as.integer(at)
      if (is.null(a) || i > nrow(a)) return("No requirement")
      if (a$status[i] != "ok") return(if (a$status[i] == "exceeds limit")
        paste("Short by", show_number(a$short_m3[i] * u()$vol), u()$vol_short) else "Spills to side basin")
      l <- a$level_m[i]
    }
    d <- as_design(s$design)
    row <- outcomes_kept(list(rv$terrain$stamp, s$dam, s$side, s$culverts, d, l), function() {
      h <- damterra::stage_storage(m, l, engine = "native")
      b <- tryCatch(damterra::embankment(m, l, d), error = function(e) NULL)
      if (is.null(b)) return("The reservoir is empty")
      data.frame(type = d$type, h[c("level_m", "depth_m", "volume_m3", "area_m2")],
                 b[c("crest_m", "freeboard_m", "height_m", "crest_length_m", "fill_m3", "footprint_m2", "foundation_m3",
                     "sheet_m2", "net_storage_m3", "storage_ratio", "closed")],
                 limit_m = m$limit_m, capacity_m3 = m$capacity_m3, dam_length_m = m$length_m,
                 vertices = nrow(s$dam))
    })
    if (is.character(row)) return(row)
    list(model = m, design = d, row = row, culverts = s$culverts)
  }
  outcomes <- reactive(lapply(rv$scn, outcome))
  observe({
    n <- needs()
    keep <- isolate(input$compare_at)
    rows <- if (is.data.frame(n)) stats::setNames(as.character(seq_len(nrow(n))), paste("Requirement:", n$label))
    updateSelectInput(session, "compare_at", choices = c("Water level of each scenario" = "own", rows),
                      selected = if (length(keep) && keep %in% rows) keep else "own")
  })
  output$scenario_list <- renderUI({
    all <- rv$scn
    done <- outcomes()
    on <- rv$active
    scenario_button <- function(what, id, text, name) tags$button(type = "button", `data-send` = what, `data-value` = id, text,
                                                      `aria-label` = paste(text, name))
    tags$ul(class = "scenarios", lapply(names(all), function(id) {
      s <- all[[id]]
      x <- done[[id]]
      about <- if (is.character(x)) x else paste0(type_names[[x$row$type]], ", ", show_number(x$row$volume_m3 * u()$vol), " ",
        u()$vol_short, " at ", one_decimal(x$row$depth_m * u()$len), " ", u()$len_short, " depth")
      tags$li(class = if (id == on) "on",
        tags$i(class = "swatch", style = paste0("background:", s$colour)),
        tags$input(type = "text", class = "name", value = s$name, maxlength = 60, `data-rename` = id,
                   `aria-label` = paste("Name of", s$name)),
        tags$label(class = "see", title = "Show on the map with all scenarios",
          tags$input(type = "checkbox", `data-see` = id, checked = if (s$visible) NA,
                     `aria-label` = paste("Show", s$name, "on the map"))),
        tags$p(about),
        tags$div(class = "acts", if (id == on) tags$b("Active") else scenario_button("open_scenario", id, "Open", s$name),
                 scenario_button("copy_this", id, "Copy", s$name), scenario_button("drop_scenario", id, "Delete", s$name)))
    }))
  })
  output$saved_table <- renderUI({
    all <- rv$scn
    at <- if (length(input$compare_at)) input$compare_at else "own"
    done <- if (at == "own") outcomes() else lapply(all, outcome, at = at)
    if (all(vapply(done, is.character, NA)) && length(done) == 1) return(note("Define a dam alignment to see its figures."))
    # One column per scenario reads better than one row once there are many measures.
    measure <- function(name, unit, f) tags$tr(tags$td(name, tags$small(unit)), lapply(done, function(x)
      tags$td(if (is.character(x)) "\u2013" else f(x$row, x$design))))
    len <- function(k) function(r, d) one_decimal(r[[k]] * u()$len)
    big <- function(k, by) function(r, d) show_number(r[[k]] * by)
    why <- Filter(is.character, done)
    tagList(tags$div(class = "scroll", tags$table(class = "list across",
      tags$tr(tags$th(), lapply(names(all), function(id) tags$th(
        tags$i(class = "swatch", style = paste0("background:", all[[id]]$colour)),
        tags$button(type = "button", `data-send` = "open_scenario", `data-value` = id, all[[id]]$name)))),
      measure("Dam type", "", function(r, d) type_names[[r$type]]),
      measure("Water surface", u()$len_short, len("level_m")),
      measure("Depth at dam", u()$len_short, len("depth_m")),
      measure("Storage", u()$vol_short, big("volume_m3", u()$vol)),
      measure("Net storage", u()$vol_short, big("net_storage_m3", u()$vol)),
      measure("Reservoir area", u()$area_name, big("area_m2", u()$area)),
      measure("Crest elevation", u()$len_short, len("crest_m")),
      measure("Dam height", u()$len_short, len("height_m")),
      measure("Crest length", u()$len_short, big("crest_length_m", u()$len)),
      measure("Fill, wall or sheet", "", function(r, d) {
        w <- quantity_words(r$type, u())
        paste(show_number(w$of(r)), w$unit)
      }),
      measure("Net storage : fill", "", function(r, d) if (r$type == "sheet") "\u2013" else show_number(r$storage_ratio)),
      measure("Maximum storage", u()$vol_short, big("capacity_m3", u()$vol)))),
      if (length(why)) note(paste0(vapply(names(why), function(id) paste0(all[[id]]$name, ": ", tolower(substr(why[[id]], 1, 1)),
        sub("\\.$", "", substring(why[[id]], 2)), "."), ""), collapse = " ")))
  })
  # Other scenarios on the map.
  others <- reactiveVal(list())
  observe({
    all <- rv$scn
    others(if (isTRUE(input$show_all)) Filter(function(s) s$visible && !is.null(s$dam), all[setdiff(names(all), rv$active)]) else list())
  })
  observe({
    req(input$map_ready)
    all <- others()
    dem <- rv$terrain$dem
    items <- lapply(names(all), function(id) {
      s <- all[[id]]
      if (!inside(s$dam, dem)) return(NULL)
      x <- if (isTRUE(input$show_pools)) outcome(s)
      p <- to_map(s$dam, dem)
      list(id = id, name = s$name, colour = s$colour, points = lapply(seq_len(nrow(p)), function(i) p[i, ]),
           pool = if (is.list(x)) geojson(damterra::pool_outline(x$model, x$row$level_m)))
    })
    send("scenarios", items = Filter(Negate(is.null), items),
         active = if (isTRUE(input$show_all)) list(name = rv$scn[[rv$active]]$name))
  })

  # Scenario file ---------------------------------------------------------------------
  output$get_scenarios <- downloadHandler("dam-scenarios.json", function(file) {
    writeLines(enc2utf8(scenario_json(store(), rv$active, rv$terrain, needs())), file, useBytes = TRUE)
    send("saved")
  }, "application/json")
  open_file <- function(path) {
    x <- try_tell(read_scenarios(path, rv$terrain$dem, input$units), "The scenarios could not be opened.")
    if (is.null(x)) return()
    now <- store()
    # An untouched first scenario gives way. Everything else stays.
    fresh <- length(now) == 1 && !length(history$past)
    if (fresh) now <- list()
    where <- vapply(x$scenarios, function(s) inside(s$dam, rv$terrain$dem), NA)
    for (i in seq_along(x$scenarios)) {
      s <- x$scenarios[[i]]
      s$name <- free_name(s$name, vapply(now, `[[`, "", "name"))
      if (s$colour %in% vapply(now, `[[`, "", "colour")) s$colour <- next_colour(vapply(now, `[[`, "", "colour"))
      id <- new_id()
      now[[id]] <- s
      if (i == x$active) on <- id
    }
    rv$scn <- now
    activate(on)
    if (!is.null(x$needs)) {
      v <- damterra::convert_units(x$needs$volume_m3, "m3", input$volume_unit)
      text <- paste0(x$needs$label, ", ", tidy(v), collapse = "\n")
      entered$volumes <- list(text = text, x = x$needs$volume_m3)
      updateTextAreaInput(session, "volumes", value = text)
      updateRadioButtons(session, "basis", selected = "volume")
    }
    tell(length(where), if (length(where) == 1) " scenario" else " scenarios", " opened.",
         if (any(!where)) paste0(" ", sum(!where), " outside the current elevation data (file prepared with ", x$terrain, ")."))
  }
  observeEvent(input$scenario_file, open_file(input$scenario_file$datapath[1]))
  if (!is.null(scenario_file)) observeEvent(input$map_ready, open_file(scenario_file), once = TRUE)
  observe(send("unsaved", on = rv$undo > 0))

  # Export --------------------------------------------------------------------------
  both_units <- function(d) {
    us <- damterra::us_units(d, if (identical(input$volume_unit, "MG")) "MG" else "acre-ft")
    d <- cbind(d, us[setdiff(names(us), names(d))])
    num <- vapply(d, is.double, NA)
    d[num] <- lapply(d[num], signif, 8)
    d
  }
  csv <- function(name, make) downloadHandler(name, function(file)
    utils::write.csv(make(), file, row.names = FALSE, na = ""))
  need_model <- function() {
    m <- model()
    if (is.null(m)) stop(need_axis)
    m
  }
  output$get_needs <- csv("storage-requirements.csv", function() {
    need_model()
    n <- needs()
    if (is.character(n)) stop(n)
    a <- answers()
    both_units(data.frame(name = n$label, a[setdiff(names(a), c("volume", "unit"))],
                          required_m3 = n$required_m3))
  })
  output$get_curve <- csv("elevation-area-storage.csv", function()
    both_units(as.data.frame(damterra::compare_depths(need_model(), n = 40, design = design()))))
  compared <- reactive({
    done <- Filter(is.list, outcomes())
    if (length(done) < 1) return(NULL)
    out <- damterra::compare_dams(stats::setNames(lapply(done, `[[`, "model"), vapply(rv$scn[names(done)], `[[`, "", "name")),
                                  level_m = vapply(done, function(x) x$row$level_m, 0), design = lapply(done, `[[`, "design"))
    attr(out, "colours") <- vapply(rv$scn[names(done)], `[[`, "", "colour")
    out
  })
  output$get_saved <- csv("scenarios.csv", function() {
    d <- compared()
    if (is.null(d)) stop("No scenario has a dam alignment.")
    both_units(as.data.frame(d))
  })
  output$get_depth <- downloadHandler("water-depth-m.tif", function(file)
    terra::writeRaster(damterra::pool_depth(need_model(), level()), file, filetype = "GTiff",
                       overwrite = TRUE, gdal = "COMPRESS=DEFLATE"))
  output$get_gpkg <- downloadHandler("damterra.gpkg", function(file) {
    m <- need_model()
    s <- held()
    crs <- terra::crs(rv$terrain$dem)
    f <- tempfile(fileext = ".gpkg")
    put <- function(v, layer, first = FALSE) terra::writeVector(v, f, layer = layer,
      filetype = "GPKG", overwrite = first, insert = !first)
    put(terra::vect(rv$dam, type = "lines", atts = cbind(s, if (!is.null(bank())) bank()[c(
      "crest_m", "height_m", "crest_length_m", "fill_m3", "sheet_m2", "storage_ratio")], type = design()$type), crs = crs),
      "dam_axis", TRUE)
    f1 <- if (!is.null(bank())) tryCatch(damterra::dam_footprint(m, level(), design()), error = function(e) NULL)
    if (!is.null(f1)) put(f1, "dam_footprint")
    if (s$area_m2 > 0) put(damterra::pool_outline(m, level()), "reservoir")
    if (want_catchment() && !is.character(catchment())) put(catchment()$outline, "drainage_area")
    if (!is.null(rv$sites)) put(rv$sites$dams, "ranked_sites")
    d <- compared()
    if (!is.null(d) && nrow(d) > 1) {
      all <- attr(d, "models")
      flat <- as.data.frame(d)
      put(do.call(rbind, lapply(seq_along(all), function(i) terra::vect(all[[i]]$dam, type = "lines", atts = flat[i, ], crs = crs))),
          "scenario_axes")
      pools <- lapply(seq_along(all), function(i) {
        v <- damterra::pool_outline(all[[i]], d$level_m[i])
        if (!length(v)) return(NULL)
        terra::values(v) <- flat[i, c("name", "level_m", "storage_m3", "area_m2")]
        v
      })
      put(do.call(rbind, Filter(Negate(is.null), pools)), "scenario_reservoirs")
    }
    file.copy(f, file, overwrite = TRUE)
  })
  output$get_map <- downloadHandler("site-plan.png", function(file) {
    m <- need_model()
    grDevices::png(file, 2200, 1500, res = 220)
    on.exit(grDevices::dev.off())
    plot(m, level(), design = design(), units = if (u()$us) "us" else "metric")
  })
  report <- function() downloadHandler("site-report.html", function(file) {
    m <- need_model()
    n <- needs()
    if (is.character(n)) n <- NULL
    text <- function(id) if (length(input[[id]]) && nzchar(trimws(input[[id]]))) trimws(input[[id]])
    title <- text("report_title")
    source <- text("report_terrain")
    out <- tempfile(fileext = ".html")
    withProgress(message = "Preparing report", value = 0.5, damterra::dam_report(
      m, out, level_m = level(), volume = n$required_m3, labels = n$label, design = design(),
      catchment = if (want_catchment() && !is.character(catchment())) catchment(),
      land = affected(), sites = rv$sites, uncertainty = rv$range$result,
      scenarios = if (length(Filter(is.list, outcomes())) > 1) compared(),
      title = if (is.null(title)) "Proposed dam and reservoir" else title,
      project = text("report_project"), author = text("report_author"),
      terrain = if (is.null(source)) rv$terrain$name else source,
      units = if (u()$us) "us" else "metric", volume_unit = u()$vol_unit))
    file.copy(out, file, overwrite = TRUE)
  }, "text/html")
  output$get_report <- report()
  output$get_report_top <- report()
  output$get_script <- downloadHandler("dam-analysis.R", function(file) {
    m <- need_model()
    n <- needs()
    use_storm <- identical(input$basis, "storm") && !is.character(n)
    writeLines(studio_script(rv$terrain, rv$dam, m$upstream, rv$culverts,
                             if (!is.character(n)) n, if (use_storm) storm()$spec, level(), design(),
                             scenarios = Filter(is.list, outcomes()), names = names_now()),
               file, useBytes = TRUE)
  })
}

# Bars from low to high for each source, on a shared scale. The dashed line is the base case.
range_bars <- function(s, k, unit) {
  x <- s[-1, ]
  mid <- s$depth_mid_m[1]
  span <- range(x$depth_low_m, x$depth_high_m, mid, na.rm = TRUE)
  span <- span + c(-0.06, 0.06) * max(diff(span), 1e-3 * abs(mid))
  at <- function(v) paste0(round(100 * (v - span[1]) / diff(span), 1), "%")
  tagList(
    note(paste0("90% range of water depth at the dam, by source (", unit, "). Dashed line: base case.")),
    tags$div(class = "bars",
      lapply(seq_len(nrow(x)), function(i) list(tags$span(x$source[i]),
        tags$div(class = paste("track", if (x$source[i] == "Combined") "all"),
                 title = paste(one_decimal(x$depth_low_m[i] * k), "to", one_decimal(x$depth_high_m[i] * k), unit),
                 if (is.finite(x$depth_low_m[i])) tags$i(style = paste0(
                   "left:", at(x$depth_low_m[i]), ";width:",
                   round(100 * (x$depth_high_m[i] - x$depth_low_m[i]) / diff(span), 1), "%")),
                 if (is.finite(mid)) tags$u(style = paste0("left:", at(mid)))))),
      tags$span(), tags$div(class = "ends", tags$span(one_decimal(span[1] * k)), tags$span(one_decimal(span[2] * k)))))
}

# Column head with its unit on a second line.
head_unit <- function(name, unit) tags$th(name, tags$small(unit))

# What a dam of each type is made of, and how its quantity is shown.
quantity_words <- function(type, u) {
  sheet <- type == "sheet"
  square <- if (u$us) 1 / 0.3048^2 else 1
  square_unit <- if (u$us) "ft\u00b2" else "m\u00b2"
  list(sheet = sheet, square = square, square_unit = square_unit,
       fill = c(embankment = "Embankment fill", wall = "Wall volume", sheet = "Sheet area")[[type]],
       of = function(b) if (sheet) b$sheet_m2 * square else b$fill_m3 * u$fill,
       unit = if (sheet) square_unit else u$fill_short)
}

# Vertices typed as text: easting and northing on each line.
parse_axis <- function(text, dem) {
  rows <- trimws(strsplit(if (is.null(text)) "" else text, "\n", fixed = TRUE)[[1]])
  rows <- rows[nzchar(rows)]
  if (length(rows) < 2) stop("Enter at least two vertices, one per line.", call. = FALSE)
  if (length(rows) > 200) stop("Enter no more than 200 vertices.", call. = FALSE)
  xy <- lapply(strsplit(rows, "[,;[:space:]]+"), function(x) suppressWarnings(as.numeric(x)))
  bad <- which(!vapply(xy, function(x) length(x) == 2L && all(is.finite(x)), NA))
  if (length(bad)) stop("Line ", bad[1], " needs an easting and a northing, for example \"500430.0, 4000475.0\".", call. = FALSE)
  xy <- do.call(rbind, xy)
  if (any(rowSums(abs(diff(xy))) == 0)) stop("Two vertices in a row are the same.", call. = FALSE)
  if (anyNA(terra::extract(dem, xy)[, 1])) stop("A vertex lies outside the elevation data. Coordinates must be in the system of the elevation model.", call. = FALSE)
  unname(xy)
}
