start_app <- function(session, ...) {
  session$setInputs(units = "us", volume_unit = "MG", basis = "volume",
                    volumes = "Small, 30\nMedium, 65\nLarge, 110", rain = "10 year, 3.4\n100 year, 5.2",
                    coefficient = 0.5, credit = 0, area_from = "dam", area = NA,
                    show_catchment = FALSE, contours = TRUE, freeboard = 3, crest_width = 10,
                    slope_up = 3, slope_down = 2.5, pick_need = 1, ...)
  # Let the delayed copy of the water level catch up.
  session$elapse(300)
}

test_that("the example dam gives the same answers as the package", {
  testServer(studio_server(example_terrain(), "us"), {
    start_app(session)
    v <- damterra::example_valley()
    m <- damterra::dam_model(v$dem, v$dam, v$upstream)
    expect_equal(model()$capacity_m3, m$capacity_m3)
    want <- damterra::stage_for_volume(m, c(30, 65, 110), "MG")
    expect_equal(answers()$level_m, want$level_m)
    expect_equal(level(), want$level_m[1])
    session$setInputs(pick_need = 2)
    expect_equal(level(), want$level_m[2])
    session$elapse(300)
    expect_match(output$strip$html, "41.2")
    e <- damterra::embankment(m, want$level_m[2], damterra::dam_design(3 * 0.3048, 10 * 0.3048, 3, 2.5))
    expect_equal(bank()$fill_m3, e$fill_m3)
    expect_match(output$strip_fill$html, show_number(e$fill_m3 / 0.9144^3), fixed = TRUE)
    expect_null(output$status)
    session$setInputs(dragged_level = 108)
    expect_equal(level(), 108)
    # The other tabs keep working with the volume picked last.
    expect_equal(target()$label, "Medium")
    session$setInputs(volumes = "Huge, 900", pick_need = 1)
    expect_match(output$status$html, "cannot store the Huge requirement")
  })
})

test_that("storms use the drainage area of the dam", {
  testServer(studio_server(example_terrain(), "us"), {
    start_app(session)
    session$setInputs(basis = "storm")
    n <- needs()
    a <- catchment()
    expect_equal(n$required_m3[1], a$area_m2 * 3.4 * 0.0254 * 0.5)
    session$setInputs(area_from = "typed", area = 100, credit = 1)
    expect_equal(needs()$required_m3[1],
                 damterra::storm_runoff(100, 3.4, 0.5, 1, volume_unit = "MG")$required * 3785.411784)
    session$setInputs(coefficient = 2)
    expect_match(needs(), "runoff coefficient")
  })
})

test_that("a drawn dam replaces the old one and can be flipped", {
  t <- example_terrain()
  testServer(studio_server(t), {
    start_app(session)
    bent <- rbind(t$dam[1, ], c(500470, 4000640), t$dam[2, ])
    ll <- to_map(bent, t$dem)
    session$setInputs(drawn_dam = list(points = lapply(1:3, function(i) as.list(ll[i, ])), id = 1))
    expect_equal(rv$dam, bent, tolerance = 1e-9)
    expect_s3_class(fit(), "dam_model")
    keep <- rv$side
    session$setInputs(swap_side = 1)
    expect_equal(rv$side, -keep)
    expect_type(fit(), "character")
    expect_match(fit(), "Reverse the upstream side")
  })
})

test_that("sites, ranges, saving and exports work together", {
  testServer(studio_server(example_terrain(), "us"), {
    start_app(session)
    session$setInputs(pick_need = 1, max_length = 1200, max_depth = 100, site_n = 3,
                      rank_by = "all", min_catchment = 60, only_view = FALSE, apart = FALSE, find = 1)
    expect_equal(nrow(rv$sites$table), 3)
    session$setInputs(open_site = 1)
    session$elapse(300)
    expect_equal(answers()$depth_m[1], rv$sites$table$depth_m[1], tolerance = 0.02)
    session$setInputs(terrain_sd = 0.5, terrain_range = 300, position_sd = 10, volume_cv = 10,
                      runs = 10, run_range = 1)
    expect_equal(nrow(rv$range$result$summary), 5)
    session$setInputs(copy_scenario = 1)
    session$setInputs(dam_type = "sheet")
    session$elapse(300)
    expect_equal(outcomes()[[rv$active]]$row$sheet_m2, bank()$sheet_m2)
    expect_match(output$saved_table$html, "Sheet pile")
    # The report carries everything that has been run.
    session$setInputs(report_title = "Test <site>", report_author = "", report_project = "P-1")
    x <- paste(readLines(output$get_report, encoding = "UTF-8", warn = FALSE), collapse = "")
    for (h in c("Test &lt;site&gt;", "Alternative sites", "P-1", "Medium", "Scenario 1 copy", "Sheet area"))
      expect_match(x, h, fixed = TRUE)
    # The exported script repeats the numbers on the screen.
    f <- output$get_script
    env <- new.env()
    code <- readLines(f)
    pdf(NULL)
    on.exit(dev.off())
    utils::capture.output(eval(parse(text = code), env))
    expect_equal(env$result$level_m, answers()$level_m)
    expect_equal(env$compared$sheet_m2, utils::read.csv(output$get_saved)$sheet_m2, tolerance = 1e-6)
    expect_equal(env$compared$name, c("Scenario 1", "Scenario 1 copy"))
    expect_equal(nrow(utils::read.csv(output$get_needs)), 3)
    expect_setequal(terra::vector_layers(output$get_gpkg), c("dam_axis", "dam_footprint", "reservoir", "ranked_sites",
                                                             "scenario_axes", "scenario_reservoirs"))
    expect_equal(sum(terra::values(terra::rast(output$get_depth)), na.rm = TRUE) * 25,
                 held()$volume_m3, tolerance = 1e-5)
  })
})

test_that("new terrain clears everything that belonged to the old one", {
  testServer(studio_server(example_terrain(), "us"), {
    start_app(session)
    f <- tempfile(fileext = ".tif")
    terra::writeRaster(damterra::example_valley()$dem, f)
    session$setInputs(z_unit = "m", dem_file = data.frame(name = "site.tif", size = 1, type = "",
                                                          datapath = f))
    expect_null(rv$dam)
    expect_null(model())
    expect_match(output$status$html, "No dam alignment defined")
    session$setInputs(dem_file = data.frame(name = "bad.tif", size = 1, type = "",
                                            datapath = tempfile()))
    expect_equal(rv$terrain$name, "site")
  })
})

test_that("the application object is built", {
  expect_s3_class(launch_studio(launch.browser = FALSE), "shiny.appobj")
  expect_error(launch_studio("no-such-file.tif"))
})

test_that("a new dam is solved once", {
  t <- example_terrain()
  calls <- 0
  real <- damterra::dam_model
  local_mocked_bindings(dam_model = function(...) {
    calls <<- calls + 1
    real(...)
  }, .package = "damterra")
  testServer(studio_server(t), {
    start_app(session)
    invisible(fit())
    calls <<- 0
    ll <- to_map(t$dam + 5, t$dem)
    session$setInputs(drawn_dam = list(points = lapply(1:2, function(i) as.list(ll[i, ])), id = 1))
    invisible(fit())
    expect_false(is.null(rv$side))
    expect_equal(calls, 1)
  })
})

test_that("a land layer reports and limits what is flooded", {
  testServer(studio_server(example_terrain(), "us"), {
    start_app(session)
    v <- terra::vect(c("POLYGON ((500000 4000700, 501800 4000700, 501800 4001080, 500000 4001080, 500000 4000700))",
                       "POLYGON ((500000 4000200, 501800 4000200, 501800 4000700, 500000 4000700, 500000 4000200))"),
                     crs = "EPSG:32611")
    v$use <- c("forest", "farm")
    rv$layers <- list(land.gpkg = v)
    session$setInputs(land_layer = "land.gpkg", land_field = "use")
    session$elapse(300)
    expect_setequal(affected()$class, c("forest", "farm"))
    expect_equal(sum(affected()$area_m2), held()$area_m2)
    expect_match(output$land_table$html, "forest")
    session$setInputs(max_length = 1200, max_depth = 100, site_n = 5, rank_by = "storage_ratio",
                      min_catchment = 60, only_view = FALSE, apart = TRUE, restricted = "farm",
                      restricted_area = 1, find = 1)
    expect_true("restricted land flooded" %in% rv$sites$crossings$status)
  })
})

test_that("switching units repeatedly does not change entered volumes", {
  testServer(studio_server(example_terrain(), "us"), {
    start_app(session)
    text <- NULL
    session$sendInputMessage <- function(inputId, message) if (inputId == "volumes") text <<- message$value
    session$setInputs(volume_unit = "acre-ft", volumes = "High, 340")
    for (step in list(c("metric", "m3"), c("metric", "ML"), c("us", "MG"), c("us", "acre-ft"))) {
      session$setInputs(units = step[1])
      session$setInputs(volumes = text, volume_unit = step[2])
      session$setInputs(volumes = text)
    }
    expect_equal(text, "High, 340")
  })
})

# Moves and types as the page sends them.
send_axis <- function(session, id, xy, dem) {
  ll <- to_map(xy, dem)
  do.call(session$setInputs, stats::setNames(list(list(
    points = lapply(seq_len(nrow(ll)), function(i) as.list(ll[i, ])), id = stats::runif(1))), id))
}

test_that("vertices can be moved, added, deleted and typed", {
  t <- example_terrain()
  testServer(studio_server(t, "us"), {
    start_app(session)
    bent <- rbind(t$dam[1, ], c(500400, 4000640), t$dam[2, ])
    send_axis(session, "moved_dam", bent, t$dem)
    # Vertices that stayed keep their exact coordinates.
    expect_identical(rv$dam[c(1, 3), ], t$dam)
    expect_equal(rv$dam[2, ], bent[2, ], tolerance = 1e-9)
    session$setInputs(insert_vertex = 1)
    expect_equal(rv$dam[2, ], (rv$dam[1, ] + rv$dam[3, ]) / 2)
    session$setInputs(typed_vertex = list(i = 2, axis = "x", value = "500,410.5"))
    expect_equal(rv$dam[2, 1], 500410.5)
    session$setInputs(typed_vertex = list(i = 2, axis = "x", value = "12"))
    session$setInputs(typed_vertex = list(i = 2, axis = "x", value = "east"))
    expect_equal(rv$dam[2, 1], 500410.5)
    session$setInputs(drop_vertex = 3)
    expect_equal(nrow(rv$dam), 3)
    session$setInputs(drop_vertex = 2)
    session$setInputs(drop_vertex = 1)
    expect_equal(rv$dam, t$dam)
    expect_match(output$vertices$html, "500430.0", fixed = TRUE)
    session$setInputs(axis_text = "500430, 4000475\n500395 4000600\n500450; 4000805", apply_axis = 1)
    expect_equal(rv$dam[2, ], c(500395, 4000600))
    session$setInputs(axis_text = "500430, 4000475\n0, 0", apply_axis = 2)
    expect_equal(nrow(rv$dam), 3)
    session$setInputs(clear_dam = 1)
    expect_null(rv$dam)
    expect_null(model())
    # Back through the steps, and forward again.
    session$setInputs(undo = 1)
    expect_equal(nrow(rv$dam), 3)
    session$setInputs(undo = 2)
    expect_equal(rv$dam, t$dam)
    session$setInputs(redo = 1)
    expect_equal(rv$dam[2, ], c(500395, 4000600))
    expect_equal(rv$redo, 1)
  })
})

test_that("a hand-set water level survives a change to the axis", {
  t <- example_terrain()
  testServer(studio_server(t, "us"), {
    start_app(session)
    session$setInputs(dragged_level = 108)
    send_axis(session, "moved_dam", t$dam + c(0, 5), t$dem)
    expect_equal(level(), 108)
  })
})

test_that("type and dimensions change the dam, and units do not", {
  testServer(studio_server(example_terrain(), "us"), {
    start_app(session)
    m <- model()
    session$setInputs(dam_type = "wall")
    session$elapse(300)
    d <- design()
    expect_equal(d$type, "wall")
    expect_equal(d$crest_width_m, 5 * 0.3048)
    expect_match(output$strip_fill$html, "Wall volume")
    session$setInputs(dam_type = "sheet")
    expect_equal(design()$crest_width_m, 0.375 * 0.0254)
    expect_match(output$crest_width_label, "Thickness (in)", fixed = TRUE)
    session$setInputs(crest_width = 0.5, embedment = 20)
    expect_equal(design()$crest_width_m, 0.0127)
    session$elapse(300)
    expect_equal(bank()$sheet_m2, damterra::embankment(m, level(), damterra::dam_design(
      3 * 0.3048, 0.0127, type = "sheet", embedment_m = 20 * 0.3048))$sheet_m2)
    # Each type keeps its own dimensions.
    session$setInputs(dam_type = "embankment")
    expect_equal(design()$crest_width_m, 3.048)
    session$setInputs(dam_type = "sheet", crest_width = 0.5)
    expect_equal(design()$embedment_m, 20 * 0.3048)
    before <- design()
    session$setInputs(units = "metric")
    session$setInputs(crest_width = as_shown("crest_width"), embedment = as_shown("embedment"),
                      freeboard = as_shown("freeboard"))
    expect_identical(design(), before)
    expect_equal(as_shown("crest_width"), 12.7)
    # Blank or negative entries change nothing.
    session$setInputs(freeboard = NA)
    session$setInputs(freeboard = -2)
    expect_identical(design(), before)
  })
})

test_that("a fixed crest stays and warns when the water is higher", {
  testServer(studio_server(example_terrain(), "us"), {
    start_app(session)
    top <- level() + 3 * 0.3048
    session$setInputs(crest_rule = "fixed")
    expect_equal(design()$crest_m, top)
    session$setInputs(crest_level = 355)
    session$elapse(300)
    expect_equal(bank()$crest_m, 355 * 0.3048)
    expect_match(output$status$html, "above the fixed crest")
    session$setInputs(new_scenario = 1)
    expect_null(design()$crest_m)
  })
})

test_that("a copied scenario can be changed without touching the original", {
  t <- example_terrain()
  testServer(studio_server(t, "us"), {
    start_app(session)
    session$setInputs(copy_scenario = 1)
    expect_length(rv$scn, 2)
    first <- names(rv$scn)[1]
    copy <- rv$active
    expect_equal(unname(names_now()), c("Scenario 1", "Scenario 1 copy"))
    expect_false(rv$scn[[1]]$colour == rv$scn[[2]]$colour)
    session$setInputs(dam_type = "wall", pick_need = 2)
    send_axis(session, "moved_dam", rbind(t$dam[1, ], c(500400, 4000640), t$dam[2, ]), t$dem)
    session$setInputs(rename_scenario = list(id = copy, name = " Bent wall "))
    session$setInputs(rename_scenario = list(id = first, name = "Bent wall"))
    expect_equal(unname(names_now()), c("Bent wall (2)", "Bent wall"))
    session$setInputs(open_scenario = first)
    expect_equal(rv$dam, t$dam)
    expect_equal(design()$type, "embankment")
    expect_equal(rv$pick, 1L)
    session$setInputs(scenario = copy)
    expect_equal(nrow(rv$dam), 3)
    expect_equal(design()$type, "wall")
    # All on the map, then one left out.
    session$setInputs(show_all = TRUE, show_pools = TRUE)
    expect_named(others(), first)
    session$setInputs(see_scenario = list(id = first, on = FALSE))
    expect_length(others(), 0)
    # Same volume for both.
    session$setInputs(compare_at = "3")
    expect_equal(outcome(rv$scn[[1]], "3")$row$volume_m3, outcome(rv$scn[[2]], "3")$row$volume_m3)
    session$setInputs(drop_scenario = copy)
    expect_equal(rv$active, first)
    session$setInputs(undo = 1)
    expect_equal(rv$active, copy)
    expect_length(rv$scn, 2)
    session$setInputs(drop_scenario = first)
    session$setInputs(drop_scenario = copy)
    expect_length(rv$scn, 1)
    expect_null(rv$dam)
  })
})

test_that("scenarios survive a trip to a file and another coordinate system", {
  t <- example_terrain()
  testServer(studio_server(t, "us"), {
    start_app(session)
    session$setInputs(copy_scenario = 1)
    session$setInputs(dam_type = "sheet", crest_width = 0.5, crest_rule = "fixed", crest_level = 372, dragged_level = 109)
    rv$culverts <- rbind(c(500900, 4000600, 500930, 4000610))
    session$elapse(300)
    all <- store()
    f <- output$get_scenarios
    x <- read_scenarios(f, t$dem)
    for (i in 1:2) for (k in c("name", "colour", "visible", "dam", "side", "culverts", "design", "level"))
      expect_equal(x$scenarios[[i]][[k]], all[[i]][[k]], info = k)
    expect_null(x$scenarios[[2]]$pick)
    expect_equal(x$active, 2)
    expect_equal(x$needs$volume_m3, needs()$required_m3)
    other <- terra::project(t$dem, "EPSG:32612")
    y <- read_scenarios(f, other)
    expect_equal(unname(terra::project(y$scenarios[[1]]$dam, from = "EPSG:32612", to = "EPSG:32611")), t$dam, tolerance = 1e-8)
    g <- tempfile(fileext = ".json")
    writeLines("{\"a\": 1}", g)
    expect_error(read_scenarios(g, t$dem), "not a valid scenario file")
    writeLines("nonsense", g)
    expect_error(read_scenarios(g, t$dem), "JSON")
    writeLines(sub("500430", "\"x\"", paste(readLines(f), collapse = "\n"), fixed = TRUE), g)
    expect_error(read_scenarios(g, t$dem), "coordinate")
    kept <<- file.path(tempdir(), "kept.json")
    file.copy(f, kept, overwrite = TRUE)
  })
  # Opening it in a new session replaces the untouched first scenario.
  testServer(studio_server(t, "us", kept), {
    start_app(session)
    session$setInputs(map_ready = 1)
    expect_equal(unname(names_now()), c("Scenario 1", "Scenario 1 copy"))
    expect_equal(design()$type, "sheet")
    expect_equal(level(), 109)
    session$setInputs(copy_scenario = 1)
    session$setInputs(scenario_file = data.frame(name = "kept.json", size = 1, type = "", datapath = kept))
    expect_length(rv$scn, 5)
    expect_false(any(duplicated(names_now())))
  })
})

test_that("scenarios are kept when terrain is clipped or replaced by data for the same place", {
  f <- tempfile(fileext = ".tif")
  dem <- damterra::example_valley()$dem
  terra::writeRaster(dem, f)
  g <- tempfile(fileext = ".tif")
  terra::writeRaster(terra::project(dem, "EPSG:32612"), g)
  testServer(studio_server(open_terrain(f, "m"), "us"), {
    start_app(session)
    dam <- damterra::example_valley()$dam
    send_axis(session, "drawn_dam", dam, dem)
    session$setInputs(copy_scenario = 1)
    v <- map_bounds(terra::crop(dem, terra::ext(500200, 501400, 4000300, 4001000)))
    session$setInputs(view = v, crop_view = 1)
    expect_length(rv$scn, 2)
    expect_equal(rv$dam, dam, tolerance = 1e-9)
    expect_lt(terra::ncell(rv$terrain$dem), terra::ncell(dem))
    session$setInputs(z_unit = "m", dem_file = data.frame(name = "same.tif", size = 1, type = "", datapath = g))
    expect_length(rv$scn, 2)
    expect_s3_class(fit(), "dam_model")
    # Terrain elsewhere: the scenarios stay in the list, and a new empty one is active.
    far <- terra::shift(dem, 1e5, 0)
    h <- tempfile(fileext = ".tif")
    terra::writeRaster(far, h)
    session$setInputs(dem_file = data.frame(name = "far.tif", size = 1, type = "", datapath = h))
    expect_length(rv$scn, 3)
    expect_null(rv$dam)
    expect_equal(outcomes()[[1]], "Outside the elevation data")
  })
})
