# damterrastudio

Interactive screening of dam and reservoir sites, in a web browser and on your own computer.

Draw a dam axis on an elevation model, choose its type and dimensions, and adjust the water level. The map,
sections, storage curve and quantities update together. Copy a dam as a new scenario, adjust it, and compare
scenarios on the map and side by side. All calculations are made by the `damterra` package, so any analysis
can be reproduced as a script.

```r
library(damterrastudio)
launch_studio()                                  # synthetic example valley
launch_studio("terrain.tif", z_unit = "ft")      # project terrain
launch_studio(units = "metric")
launch_studio("terrain.tif", scenarios = "dam-scenarios.json")   # continue saved work
studio_guide()                                   # user guide as a page to read or print
```

## Panels

| Panel | Purpose |
|---|---|
| Terrain | Load elevation models and reference layers, assign land classes, set map display |
| Dam | Edit the axis and its vertices, set the dam type and dimensions, delineate drainage area, define culverts |
| Storage | Enter required volumes or design storms and solve for the water level |
| Screening | Evaluate alignments along the stream network and rank those that meet the constraints |
| Uncertainty | Monte Carlo analysis of the required water depth |
| Scenarios | Copy, rename and delete scenarios, show them on the map, compare them, save them to a file |
| Outputs | Site report, GIS layers, depth grid, tables, site plan and R script |

Select **User guide** in the application for full instructions, or **Guide** on any panel for the section on
that panel. The guide works offline and can be searched.

## Editing a dam

| To | On the map | In the vertex table |
|---|---|---|
| Move a vertex | Drag it | Type new coordinates |
| Add a vertex | Drag or select a midpoint, or use **Add vertex** | Select **+** |
| Delete a vertex | Select it and press Delete, right-click it, or use **Delete vertex** | Select **×** |
| Undo or redo | Ctrl+Z, Ctrl+Shift+Z | |

Dam types are embankment (crest width, two slopes, stripping), wall (thickness, two faces, foundation) and
sheet pile (thickness, penetration). The crest follows the water level at a set freeboard or stays at a fixed
elevation.

## Installation

```r
install.packages("remotes")
remotes::install_github("el-cordero/damterra", subdir = "damterra")
remotes::install_github("el-cordero/damterra", subdir = "damterrastudio")
```

## Data handling

Elevation data, layers and results remain on your computer. The application works offline. If a basemap is
switched on, its provider receives requests for the area in view.

## Scope

Results are level-pool screening estimates. Hydrologic routing, spillways, seepage, stability and permitting
are outside the scope of the application. Results are not an engineering design.

## Licence

MIT, copyright Elvin Cordero. The Archivo typeface is licensed under the SIL Open Font License 1.1
(`inst/www/fonts/OFL.txt`).
