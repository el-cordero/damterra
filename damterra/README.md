# damterra

Terrain-based screening of dams and reservoirs in R.

damterra evaluates proposed dam sites from a digital elevation model. It delineates the reservoir
behind a dam axis, computes its elevation-area-storage relation, measures the dam needed to
form it, screens a landscape for alternative sites, and documents the result in a formatted report.

```r
library(damterra)

v <- example_valley()
m <- dam_model(v$dem, v$dam, v$upstream)

us_units(stage_for_volume(m, c(90, 200, 340), unit = "acre-ft"), "acre-ft")
us_units(embankment(m, 112))
find_dam_sites(v$dem, volume = 200, unit = "acre-ft", max_length = 350)

dam_report(m, "site-report.html", volume = c(90, 200, 340), unit = "acre-ft")
```

The companion package `damterrastudio` provides the same analysis in an interactive map application.

## Functions

| Task | Functions |
|---|---|
| Reservoir geometry | `dam_model()`, `stage_storage()`, `stage_for_volume()`, `pool_depth()`, `pool_outline()`, `valley_profile()` |
| Dam type and quantities | `dam_design()`, `embankment()`, `dam_footprint()`, `compare_depths()`, `extend_dam()` |
| Existing dams | `undam()`, `compare_undam()`, `read_dam()` |
| Comparing dams | `compare_dams()` |
| Site screening | `find_dam_sites()`, `site_model()`, `impoundment_index()` |
| Hydrology | `flow_network()`, `dam_catchment()`, `storm_runoff()`, `condition_dem()` |
| Constraints | `flooded_land()`, `suggest_culverts()` |
| Uncertainty | `dam_uncertainty()` |
| Reporting | `dam_report()`, `us_units()`, `convert_units()` |

## Installation

```r
install.packages("remotes")
remotes::install_github("el-cordero/damterra", subdir = "damterra")
```

The package contains no compiled code, so no build tools are required.
[WhiteboxTools](https://www.whiteboxgeo.com/) (Lindsay, 2016, [doi:10.1016/j.cageo.2016.07.003](https://doi.org/10.1016/j.cageo.2016.07.003))
can be used as an alternative engine for drainage, storage and terrain conditioning. It is optional and is called
through the R package [whitebox](https://CRAN.R-project.org/package=whitebox) by Qiusheng Wu and Andrew Brown.

## Verification

| Quantity | Reference | Result |
|---|---|---|
| Storage, same dam geometry | LOCASIN, 106 published dams | within 0.1% |
| Net storage behind an embankment | LOCASIN, 106 published dams | within 1.1% |
| Embankment fill | LOCASIN, 106 published dams | median +5.6%, range -4% to +29% |
| Embankment fill | Exact V-shaped valley | within 0.4% |
| Wall volume | Exact V-shaped valley | within 0.4% |

The two programs sample the embankment section at different resolutions, which contributes to the wider
spread in fill. At Germantown Dam, Ohio, net storage
differs by -4.3% to +2.2% from published values (folder `analysis` of the repository). See
`vignette("accuracy", package = "damterra")`.

## Scope

Results are static, level-pool screening estimates. Hydrologic routing, seepage, foundation conditions,
stability, spillway capacity, dam-breach hazard and permitting are outside the scope of the package.
Results are not an engineering design.

## Licence

MIT, copyright Elvin Cordero. The LOCASIN test case in `inst/extdata/locasin` is copyright its author under
the BSD 3-Clause License. The Archivo typeface is licensed under the SIL Open Font License 1.1.
