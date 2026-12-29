# damterra <img src="damterrastudio/man/figures/logo.png" align="right" height="139" alt="damterrastudio logo" /> <img src="damterra/man/figures/logo.png" align="right" height="139" alt="damterra logo" />

Terrain-based screening of dams and reservoirs in R.

Draw a dam axis on an elevation model and get the reservoir behind it, the water level for a required volume, and the
quantities of the dam as an embankment, wall or sheet pile wall. Compare alternatives, screen a landscape for sites,
estimate uncertainty and write a site report.

| Package | Purpose |
|---|---|
| [`damterra`](damterra/) 0.7.0 | All calculations, for use in R scripts |
| [`damterrastudio`](damterrastudio/) 0.3.1 | Map application that runs on your own computer |

The [web site](https://el-cordero.github.io/damterra/) contains an interactive example at Germantown Dam, the guide, the function reference and the
verification report.

![The application damterrastudio](docs/damterrastudio.png)

## Why

Early planning of detention basins, farm reservoirs and water-harvesting structures compares many alternatives on
terrain data. damterra provides the complete sequence of calculations as documented and tested functions, so that an
analysis can be scripted, repeated with revised inputs and cited. It is intended for researchers and practitioners in
hydrology, watershed management and water resources, and for teaching.

Results are level-pool screening estimates. They are not engineering designs.

## Start the application from the source folder

1. Open `damterra-project.Rproj` in RStudio.
2. Source `setup.R` once to install the required packages.
3. Source `run-app.R`.

Everything runs from the source folders, so code changes take effect the next time you source `run-app.R`. Select
**User guide** in the application for instructions. The same guide is in `docs/user-guide.html`.

## Use the package

```r
install.packages("remotes")
remotes::install_github("el-cordero/damterra", subdir = "damterra")
remotes::install_github("el-cordero/damterra", subdir = "damterrastudio")   # map application
```

```r
library(damterra)
v <- example_valley()
m <- dam_model(v$dem, v$dam, v$upstream)

# Water level that stores 200 acre-feet
need <- stage_for_volume(m, 200, "acre-ft")

# The same axis as an embankment and as a sheet pile wall
us_units(embankment(m, need$level_m, dam_design()))
us_units(embankment(m, need$level_m, dam_design(type = "sheet", embedment_m = 5)))
```

See `vignette("damterra")` for a full analysis and `vignette("accuracy")` for the verification.

## Contents

| Item | Contents |
|---|---|
| `run-app.R`, `run-tests.R`, `load.R`, `setup.R` | Open the application, run the tests, load both packages, install what they need |
| `check-everything.R` | Runs all tests, repeats the published calculations and compares them with the saved results |
| `data/` | Place for your own elevation models, which are not part of the repository |
| `docs/` | Web site and user guide |
| `website/` | Sources of the web site, with instructions for building and publishing it |
| `analysis/` | Data, scripts and results of the Germantown Dam case study and the verification |

## Contributing and support

Questions, error reports and suggestions are welcome as [issues](https://github.com/el-cordero/damterra/issues). See [CONTRIBUTING.md](CONTRIBUTING.md).

## License

MIT, copyright Elvin Cordero. See [LICENSE](LICENSE).
