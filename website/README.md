# Web site

The site in `docs` is built from this folder and from the help pages, vignettes and results in the repository.

## Publish on GitHub Pages

1. Push the repository, including `docs`, to GitHub.
2. In the repository on GitHub open **Settings > Pages**. Under **Build and deployment** select **Deploy from a branch**, then the
   branch `main` and the folder `/docs`.
3. The site appears at https://el-cordero.github.io/damterra/ after a few minutes.

With the folder `/ (root)`, `index.html` in the main folder of the repository leads visitors to `docs/index.html`.

The addresses of the repository and of the site are set at the top of `build.R`.

## Build again after changes

Open `damterra-project.Rproj` and run

```r
install.packages(c("knitr", "rmarkdown"))   # once
source("website/build.R")
```

The build takes about two minutes and needs pandoc, which RStudio includes. Changed function help, vignettes, version notes and results
are taken over automatically. The text of the front page is in `src/home.html`, its R examples are in `src/workflow.R`.
The table that compares the results with WhiteboxTools appears only if WhiteboxTools is installed.

## Demonstration on the front page

`src/engine.js` repeats the calculation of `dam_model()`, `stage_storage()`, `stage_for_volume()` and `embankment()` in the browser.
`check-demo.R` compares it with the package for 40 dams on the terrain at Germantown Dam (needs Node.js). Run it after changes to the
calculation in either place.

| File | Contents |
|---|---|
| `build.R`, `terrain.R` | Build of all pages, and of the terrain file for the demonstration |
| `src/` | Page template, front page, styles and scripts |
| `images/` | Icon, picture of the application and preview pictures |
| `logo/` | Logos of both packages, and the script that draws them and the icons |
| `check-demo.R`, `check-demo.js` | Comparison of the demonstration with the package |
