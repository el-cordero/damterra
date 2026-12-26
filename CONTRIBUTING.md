# Contributing

Contributions, bug reports and questions are welcome.

## Questions and support

Open an [issue](https://github.com/el-cordero/damterra/issues) in this repository. Please search existing issues first.
The user guide inside damterrastudio (**User guide**, or `studio_guide()`) and the package vignettes answer most
questions about use and methods.

## Reporting a problem

Open an issue with

* what you did, what you expected and what happened,
* a short script that shows the problem, if possible with `example_valley()` or a small clipped elevation model,
* the output of `sessionInfo()`.

Do not post confidential terrain data or site names. For problems in the application, the R script from the
Outputs panel is usually enough.

## Changing the code

1. For anything larger than a correction, open an issue first so that the approach can be agreed.
2. Fork the repository and create a branch.
3. Open `damterra-project.Rproj` and source `setup.R` once. `load.R` loads both packages from source.
4. Add or change tests in `tests/testthat`. A new calculation needs a test against an exact solution, a published
   result or an independent program.
5. Update the documentation with `roxygen2::roxygenise()` and add a line to `NEWS.md`.
6. Source `run-tests.R`, then open a pull request that describes the change.

Calculations belong in `damterra`. `damterrastudio` only presents them.

If you used generative AI for a contribution, say so in the pull request, and say what you checked yourself.

## Maintenance

Elvin Cordero maintains both packages and decides on changes and releases. Issues are answered as time allows,
without a guaranteed response time. Releases follow semantic versioning and are listed in each package's `NEWS.md`.

Contributions are accepted under the MIT license of the project. Please be respectful and constructive.
