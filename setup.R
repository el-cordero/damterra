# Run once: installs the packages that damterra and damterrastudio need.
need <- c("terra", "shiny", "leaflet", "htmltools", "htmlwidgets", "jsonlite", "png",
          "pkgload", "testthat", "knitr", "rmarkdown")
miss <- need[!vapply(need, requireNamespace, NA, quietly = TRUE)]
if (length(miss)) install.packages(miss)
still <- need[!vapply(need, requireNamespace, NA, quietly = TRUE)]
if (length(still)) stop("Could not install: ", paste(still, collapse = ", "))
message("Setup complete. Next, source run-app.R.")
