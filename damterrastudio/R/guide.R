guide_html <- function() {
  paste(readLines(system.file("guide", "guide.html", package = "damterrastudio", mustWork = TRUE),
                  encoding = "UTF-8", warn = FALSE), collapse = "\n")
}
# Contents list, read from the headings so that the two always agree.
guide_index <- function(html) {
  x <- regmatches(html, gregexpr("<section id=\"[^\"]+\">\\s*<h3>[^<]+</h3>", html))[[1]]
  data.frame(id = sub(".*id=\"([^\"]+)\".*", "\\1", x), title = sub(".*<h3>([^<]+)</h3>.*", "\\1", x))
}
guide_nav <- function(html) {
  x <- guide_index(html)
  tags$nav(`aria-label` = "Contents", tags$ul(lapply(seq_len(nrow(x)), function(i)
    tags$li(tags$a(href = paste0("#", x$id[i]), HTML(x$title[i]))))))
}
guide_dialog <- function() {
  html <- guide_html()
  tags$dialog(id = "guide", `aria-labelledby` = "guide_title",
    tags$div(class = "guide-head", tags$h2(id = "guide_title", "User guide"),
      tags$input(type = "search", id = "guide_find", placeholder = "Search the guide", `aria-label` = "Search the guide"),
      tags$button(type = "button", class = "btn", id = "guide_close", "Close")),
    guide_nav(html),
    tags$article(tabindex = "0", HTML(html), tags$p(id = "guide_none", hidden = NA, "No section contains this text.")))
}

#' User guide as a page
#'
#' Writes the guide that the application shows under **User guide** to a single web page
#' that needs no other files. It opens in any browser and can be printed.
#'
#' @param file Path of the page to write, ending in `.html`. The default is a temporary
#'   file.
#' @param open Whether to open the page in a browser.
#' @return The path to the page, invisibly.
#' @examples
#' f <- studio_guide(open = FALSE)
#' @export
studio_guide <- function(file = tempfile("damterrastudio-guide-", fileext = ".html"), open = interactive()) {
  if (!is.character(file) || length(file) != 1L || !grepl("\\.html?$", file, ignore.case = TRUE))
    stop("`file` must be a path ending in .html.", call. = FALSE)
  www <- system.file("www", package = "damterrastudio", mustWork = TRUE)
  css <- paste(readLines(file.path(www, "studio.css"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
  font <- file.path(www, "fonts", "archivo.woff2")
  data <- gsub("[\r\n]", "", jsonlite::base64_enc(readBin(font, "raw", file.size(font))))
  css <- sub("url(fonts/archivo.woff2)", paste0("url(data:font/woff2;base64,", data, ")"), css, fixed = TRUE)
  html <- guide_html()
  page <- c("<!DOCTYPE html>", "<html lang=\"en\"><head><meta charset=\"utf-8\">",
    "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\"><title>damterra studio user guide</title>",
    paste0("<style>", css, "\n",
      "html, body { height: auto; } #guide { width: auto; height: auto; max-height: none; border-radius: 0; overflow: visible; ",
      "display: grid; grid-template: \"head head\" auto \"nav text\" auto / 238px minmax(0, 1fr); }\n",
      "#guide nav { position: sticky; top: 0; align-self: start; height: 100vh; } #guide article { overflow: visible; }\n",
      "@media (max-width: 860px) { #guide { grid-template: \"head\" auto \"text\" auto / minmax(0, 1fr); } }\n",
      "@media print { #guide { display: block; } #guide nav { display: none; } #guide section { break-inside: avoid-page; } ",
      ".guide-head { background: none; color: var(--ink); } #guide article { padding: 0; } }</style></head><body>"),
    "<main id=\"guide\"><div class=\"guide-head\"><h2>damterra studio user guide</h2></div>",
    as.character(guide_nav(html)), "<article>", html, "</article></main></body></html>")
  con <- file(file, "wb")
  on.exit(close(con))
  writeLines(enc2utf8(page), con, useBytes = TRUE)
  if (open) utils::browseURL(file)
  invisible(file)
}
