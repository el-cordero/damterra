# Builds the web site of damterra in the folder docs.
# Open damterra-project.Rproj and source this file, or run  Rscript website/build.R  from the main folder.
# Needs the packages knitr and rmarkdown, and pandoc, which RStudio includes.

# Address of the repository. If it is empty, a site on GitHub Pages finds the repository from its own address.
repository <- "https://github.com/el-cordero/damterra"
# Address of the site. Used for the preview picture in links.
address <- "https://el-cordero.github.io/damterra/"

if (!file.exists("damterra/DESCRIPTION")) stop("Start in the main folder of the repository.")
if (requireNamespace("pkgload", quietly = TRUE)) pkgload::load_all("damterra", quiet = TRUE) else library(damterra)
source("website/terrain.R", local = TRUE)

read <- function(f) paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
save_text <- function(x, f) { con <- file(f, "wb"); writeBin(charToRaw(enc2utf8(paste0(x, "\n"))), con); close(con) }
esc <- function(x) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", x, fixed = TRUE), fixed = TRUE), fixed = TRUE)
fill <- function(x, values) { for (n in names(values)) x <- gsub(paste0("{{", n, "}}"), values[[n]], x, fixed = TRUE); x }
strip <- function(x) trimws(gsub("\\s+", " ", gsub("<[^>]+>", "", x)))
for (d in c("docs/assets", "docs/reference/figures", "docs/articles/figures")) dir.create(d, recursive = TRUE, showWarnings = FALSE)

desc <- read.dcf("damterra/DESCRIPTION")
version <- desc[1, "Version"]
year <- sub("^.*?([0-9]{4}).*$", "\\1", read("LICENSE"))
db <- tools::Rd_db(dir = "damterra")
topic <- lapply(db, function(rd) {
  of <- function(tag) vapply(Filter(function(e) identical(attr(e, "Rd_tag"), tag), rd), function(e) trimws(paste(unlist(e), collapse = "")), "")
  list(name = of("\\name"), alias = of("\\alias"), title = of("\\title"))
})
names(topic) <- sub("[.]Rd$", "", names(db))
page_of <- unlist(lapply(names(topic), function(n) stats::setNames(rep(paste0(n, ".html"), length(topic[[n]]$alias)), topic[[n]]$alias)))

# ---- Code with colours and links to the reference ----
paint <- function(code, root = "../") {
  p <- tryCatch(utils::getParseData(parse(text = code, keep.source = TRUE), includeText = TRUE), error = function(e) NULL)
  if (is.null(p) || !nrow(p)) return(esc(code))
  p <- p[p$terminal & p$token %in% c("COMMENT", "STR_CONST", "NUM_CONST", "SYMBOL_FUNCTION_CALL"), ]
  lines <- strsplit(code, "\n", fixed = TRUE)[[1]]
  out <- character(length(lines))
  for (i in seq_along(lines)) {
    q <- p[p$line1 == i & p$line2 == i, ]
    q <- q[order(q$col1), ]
    at <- 1L
    for (k in seq_len(nrow(q))) {
      piece <- substr(lines[i], q$col1[k], q$col2[k])
      page <- page_of[piece]
      new <- switch(q$token[k], COMMENT = paste0("<span class=c>", esc(piece), "</span>"), STR_CONST = paste0("<span class=s>", esc(piece), "</span>"),
                    NUM_CONST = paste0("<span class=n>", esc(piece), "</span>"),
                    if (!is.na(page)) paste0("<a href=\"", root, "reference/", page, "\">", esc(piece), "</a>") else paste0("<span class=k>", esc(piece), "</span>"))
      out[i] <- paste0(out[i], esc(substr(lines[i], at, q$col1[k] - 1L)), new)
      at <- q$col2[k] + 1L
    }
    out[i] <- paste0(out[i], esc(substr(lines[i], at, nchar(lines[i]))))
  }
  paste(out, collapse = "\n")
}
code_block <- function(html) paste0("<div class=\"code many\"><button class=\"copy\" type=\"button\">Copy</button><pre><code>", html, "</code></pre></div>")

# ---- Runs R code and keeps code, output and figures as HTML ----
# Each piece is replaced by a word in the text and put back after conversion, so that nothing else changes it.
pieces <- list()
keep <- function(html) { pieces[[length(pieces) + 1L]] <<- html; paste0("\n\nPIECE", length(pieces), "END\n\n") }
put_back <- function(x) { force(x); for (i in rev(seq_along(pieces))) x <- sub(paste0("(<p>)?PIECE", i, "END(</p>)?"), gsub("\\", "\\\\", pieces[[i]], fixed = TRUE), x); x }
run <- function(text, folder, prefix) {
  old <- list(knitr::opts_chunk$get(), knitr::knit_hooks$get(), knitr::opts_knit$get(c("base.dir", "progress")))
  on.exit({ knitr::opts_chunk$restore(old[[1]]); knitr::knit_hooks$restore(old[[2]]); knitr::opts_knit$set(old[[3]]) })
  knitr::opts_knit$set(base.dir = NULL, progress = FALSE)
  knitr::render_markdown()
  knitr::knit_hooks$set(
    source = function(x, options) keep(code_block(paint(paste(x, collapse = "\n")))),
    output = function(x, options) if (identical(options$results, "asis")) x else keep(paste0("<pre class=\"out\"><code>", esc(sub("\\s+$", "", x)), "</code></pre>")),
    message = function(x, options) keep(paste0("<pre class=\"out message\"><code>", esc(trimws(x)), "</code></pre>")),
    warning = function(x, options) keep(paste0("<pre class=\"out message\"><code>", esc(trimws(gsub("\\s+", " ", x))), "</code></pre>")),
    plot = function(x, options) {
      say <- options$fig.cap
      keep(paste0("<figure class=\"shot\"><img src=\"figures/", basename(x), "\" loading=\"lazy\" alt=\"", esc(if (!is.null(options$fig.alt)) options$fig.alt[1] else if (!is.null(say)) say[1] else "Figure produced by the code above"), "\"",
                  sprintf(" width=\"%d\" height=\"%d\">", round(options$fig.width * options$dpi), round(options$fig.height * options$dpi)),
                  if (!is.null(say)) paste0("<figcaption>", esc(say[1]), "</figcaption>"), "</figure>"))
    })
  fresh <- function() knitr::opts_chunk$set(comment = "", dev = "png", dev.args = list(type = "cairo"), fig.path = paste0(folder, "/figures/", prefix, "-"), cache = FALSE)
  fresh()
  text <- gsub("knitr::opts_chunk$set(", "knitr::opts_chunk$set(dev.args = list(type = \"cairo\"), ", text, fixed = TRUE)
  knitr::knit(text = text, envir = new.env(parent = globalenv()), quiet = TRUE)
}
to_html <- function(md) {
  a <- tempfile(fileext = ".md")
  b <- tempfile(fileext = ".html")
  save_text(md, a)
  rmarkdown::pandoc_convert(a, to = "html5", from = "markdown+autolink_bare_uris-smart", output = b, options = c("--no-highlight", "--wrap=none"))
  read(b)
}

# ---- Pages ----
template <- read("website/src/page.html")
# GitHub Pages shows 404.html at the address that was not found, so its links start from the front page.
base <- "<script>if(/^\\/[^\\/]+\\/docs\\//.test(location.pathname))location.replace(location.pathname.replace(\"/docs/\",\"/\")+location.hash);if(location.protocol!==\"file:\")document.write('<base href=\"/'+(location.hostname.endsWith(\".github.io\")?location.pathname.split(\"/\")[1]+\"/\":\"\")+'\">')</script>"
search <- list()
page <- function(file, title, description, body, on = "", styles = "", scripts = "") {
  root <- if (grepl("/", file, fixed = TRUE)) "../" else ""
  here <- c(guide = "", reference = "", accuracy = "", news = "")
  if (nzchar(on)) here[on] <- " aria-current=\"page\""
  names(here) <- paste0("on:", names(here))
  card <- if (nzchar(address)) paste0("<meta property=\"og:image\" content=\"", address, "assets/card.jpg\"><meta name=\"twitter:card\" content=\"summary_large_image\">") else ""
  html <- sub("{{body}}", "BODYHERE", template, fixed = TRUE)
  html <- fill(html, c(list(base = if (file == "404.html") base else "", root = root, repository = repository, title = title, description = gsub("\"", "&quot;", description), card = card, styles = styles, scripts = scripts, version = version, year = year), as.list(here)))
  parts <- strsplit(html, "BODYHERE", fixed = TRUE)[[1]]
  html <- paste0(parts[1], body, parts[2])
  if (nzchar(repository)) {
    # Links to the repository and the installation from GitHub work without scripts.
    html <- gsub("data-repo=\"([^\"]*)\" hidden", paste0("href=\"", repository, "\\1\""), html)
    html <- gsub("data-online hidden", "data-online", gsub("data-local", "data-local hidden", html, fixed = TRUE), fixed = TRUE)
    html <- gsub("<span data-owner>[^<]*</span>", sub("https://github.com/", "", repository, fixed = TRUE), html)
  }
  save_text(html, file.path("docs", file))
}
menu <- function(x) paste0("<aside class=\"side\"><details open><summary>Contents</summary>", x, "</details></aside>")
to_list <- function(href, text, on = NULL) paste0("<ul>", paste0("<li><a href=\"", href, "\"", ifelse(seq_along(href) %in% on, " aria-current=\"page\"", ""), ">", text, "</a></li>", collapse = ""), "</ul>")

# Articles, from the vignettes of the package
article <- function(name, on, description) {
  message("Article ", name)
  text <- read(file.path("damterra/vignettes", paste0(name, ".Rmd")))
  field <- function(f) sub(paste0("(?s)^.*?\n", f, ": \"([^\"]*)\".*$"), "\\1", paste0("\n", text), perl = TRUE)
  title <- sub("(?s)^---\ntitle: \"([^\"]*)\".*$", "\\1", text, perl = TRUE)
  sub_title <- field("subtitle")
  pieces <<- list()
  body <- put_back(to_html(sub("(?s)^---\n.*?\n---\n", "", run(text, "docs/articles", name), perl = TRUE)))
  body <- gsub("<table[^>]*>", "<div class=\"scroll\"><table>", gsub("</table>", "</table></div>", body, fixed = TRUE))
  body <- gsub("<colgroup>.*?</colgroup>", "", gsub("style=\"text-align: right;\"", "align=\"right\"", body, fixed = TRUE), perl = TRUE)
  # Functions in the text become links.
  for (a in names(page_of)) body <- gsub(paste0("(?<!\">)<code>", a, "\\(\\)</code>"), paste0("<a href=\"../reference/", page_of[[a]], "\"><code>", a, "()</code></a>"), body, perl = TRUE)
  h <- regmatches(body, gregexpr("(?s)<h2 id=\"[^\"]+\">.*?</h2>", body, perl = TRUE))[[1]]
  id <- sub("(?s)^<h2 id=\"([^\"]+)\".*$", "\\1", h, perl = TRUE)
  for (i in seq_along(h)) search[[length(search) + 1L]] <<- list(t = strip(h[i]), d = title, u = paste0("articles/", name, ".html#", id[i]))
  search[[length(search) + 1L]] <<- list(t = title, d = sub_title, u = paste0("articles/", name, ".html"), first = TRUE)
  page(paste0("articles/", name, ".html"), paste0(title, " | damterra"), description, on = on,
       paste0("<div class=\"wrap doc\">", menu(to_list(paste0("#", id), strip(h))), "<article class=\"text\"><h1>", title, "</h1><p class=\"lead\">", sub_title, "</p>", body, "</article></div>"))
}

# Function reference, from the help pages
groups <- list(
  "Reservoir" = c("dam_model", "stage_storage", "stage_for_volume", "pool_depth", "valley_profile", "extend_dam", "plot.dam_model"),
  "Dam and quantities" = c("dam_design", "embankment", "dam_footprint", "compare_depths", "compare_dams"),
  "Existing dams" = c("undam", "read_dam"),
  "Screening of sites" = c("find_dam_sites", "site_model", "impoundment_index", "plot.dam_sites"),
  "Drainage and runoff" = c("dam_catchment", "flow_network", "storm_runoff", "condition_dem", "suggest_culverts"),
  "Land, uncertainty and report" = c("flooded_land", "dam_uncertainty", "plot.dam_uncertainty", "dam_report", "us_units", "convert_units"),
  "Example and test data" = c("example_valley", "locasin_case", "locasin_dams"),
  "Package and engines" = c("damterra-package", "whitebox_ready"))
left <- setdiff(names(topic), unlist(groups))
if (length(left)) groups[["Other"]] <- left
label <- function(n) { a <- topic[[n]]$alias; a <- setdiff(a, c("plot.dam_comparison", "plot.dam_depths", "plot.undam_comparison")); if (n == "damterra-package") "damterra" else paste0(a, "()") }
reference_menu <- function(n) menu(paste(vapply(names(groups), function(g) paste0("<h2>", g, "</h2>", to_list(paste0(groups[[g]], ".html"), vapply(groups[[g]], function(x) label(x)[1], ""), match(n, groups[[g]]))), ""), collapse = ""))

other_links <- c(page_of, tools::findHTMLlinks())
reference <- function(n) {
  message("Reference ", n)
  f <- tempfile()
  tools::Rd2HTML(db[[paste0(n, ".Rd")]], f, package = "damterra", Links = other_links, dynamic = FALSE, stages = c("build", "install", "render"))
  x <- sub("(?s)<hr ?/?><div style=\"text-align: center;\">.*$", "", read(f), perl = TRUE)
  x <- gsub("src=\"../help/figures/logo.png\" style='float: right'", "src=\"figures/logo.png\" style=\"float:right;width:128px;margin:0 0 16px 28px\"", x, fixed = TRUE)
  part <- strsplit(x, "<h3>", fixed = TRUE)[[1]][-1]
  name <- sub("(?s)</h3>.*$", "", part, perl = TRUE)
  part <- sub("(?s)^.*?</h3>", "", part, perl = TRUE)
  names(part) <- name
  part <- gsub("<a href=\"[^\"]*\"[^>]*><code>([^<]*)</code></a>", "<code>\\1</code>", part)
  # Links to the help of other packages only work inside R.
  part <- gsub("(?s)<a href=\"[.][.]/[.][.]/[^\"]*\"[^>]*>(.*?)</a>", "\\1", part, perl = TRUE)
  link <- function(h) { for (a in setdiff(names(page_of), topic[[n]]$alias)) h <- gsub(paste0("<code>", gsub(".", "[.]", a, fixed = TRUE), "(\\(\\))?</code>"), paste0("<a href=\"", page_of[[a]], "\"><code>", a, "\\1</code></a>"), h); gsub("<table.*?>", "<table>", h) }
  usage <- gsub("&gt;", ">", gsub("&lt;", "<", gsub("&amp;", "&", gsub("<[^>]+>", "", part["Usage"] %||% ""), fixed = TRUE), fixed = TRUE), fixed = TRUE)
  usage <- trimws(gsub("## S3 method for class '[^']*'\n", "", usage))
  body <- link(part[["Description"]])
  if (nzchar(usage)) body <- paste0(body, "<h2 id=\"usage\">Usage</h2><div class=\"code\"><pre><code>", paint(usage), "</code></pre></div>")
  if ("Arguments" %in% name) {
    rows <- regmatches(part[["Arguments"]], gregexpr("(?s)<tr><td>.*?</td></tr>", part[["Arguments"]], perl = TRUE))[[1]]
    if (!length(rows)) rows <- regmatches(part[["Arguments"]], gregexpr("(?s)<tr[^>]*>\\s*<td[^>]*>.*?</tr>", part[["Arguments"]], perl = TRUE))[[1]]
    cell <- lapply(rows, function(r) regmatches(r, gregexpr("(?s)<td[^>]*>.*?</td>", r, perl = TRUE))[[1]])
    body <- paste0(body, "<h2 id=\"arguments\">Arguments</h2><dl class=\"args\">", paste(vapply(cell, function(k) paste0("<dt>", strip(k[1]), "</dt><dd>", link(sub("(?s)^<td[^>]*>(.*)</td>$", "\\1", k[2], perl = TRUE)), "</dd>"), ""), collapse = ""), "</dl>")
  }
  for (k in setdiff(name, c("Description", "Usage", "Arguments", "Examples", "Author(s)"))) body <- paste0(body, "<h2 id=\"", tolower(gsub("[^A-Za-z]+", "-", k)), "\">", k, "</h2>", link(part[[k]]))
  e <- tempfile()
  tools::Rd2ex(db[[paste0(n, ".Rd")]], e)
  if (file.exists(e)) {
    code <- readLines(e)
    code <- code[-seq_len(grep("^### [*][*] Examples", code))]
    # Lines that are not run stay visible as comments. Lines that only test the package are left out.
    off <- cumsum(grepl("Don't show", code)) > cumsum(c(FALSE, grepl("End\\(Don't show\\)", code)[-length(code)]))
    code <- trimws(paste(code[!off & !grepl("Don't (show|run)|End\\(Don't", code)], collapse = "\n"), whitespace = "[\n]")
    pieces <<- list()
    file <- gsub(".", "-", n, fixed = TRUE)
    text <- run(paste0("```{r ", file, ", fig.width=7, fig.height=", if (grepl("undam|uncertainty", n)) 3.6 else 4.6, ", dpi=144, warning=FALSE}\n", code, "\n```"), "docs/reference", "example")
    body <- paste0(body, "<h2 id=\"examples\">Examples</h2>", put_back(trimws(text)))
  }
  title <- topic[[n]]$title
  if (n == "damterra-package") title <- "Terrain-based screening of dams and reservoirs"
  all <- unlist(groups, use.names = FALSE)
  k <- match(n, all)
  near <- paste0("<div class=\"near\">", if (k > 1) paste0("<a href=\"", all[k - 1], ".html\">Previous: ", label(all[k - 1])[1], "</a>") else "<span></span>",
                 if (k < length(all)) paste0("<a href=\"", all[k + 1], ".html\">Next: ", label(all[k + 1])[1], "</a>"), "</div>")
  search[[length(search) + 1L]] <<- list(t = paste(label(n), collapse = ", "), d = title, u = paste0("reference/", n, ".html"), k = strip(part[["Description"]]))
  page(paste0("reference/", n, ".html"), paste0(paste(label(n), collapse = ", "), " | damterra"), paste0(title, ". Function reference of the R package damterra."), on = "reference",
       paste0("<div class=\"wrap doc\">", reference_menu(n), "<article class=\"text\"><h1>", paste(label(n), collapse = ", "), "</h1><p class=\"lead\">", title, "</p>", body, near, "</article></div>"))
}
`%||%` <- function(a, b) if (is.null(a) || is.na(a)) b else a

# "Rscript website/build.R front" repeats only the front page.
only_front <- identical(commandArgs(TRUE)[1], "front")
if (!only_front) {
unlink(list.files(c("docs/reference/figures", "docs/articles/figures"), full.names = TRUE))
article("damterra", "guide", "Guide to a complete screening analysis of a dam site with the R package damterra.")
article("accuracy", "accuracy", "Verification of the R package damterra against exact solutions, published results and an independent program.")
for (n in unlist(groups)) reference(n)
file.copy("damterra/man/figures/logo.png", "docs/reference/figures/logo.png", overwrite = TRUE)
page("reference/index.html", "Function reference | damterra", "All functions of the R package damterra by task.", on = "reference",
     paste0("<div class=\"wrap doc\">", reference_menu(""), "<article class=\"text\"><h1>Function reference</h1><p class=\"lead\">Functions of damterra ", version, " by task</p>",
            paste(vapply(names(groups), function(g) paste0("<h2>", g, "</h2><div class=\"list\">", paste0("<a href=\"", groups[[g]], ".html\"><code>", vapply(groups[[g]], function(x) paste(label(x), collapse = ", "), ""), "</code><span>",
                         vapply(groups[[g]], function(x) if (x == "damterra-package") "Overview of the package" else topic[[x]]$title, ""), "</span></a>", collapse = ""), "</div>"), ""), collapse = ""), "</article></div>"))
search[[length(search) + 1L]] <- list(t = "Function reference", d = "All functions by task", u = "reference/index.html", first = TRUE)

# Changes by version
news <- to_html(gsub("(?m)^# damterra(studio)? ", "## ", read("damterra/NEWS.md"), perl = TRUE))
app <- to_html(gsub("(?m)^# damterra(studio)? ", "### ", gsub("(?m)^## ", "#### ", read("damterrastudio/NEWS.md"), perl = TRUE), perl = TRUE))
h <- regmatches(news, gregexpr("<h2[^>]*>.*?</h2>", news, perl = TRUE))[[1]]
for (i in h) news <- sub(i, paste0("<h2 id=\"v", gsub("[^0-9]+", "-", strip(i)), "\">Version ", strip(i), "</h2>"), news, fixed = TRUE)
page("news.html", "Changes by version | damterra", "Changes in each version of damterra and damterrastudio.", on = "news",
     paste0("<div class=\"wrap doc\">", menu(to_list(c(paste0("#v", gsub("[^0-9]+", "-", strip(h))), "#studio"), c(paste("Version", strip(h)), "damterrastudio"))), "<article class=\"text\"><h1>Changes by version</h1><p class=\"lead\">Package damterra</p>", news, "<h2 id=\"studio\">Application damterrastudio</h2>", app, "</article></div>"))
}

# ---- Front page ----
message("Front page")
terrain <- "docs/assets/terrain.js"
write_terrain(terrain)
flow <- strsplit(paste0("\n", read("website/src/workflow.R")), "\n## ---- ", fixed = TRUE)[[1]][-1]
head <- lapply(strsplit(sub("\n.*$", "", flow), " | ", fixed = TRUE), trimws)
body <- trimws(sub("^[^\n]*\n", "", flow), whitespace = "[\n]")
size <- lapply(head, function(h) if (length(h) > 3 && grepl("^fig", h[4])) as.numeric(strsplit(h[4], " ")[[1]][-1]) else c(7, 4))
pieces <- list()
text <- run(paste0("```{r ", vapply(head, `[`, "", 1), ", results='hold', fig.show='hold', dpi=170, fig.width=", vapply(size, `[`, 0, 1), ", fig.height=", vapply(size, `[`, 0, 2),
                   ifelse(vapply(head, function(h) length(h) > 3 && h[4] == "show", NA), ", eval=FALSE", ""), "}\n", body, "\n```\nSTEPEND", collapse = "\n"), "docs/assets", "step")
dir.create("docs/assets/figures", showWarnings = FALSE)
got <- strsplit(text, "STEPEND", fixed = TRUE)[[1]][seq_along(head)]
steps <- vapply(seq_along(head), function(i) {
  id <- as.integer(regmatches(got[i], gregexpr("(?<=PIECE)[0-9]+(?=END)", got[i], perl = TRUE))[[1]])
  html <- unlist(pieces[id])
  figure <- grepl("^<figure", html)
  code <- gsub("href=\"../", "href=\"", html[!figure & grepl("^<div class=\"code", html)], fixed = TRUE)
  out <- html[!figure & grepl("^<pre", html)]
  right <- if (any(figure)) gsub("src=\"figures/", "src=\"assets/figures/", html[figure], fixed = TRUE) else out
  paste0("<div class=\"step\"><div><h3>", head[[i]][2], "</h3><p>", head[[i]][3], "</p>", if (any(figure)) paste(c(code, out), collapse = ""), "</div><div>",
         if (any(figure)) sub("alt=\"[^\"]*\"", paste0("alt=\"", head[[i]][2], ", figure produced by the code\""), right) else paste(c(code, out), collapse = ""), "</div></div>")
}, "")

res <- function(f) utils::read.csv(file.path("analysis/results", f))
e <- res("exact-valleys.csv")
l <- res("reference-dams.csv")
g <- subset(res("germantown-storage.csv"), cell_m == 5)
signed <- function(x, d) sub("-", "\u2212", sprintf(paste0("%+.", d, "f%%"), x))
event <- ifelse(g$date == "Spillway", "Spillway level", paste("Flood of", substr(g$date, 1, 4)))
num <- function(x, d) formatC(x, format = "f", digits = d)
save_text(paste0("// Results shown on the front page, from analysis/results. Written by website/build.R.\nwindow.RESULTS={exact:[",
                 paste0("{r:", e$ratio, ",m:", num(e$error_mean, 4), ",s:", num(e$error_sd, 4), ",n:", e$grids, "}", collapse = ","), "],\nlocasin:[",
                 paste0("[", l$id, ",", num(l$net_locasin_m3 / 1e3, 2), ",", num(l$net_damterra_m3 / 1e3, 2), "]", collapse = ","), "],\ngermantown:[",
                 paste0("{n:\"", event, "\",p:", num(g$published_m3 / 1e6, 3), ",c:", num(g$net_m3 / 1e6, 3), ",d:", num(g$difference_pct, 2), "}", collapse = ","), "]};"), "docs/assets/results.js")
bibtex <- paste0("@software{damterra,\n  author  = {Cordero, Elvin},\n  title   = {damterra: terrain-based screening of\n             dams and reservoirs in R},\n  version = {", version, "},\n  year    = {", year, "}", if (nzchar(repository)) paste0(",\n  url     = {", repository, "}"), "\n}")
code <- list(app = "library(damterrastudio)\nlaunch_studio()\n\n# With another elevation model\nlaunch_studio(\"terrain.tif\", z_unit = \"ft\")",
             install = "source(\"setup.R\")    # installs the required packages\nsource(\"run-app.R\")  # opens the application\n\n# Installation as packages\ninstall.packages(c(\"damterra\", \"damterrastudio\"),\n                 repos = NULL, type = \"source\")",
             online = "install.packages(\"remotes\")\nremotes::install_github(\"OWNERHERE\",\n                        subdir = \"damterra\")\n\n# Map application\nremotes::install_github(\"OWNERHERE\",\n                        subdir = \"damterrastudio\")")
code <- lapply(code, paint, root = "")
code$online <- gsub("OWNERHERE", "<span data-owner>name/damterra</span>", code$online, fixed = TRUE)
page("index.html", "damterra: dam and reservoir screening in R", "R package for terrain-based screening of dams and reservoirs. Delineates the reservoir behind a proposed dam, solves for the water level of a required storage, and measures the embankment.",
     fill(read("website/src/home.html"), list(steps = paste(steps, collapse = "\n"), "code:app" = code$app, "code:install" = code$install, "code:install-online" = code$online, bibtex = esc(bibtex),
       "exact-key" = signed(e$error_mean[1], 2), "exact-sd" = sprintf("%.2f%%", e$error_sd[1]),
       "locasin-key" = sprintf("%.1f%%", max(abs(l$net_difference_pct))), "locasin-median" = signed(stats::median(l$net_difference_pct), 2),
       "germantown-key" = paste(signed(min(g$difference_pct), 1), "to", signed(max(g$difference_pct), 1)))),
     styles = "<link rel=\"stylesheet\" href=\"assets/home.css\">")
page("404.html", "Page not found | damterra", "Page not found", "<div class=\"wrap\" style=\"padding-block:90px 140px\"><h1>Page not found</h1><p style=\"margin:16px 0 24px\">The address does not exist on this site. The search covers all functions and articles.</p><a class=\"btn main\" href=\"index.html\">Front page</a> <a class=\"btn\" href=\"reference/index.html\">Function reference</a></div>")
search[[length(search) + 1L]] <- list(t = "Installation", d = "Requirements and commands", u = "index.html#install", first = TRUE)
search[[length(search) + 1L]] <- list(t = "User guide of damterrastudio", d = "Work with the map application", u = "user-guide.html", first = TRUE)
q <- function(x) paste0("\"", gsub("\"", "\\\"", gsub("\\", "\\\\", x, fixed = TRUE), fixed = TRUE), "\"")
if (!only_front) save_text(paste0("window.INDEX=[", paste(vapply(search, function(s) paste0("{t:", q(gsub("&amp;", "&", s$t)), ",d:", q(s$d), ",u:", q(s$u), if (!is.null(s$k)) paste0(",k:", q(s$k)), if (isTRUE(s$first)) ",first:1", "}"), ""), collapse = ",\n"), "];"), "docs/assets/search.js")

file.copy(file.path("website/src", c("site.css", "home.css", "site.js", "home.js", "scene.js", "engine.js")), "docs/assets", overwrite = TRUE)
file.copy(list.files("website/images", full.names = TRUE), "docs/assets", overwrite = TRUE)
file.copy("damterra/vignettes/archivo.woff2", "docs/assets", overwrite = TRUE)
file.copy("damterra/vignettes/archivo-OFL.txt", "docs/assets/archivo-license.txt", overwrite = TRUE)
file.create("docs/.nojekyll")
message("The site is in docs. Open docs/index.html.")
