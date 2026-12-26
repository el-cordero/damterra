# Writes docs/assets/terrain.js, the terrain of the demonstration on the front page.
# Called by build.R. The cells are the 10 m cells of analysis/data/germantown-ground-10m.tif, to the centimetre.
write_terrain <- function(file) {
  g <- terra::crop(terra::rast("analysis/data/germantown-ground-10m.tif"), terra::ext(710000, 724400, 4389000, 4399200))
  z <- matrix(as.integer(round(terra::values(g, mat = FALSE) * 100)), nrow(g), byrow = TRUE)
  # Each cell is stored as its difference from the plane through three neighbours, which compresses well.
  n <- nrow(z)
  k <- ncol(z)
  p <- z
  p[-1, -1] <- z[-1, -1] - z[-n, -1] - z[-1, -k] + z[-n, -k]
  p[1, -1] <- z[1, -1] - z[1, -k]
  p[-1, 1] <- z[-1, 1] - z[-n, 1]
  p <- as.integer(t(p))
  p <- ifelse(p >= 0L, 2L * p, -2L * p - 1L)
  data <- memCompress(as.raw(c(p %/% 256L, p %% 256L)), "gzip")
  # The built dam and the first sites of the search, as axis coordinates.
  axis <- terra::crds(terra::vect("analysis/data/germantown-axis.gpkg"))
  axis <- axis[c(1, nrow(axis)), ]
  xy <- function(m) paste0("[", paste(sprintf("[%.1f,%.1f]", m[, 1], m[, 2]), collapse = ","), "]")
  scenarios <- paste(readLines("analysis/data/germantown-scenarios.json", warn = FALSE), collapse = " ")
  sites <- regmatches(scenarios, gregexpr("\"axis\": *\\[.*?\\] *\\] *,|\"axis\": *\\[.*?\\] *\\] *\\]", scenarios, perl = TRUE))[[1]]
  sites <- lapply(sites, function(s) matrix(as.numeric(regmatches(s, gregexpr("[0-9]+[.]?[0-9]*", s))[[1]]), ncol = 2, byrow = TRUE))
  writeLines(c(
    "// Terrain at Germantown Dam, Ohio, after removal of the dam. Source: U.S. Geological Survey lidar data of 2021. Written by website/terrain.R.",
    sprintf("window.TERRAIN={nc:%d,nr:%d,res:%g,xmin:%.0f,ymax:%.0f,built:%s,sites:[%s],", k, n, terra::res(g)[1], terra::xmin(g),
            terra::ymax(g), xy(axis), paste(vapply(sites[-1], xy, ""), collapse = ",")),
    "unpack(b){const{nc,nr}=this,n=nc*nr,z=new Int32Array(n),out=new Float32Array(n);for(let j=0,i=0;j<nr;j++)for(let x=0;x<nc;x++,i++){",
    "const v=b[i]*256+b[i+n],d=v&1?-(v+1)/2:v/2;z[i]=d+(x&&j?z[i-1]+z[i-nc]-z[i-nc-1]:x?z[i-1]:j?z[i-nc]:0);out[i]=z[i]/100}return out},",
    sprintf("data:\"%s\"};", xfun::base64_encode(data))), file)
}
