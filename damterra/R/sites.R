# Ground outward from a point in one direction, as distance to first reach each
# level. `run` holds the highest ground met so far.
.outward <- function(r, z, xy, dir, reach, step) {
  s <- seq(0, reach, by = step)
  g <- z[terra::cellFromXY(r, cbind(xy[1] + dir[1] * s, xy[2] + dir[2] * s))]
  gap <- which(!is.finite(g))[1]
  if (!is.na(gap)) g <- g[seq_len(gap - 1L)]
  list(s = s[seq_along(g)], ground = g, run = cummax(g))
}

.first_reach <- function(o, level) {
  i <- findInterval(level, o$run, left.open = TRUE) + 1L
  ifelse(i <= length(o$s), o$s[pmin(i, length(o$s))], Inf)
}

# Straight dams through one point: for each direction, the highest crest that
# fits the length and depth limits, and the size of the dam up to a shared level.
.try_angles <- function(r, z, xy, along, angles, max_length, max_depth) {
  step <- min(terra::res(r)) / 2
  base <- z[terra::cellFromXY(r, matrix(xy, 1))]
  if (!is.finite(base)) return(NULL)
  levels <- base + seq(0, max_depth, length.out = 41)[-1]
  a <- atan2(along[2], along[1]) + pi / 2 + angles * pi / 180
  cand <- lapply(a, function(t) {
    dir <- c(cos(t), sin(t))
    left <- .outward(r, z, xy, -dir, max_length, step)
    right <- .outward(r, z, xy, dir, max_length, step)
    if (!length(left$s) || !length(right$s)) return(NULL)
    len <- .first_reach(left, levels) + .first_reach(right, levels)
    top <- sum(len <= max_length)
    if (!top) return(NULL)
    list(dir = dir, left = left, right = right, crest = levels[top], step = step)
  })
  cand <- Filter(Negate(is.null), cand)
  if (!length(cand)) return(NULL)
  shared <- stats::median(vapply(cand, `[[`, 0, "crest"))
  size <- vapply(cand, function(k) .face(k, min(shared, k$crest))$area, 0) +
    1e12 * vapply(cand, function(k) k$crest < shared, NA)
  cand[order(size)]
}

# Dam up to a water level: its length and upright area, and its two ends.
.face <- function(k, level) {
  a <- .first_reach(k$left, level)
  b <- .first_reach(k$right, level)
  up <- function(o, s) sum(pmax(0, level - o$ground[o$s < s])) * k$step
  list(length = a + b, area = up(k$left, a) + up(k$right, b), left = a, right = b)
}

# Fill of an embankment estimated from the ground along the dam only. It treats the
# ground as level up and down the valley, which is close enough to compare sites.
.quick_fill <- function(k, level, design, scale) {
  crest <- level + design$freeboard_m
  up <- function(o) {
    n <- which(o$ground >= crest)[1]
    h <- if (is.na(n)) crest - o$ground else crest - o$ground[seq_len(n - 1L)]
    h <- pmax(0, h)
    sum(.section_area(design, h))
  }
  (up(k$left) + up(k$right)) * k$step * scale
}

# Solve one crossing. Returns the site, or the reason it was turned down.
.solve_site <- function(r, z, xy, k, up, need, gates, rule) {
  # Reach a little beyond the crest so that the ends are not the limit.
  line <- function(c0) {
    f <- .face(k, c0)
    rbind(xy - k$dir * (f$left + k$step), xy + k$dir * (f$right + k$step))
  }
  m <- tryCatch(.build_model(r, z, line(k$crest), up, "m", gates, enough = need[2] * (1 + 1e-9)),
                error = function(e) NULL)
  if (is.null(m) || m$capacity_m3 < need[1]) return("insufficient storage")
  want <- if (need[1] == need[2]) need[1] else
    seq(need[1], min(need[2], m$capacity_m3), length.out = 12)
  s <- stage_for_volume(m, want)
  s <- s[s$status == "ok", ]
  if (!nrow(s)) return("insufficient storage")
  # The dam must be deepest at the stream it was placed on, not in another valley.
  if (z[terra::cellFromXY(r, matrix(xy, 1))] - m$base_m > 0.1 * max(s$depth_m))
    return("lower ground beside the stream")
  s <- s[s$depth_m <= rule$max_depth_m, ]
  if (!nrow(s)) return("depth limit exceeded")
  part <- list()
  if (!is.null(rule$dry) || !is.null(rule$land)) {
    keep <- rep(TRUE, nrow(s))
    for (q in seq_len(nrow(s))) {
      cells <- m$cell[m$level < s$level_m[q]]
      if (!is.null(rule$dry) && any(rule$dry[cells])) keep[q] <- FALSE
      if (!is.null(rule$land)) {
        n <- table(rule$land[cells])
        if (any(n[names(rule$limits)] * m$cell_area > rule$limits)) keep[q] <- FALSE
        part[[q]] <- c(suited = sum(n[rule$suited]), unsuited = sum(n[rule$unsuited])) /
          length(cells)
      }
    }
    if (!any(keep)) return("restricted land flooded")
    s <- s[keep, ]
    part <- if (length(part)) part[keep]
  }
  scale <- terra::linearUnits(r)
  f <- lapply(s$level_m, function(h) .face(k, h))
  t <- data.frame(x = xy[[1]], y = xy[[2]], level_m = s$level_m, depth_m = s$depth_m,
                  storage_m3 = s$volume, area_m2 = s$area_m2,
                  mean_depth_m = s$volume / s$area_m2,
                  length_m = vapply(f, `[[`, 0, "length") * scale,
                  face_m2 = vapply(f, `[[`, 0, "area") * scale,
                  fill_m3 = vapply(s$level_m, function(h) .quick_fill(k, h, rule$design, scale), 0))
  t$storage_ratio <- t$storage_m3 / t$fill_m3
  if (length(part)) t <- cbind(t, do.call(rbind, lapply(part, function(p)
    data.frame(suited_share = p[["suited"]], unsuited_share = p[["unsuited"]]))))
  # With a range of volumes, keep the depth that does best at this crossing.
  if (nrow(t) > 1L) t <- t[.rank_sites(t, rule$rank_by)$order[1], ]
  extra <- max(0.1 * t$depth_m, rule$design$freeboard_m)
  list(row = t, cells = m$cell[m$level < t$level_m], up = up, dir = k$dir, xy = xy,
       dam = line(min(k$crest, t$level_m + extra)))
}

.more_is_better <- c("storage_ratio", "storage_m3", "mean_depth_m", "suited_share")

# Order of sites and their scores. Plain names give the average rank. Named weights
# scale each measure from 0 (worst here) to 1 (best here) and add them up.
.rank_sites <- function(t, by) {
  weights <- is.numeric(by)
  name <- if (weights) names(by) else by
  v <- lapply(name, function(b) if (b %in% .more_is_better) -t[[b]] else t[[b]])
  if (weights) {
    part <- lapply(v, function(x) {
      d <- diff(range(x))
      if (d == 0) rep(1, length(x)) else (max(x) - x) / d
    })
    score <- Reduce(`+`, Map(`*`, part, by / sum(by)))
    list(order = order(-score), score = score)
  } else {
    score <- rowMeans(matrix(vapply(v, rank, numeric(nrow(t))), nrow(t)))
    list(order = order(score), score = NULL)
  }
}

.not_beaten <- function(x) {
  vapply(seq_len(nrow(x)), function(i) {
    other <- sweep(x, 2, x[i, ], "-")
    !any(rowSums(other <= 0) == ncol(x) & rowSums(other < 0) > 0)
  }, NA)
}

#' Screen a landscape for dam sites
#'
#' Evaluates dam alignments along every stream and ranks the ones that meet the storage
#' requirement and the constraints. For each alignment it solves for the water level,
#' then reports dam length, embankment fill, flooded area, drainage area and the usual
#' screening ratios.
#'
#' @details
#' The search has two stages. Crossings are placed along streams at regular
#' `spacing`, each is tried in several directions, and all are solved on a
#' coarser copy of the terrain when `dem` is large. The best ones are then solved
#' again on the full elevation model, and only those are returned.
#'
#' The storage requirement can be
#' * one `volume` that every site must hold,
#' * a range, `volume = c(min, max)`. Each crossing is then solved at several depths and
#'   the one that ranks best is kept,
#' * a depth of `runoff` over the land draining to each site. This is the fair comparison
#'   when sites have different drainage areas. Small side valleys then need only
#'   small dams, so raise `min_catchment_m2` if they should not count.
#'
#' Alignments are straight and at right angles to the stream, give or take the directions
#' in `angles`. Fill is estimated from the ground along each alignment during screening
#' and measured with [embankment()] for the sites returned. Geology, access, ownership
#' and permits are not considered. Treat the result as a shortlist for review.
#'
#' @section Ranking:
#' `rank_by` can name one or more measures, which are then combined by average rank:
#' `"storage_ratio"` (storage per unit of fill), `"fill_m3"`, `"storage_m3"`, `"depth_m"`,
#' `"length_m"`, `"face_m2"` (upright area of the dam below the water level), `"area_m2"`
#' (flooded area), `"mean_depth_m"`, and with a `land` layer `"suited_share"` and
#' `"unsuited_share"`. More is better for storage, the storage ratio, mean depth and the
#' suited share. Less is better for the rest.
#'
#' Named weights, such as `c(storage_ratio = 0.5, area_m2 = 0.3, unsuited_share = 0.2)`,
#' give a weighted score instead. Each measure is scaled from 0 (worst of the crossings)
#' to 1 (best) before weighting, as in LOCASIN (Teschemacher and others, 2020).
#'
#' @inheritParams dam_model
#' @inheritParams embankment
#' @param volume Volume to hold at every site, or the smallest and largest acceptable
#'   volume.
#' @param unit Unit of `volume`, see [convert_units()].
#' @param runoff Depth of runoff to hold from the whole drainage area of each
#'   site, instead of `volume`.
#' @param runoff_unit Unit of `runoff`, such as `"mm"` or `"in"`.
#' @param max_length Longest dam at the water level, in map units.
#' @param max_depth_m Greatest water depth at the dam, in metres.
#' @param min_catchment_m2,max_catchment_m2 Range of drainage areas to search. The
#'   smallest defaults to 2% of the largest drainage area in `dem`.
#' @param spacing Distance between crossings along a stream, in map units. The
#'   default is a tenth of `max_length`, but at least three cells.
#' @param angles Directions to try, in degrees from square to the stream.
#' @param within Optional polygons. Dams must cross the stream inside them.
#' @param avoid Optional polygons that must stay dry.
#' @param land Optional raster of classes, or polygon layer, such as land use.
#' @param land_field Column of a polygon `land` layer that holds the classes.
#' @param land_limits Named numbers: the largest area of a class that may be flooded, in
#'   square metres, for example `c(settlement = 0, road = 500)`.
#' @param suited,unsuited Classes of `land` that favour or count against a site.
#' @param rank_by What makes a site good. See the section on ranking.
#' @param n Number of sites to return.
#' @param separation Smallest distance between returned sites, in map units. The
#'   default is half of `max_length`.
#' @param overlap Whether reservoirs of returned sites may overlap. Use `FALSE` for a set
#'   that could all be built.
#' @param flow Optional result of [flow_network()] for the same terrain.
#' @param coarse_cells Grids larger than this are screened on a coarser copy.
#' @param progress Function called with a number from 0 to 1 as work proceeds.
#' @return An object of class `dam_sites` with these elements:
#' * `table`: one row per site, best first. `catchment_m2` is the drainage area,
#'   `complete` tells whether it lies fully inside `dem`, `runoff_mm` is storage
#'   spread over it, and `nondominated` marks sites that no other listed site beats on
#'   depth, length and flooded area together.
#' * `dams`: the same as lines, as a [terra::SpatVector].
#' * `upstream`: a point on the upstream side of each dam.
#' * `crossings`: every crossing that was evaluated, with its `status`: `"selected"`,
#'   `"meets criteria"` or the reason it was turned down.
#'
#' Use [site_model()] to open a site as a [dam_model()].
#' @references
#' Teschemacher, S., Bittner, D. and Disse, M. (2020). Automated location detection of
#' retention and detention basins for water management. *Water*, 12(5), 1491.
#' \doi{10.3390/w12051491}
#'
#' Delaney, R.G., Blackburn, G.A., Whyatt, J.D. and Folkard, A.M. (2022). SiteFinder: A
#' geospatial scoping tool to assist the siting of external water harvesting structures.
#' *Agricultural Water Management*, 272, 107836. \doi{10.1016/j.agwat.2022.107836}
#' @examples
#' v <- example_valley()
#' s <- find_dam_sites(v$dem, volume = 150000, max_length = 300, n = 3,
#'                     spacing = 100, angles = c(-20, 0, 20))
#' s
#' table(s$crossings$status)
#' site_model(s, 1)
#' @export
find_dam_sites <- function(dem, volume = NULL, unit = "m3", runoff = NULL,
                           runoff_unit = "mm", max_length, max_depth_m = 50,
                           min_catchment_m2 = NULL, max_catchment_m2 = Inf, spacing = NULL,
                           angles = seq(-45, 45, by = 15), within = NULL, avoid = NULL,
                           land = NULL, land_field = NULL, land_limits = NULL,
                           suited = NULL, unsuited = NULL, rank_by = "storage_ratio",
                           design = dam_design(), n = 10, separation = NULL, overlap = TRUE,
                           z_unit = "m", culverts = NULL, flow = NULL,
                           coarse_cells = 3e5, max_cells = 2e7, progress = NULL) {
  r <- .read_dem(dem, max_cells)
  if (is.null(volume) == is.null(runoff))
    stop("Give either `volume` or `runoff`.", call. = FALSE)
  if (is.null(runoff)) {
    .check_number(volume, "volume", scalar = FALSE)
    if (length(volume) > 2L) stop("`volume` must be one number or a range.", call. = FALSE)
    fixed <- range(volume) * .unit_size(unit, "volume")
  } else {
    .check_number(runoff, "runoff")
    per_m2 <- runoff * .unit_size(runoff_unit, "length")
  }
  .check_number(max_length, "max_length")
  .check_number(max_depth_m, "max_depth_m")
  .check_number(n, "n")
  .check_design(design)
  design <- .floating(design)
  if (length(max_catchment_m2) != 1L || is.na(max_catchment_m2) || max_catchment_m2 <= 0)
    stop("`max_catchment_m2` must be one positive number.", call. = FALSE)
  measures <- c("storage_ratio", "fill_m3", "storage_m3", "depth_m", "length_m", "face_m2",
                "area_m2", "mean_depth_m", if (!is.null(land)) c("suited_share", "unsuited_share"))
  by <- if (is.numeric(rank_by)) names(rank_by) else rank_by
  if (!length(by) || !all(by %in% measures))
    stop("`rank_by` must use: ", paste(measures, collapse = ", "), ".", call. = FALSE)
  if (is.numeric(rank_by)) .check_number(rank_by, "rank_by", scalar = FALSE)
  if (is.null(land) && !(is.null(land_limits) && is.null(suited) && is.null(unsuited)))
    stop("`land_limits`, `suited` and `unsuited` need a `land` layer.", call. = FALSE)
  if (is.null(separation)) separation <- max_length / 2
  .check_number(separation, "separation", zero = TRUE)
  tell <- if (is.null(progress)) function(x) NULL else progress
  scale <- terra::linearUnits(r)
  z <- terra::values(r, mat = FALSE) * .z_factor(z_unit)
  gates <- .as_gates(culverts, r, z)
  tell(0.02)

  # Screening grid.
  k <- ceiling(sqrt(terra::ncell(r) / coarse_cells))
  if (max_length / (k * max(terra::res(r))) < 8)
    k <- max(1, floor(max_length / 8 / max(terra::res(r))))
  if (k > 1) {
    d <- terra::rast(r)
    terra::values(d) <- z
    d <- terra::aggregate(d, k, fun = "mean", na.rm = TRUE)
    zc <- terra::values(d, mat = FALSE)
    gc <- NULL
    if (length(gates)) {
      ends <- terra::xyFromCell(r, c(t(gates)))
      odd <- seq(1, nrow(ends), 2)
      gc <- .as_gates(cbind(ends[odd, , drop = FALSE], ends[odd + 1, , drop = FALSE]), d, zc)
    }
    net <- .network(d, zc, gc, "native", "fill", NULL)
  } else {
    d <- terra::rast(r)
    zc <- z
    gc <- gates
    net <- if (is.null(flow)) .network(r, z, gates, "native", "fill", NULL) else flow
    if (!inherits(net, "flow_network") ||
        !isTRUE(terra::compareGeom(net$area_m2, r, stopOnError = FALSE)))
      stop("`flow` must come from flow_network() for the same `dem`.", call. = FALSE)
  }
  tell(0.15)
  drains <- terra::values(net$area_m2, mat = FALSE)
  if (is.null(min_catchment_m2)) min_catchment_m2 <- 0.02 * max(drains, na.rm = TRUE)
  .check_number(min_catchment_m2, "min_catchment_m2")
  cell <- max(terra::res(d))
  if (is.null(spacing)) spacing <- max(max_length / 10, 3 * cell)
  .check_number(spacing, "spacing")

  # Crossings, starting from the largest stream.
  mask_of <- function(p, grid, touches) {
    if (inherits(p, c("sf", "sfc"))) p <- terra::vect(p)
    if (!inherits(p, "SpatVector") || terra::geomtype(p) != "polygons")
      stop("`within` and `avoid` must be polygon layers.", call. = FALSE)
    if (nzchar(terra::crs(p)) && !terra::same.crs(p, grid)) p <- terra::project(p, terra::crs(grid))
    !is.na(terra::values(terra::rasterize(p, grid, touches = touches), mat = FALSE))
  }
  stream <- which(drains >= min_catchment_m2 & drains <= max_catchment_m2 & !net$edge)
  if (!is.null(within)) stream <- stream[mask_of(within, d, FALSE)[stream]]
  stream <- stream[order(drains[stream], decreasing = TRUE)]
  xy <- terra::xyFromCell(d, stream)
  points <- .thin(xy, spacing)
  if (!length(points))
    stop("No stream here has a drainage area of ", signif(min_catchment_m2, 3), " m2",
         if (is.finite(max_catchment_m2)) paste(" to", signif(max_catchment_m2, 3), "m2") else
           " or more", ".", call. = FALSE)
  stream <- stream[points]
  xy <- xy[points, , drop = FALSE]

  # Stream direction from a few cells above to a few below.
  main <- integer(length(drains))
  o <- which(!is.na(net$to) & net$to > 0L)
  o <- o[order(drains[o])]
  main[net$to[o]] <- o
  walk <- function(i, step, m) {
    for (q in seq_len(m)) {
      j <- step[i]
      if (is.na(j) || j == 0L) break
      i <- j
    }
    i
  }
  m <- max(3L, round(max_length / cell / 10))
  above <- vapply(stream, walk, 0, step = main, m = m)
  below <- vapply(stream, walk, 0, step = net$to, m = m)
  along <- terra::xyFromCell(d, below) - terra::xyFromCell(d, above)

  need <- if (is.null(runoff)) matrix(fixed, length(stream), 2, byrow = TRUE) else
    matrix(per_m2 * drains[stream], length(stream), 2)
  rules <- function(grid) {
    out <- list(max_depth_m = max_depth_m, design = design, rank_by = rank_by,
                dry = if (!is.null(avoid)) mask_of(avoid, grid, TRUE))
    if (!is.null(land)) {
      out$land <- .land_on(land, grid, land_field)
      asked <- c(names(land_limits), suited, unsuited)
      if (!is.null(land_limits) && (is.null(names(land_limits)) || !is.numeric(land_limits)))
        stop("`land_limits` must be numbers named after classes of `land`.", call. = FALSE)
      miss <- setdiff(asked, levels(out$land))
      # A small class can vanish from the coarse grid, so only the full grid decides.
      if (length(miss) && terra::ncell(grid) == terra::ncell(r))
        stop("`land` has no class called ", paste0("\"", miss, "\"", collapse = ", "), ".",
             call. = FALSE)
      levels(out$land) <- c(levels(out$land), miss)
      out$limits <- land_limits
      out$suited <- suited
      out$unsuited <- unsuited
    }
    out
  }
  tries <- min(3L, length(angles))
  solve <- function(i, r, z, gates, xy, along, angles, rule) {
    if (sum(along^2) == 0) return("no closure within the length limit")
    cand <- .try_angles(r, z, xy, along, angles, max_length, max_depth_m)
    if (is.null(cand)) return("no closure within the length limit")
    unit <- along / sqrt(sum(along^2))
    best <- NULL
    why <- NULL
    for (c0 in utils::head(cand, tries)) {
      up <- xy - unit * 3 * max(terra::res(r))
      s <- .solve_site(r, z, xy, c0, up, need[i, ], gates, rule)
      if (is.character(s)) {
        if (is.null(why)) why <- s
        next
      }
      if (is.null(best) || s$row$storage_ratio > best$row$storage_ratio) best <- s
    }
    if (is.null(best)) why else best
  }
  if (k > 1 && !is.null(land)) rules(r)
  rule <- rules(d)
  first <- lapply(seq_along(stream), function(i) {
    if (i %% 10 == 0) tell(0.15 + 0.55 * i / length(stream))
    solve(i, d, zc, gc, xy[i, ], along[i, ], angles, rule)
  })
  failed <- vapply(first, is.character, NA)
  done <- which(!failed)
  crossings <- data.frame(x = xy[, 1], y = xy[, 2], catchment_m2 = drains[stream],
                          status = "meets criteria")
  crossings$status[failed] <- unlist(first[failed])
  empty <- structure(list(table = NULL, dams = NULL, crossings = crossings, dem = r,
                          z_unit = z_unit, culverts = culverts, design = design),
                     class = "dam_sites")
  if (!length(done)) {
    warning("No crossing meets the storage requirement within these limits.", call. = FALSE)
    return(empty)
  }
  tab <- do.call(rbind, lapply(first[done], `[[`, "row"))
  o <- .rank_sites(tab, rank_by)$order
  want <- if (k > 1) ceiling(1.5 * n) else n
  pick <- o[.thin(as.matrix(tab[o, c("x", "y")]), separation)]
  # Leave out reservoirs that share ground with one already chosen.
  apart <- function(cells, limit) {
    used <- logical(max(unlist(cells), 1L))
    keep <- integer()
    for (q in seq_along(cells)) {
      if (length(keep) >= limit) break
      if (any(used[cells[[q]]])) next
      used[cells[[q]]] <- TRUE
      keep <- c(keep, q)
    }
    keep
  }
  if (!overlap) pick <- pick[apart(lapply(first[done[pick]], `[[`, "cells"), want)]
  pick <- utils::head(pick, want)

  # Solve the best again on the full grid, starting from the lowest ground near
  # each crossing and turning the dam by smaller steps.
  fine <- if (length(angles) > 1) min(diff(sort(unique(angles)))) / 2 else 0
  if (k > 1) rule <- rules(r)
  final <- lapply(seq_along(pick), function(q) {
    tell(0.7 + 0.28 * q / length(pick))
    i <- done[pick[q]]
    s <- first[[i]]
    at <- s$xy
    if (k > 1) {
      t <- seq(-cell, cell, by = min(terra::res(r)) / 2)
      p <- cbind(at[1] + s$dir[1] * t, at[2] + s$dir[2] * t)
      at <- p[which.min(z[terra::cellFromXY(r, p)]), ]
    }
    flat <- c(s$dir[2], -s$dir[1])
    if (sum(flat * along[i, ]) < 0) flat <- -flat
    b <- solve(i, r, z, gates, at, flat, unique(c(0, -fine, fine)), rule)
    if (is.character(b)) return(NULL)
    # Replace the quick estimate by the embankment on real ground.
    side <- .beside(b$dam, matrix(b$up, 1))$side
    f <- .fill_volume(r, z, b$dam, side, b$row$level_m, design, points = 3e5)
    b$row$fill_m3 <- f$fill_m3
    b$row$storage_ratio <- max(0, b$row$storage_m3 - f$displaced_m3) / f$fill_m3
    b$row$catchment_m2 <- drains[stream[i]]
    b$row$runoff_mm <- 1000 * b$row$storage_m3 / b$row$catchment_m2
    b$row$complete <- !net$cut[stream[i]]
    c(b, list(i = i))
  })
  final <- Filter(Negate(is.null), final)
  tell(1)
  if (!length(final)) {
    warning("The best crossings do not meet the requirement on the full grid. Try a longer ",
            "or deeper limit.", call. = FALSE)
    return(empty)
  }
  tab <- do.call(rbind, lapply(final, `[[`, "row"))
  o <- .rank_sites(tab, rank_by)
  tab$score <- o$score
  o <- o$order
  if (!overlap) o <- o[apart(lapply(final[o], `[[`, "cells"), n)]
  o <- utils::head(o, n)
  tab <- tab[o, ]
  final <- final[o]
  tab$nondominated <- .not_beaten(as.matrix(tab[c("depth_m", "length_m", "area_m2")]))
  tab <- cbind(rank = seq_len(nrow(tab)), tab)
  rownames(tab) <- NULL
  crossings$status[vapply(final, `[[`, 0L, "i")] <- "selected"
  line <- do.call(rbind, lapply(seq_along(final), function(q) cbind(q, 1, final[[q]]$dam)))
  structure(list(table = tab,
                 dams = terra::vect(unname(line), type = "lines", atts = tab, crs = terra::crs(r)),
                 upstream = do.call(rbind, lapply(final, `[[`, "up")),
                 crossings = crossings, dem = r, z_unit = z_unit, culverts = culverts,
                 design = design),
            class = "dam_sites")
}

# Keep points that are at least `gap` from every point already kept, in order.
.thin <- function(xy, gap) {
  if (gap <= 0) return(seq_len(nrow(xy)))
  n <- nrow(xy)
  left <- rep(TRUE, n)
  keep <- integer()
  for (i in seq_len(n)) {
    if (!left[i]) next
    keep <- c(keep, i)
    left[left] <- (xy[left, 1] - xy[i, 1])^2 + (xy[left, 2] - xy[i, 2])^2 >= gap^2
  }
  keep
}

#' Open a ranked site as a dam model
#'
#' @param sites Result of [find_dam_sites()].
#' @param rank Position in the ranking.
#' @return A [dam_model()] whose dam reaches above the water level by the design freeboard
#'   or a tenth of the depth, whichever is more, where the terrain allows.
#' @examples
#' v <- example_valley()
#' s <- find_dam_sites(v$dem, volume = 150000, max_length = 300, n = 2,
#'                     spacing = 100, angles = 0)
#' m <- site_model(s, 1)
#' stage_for_volume(m, 150000)
#' @export
site_model <- function(sites, rank = 1) {
  if (!inherits(sites, "dam_sites"))
    stop("`sites` must come from find_dam_sites().", call. = FALSE)
  if (is.null(sites$table)) stop("No site met the criteria.", call. = FALSE)
  if (length(rank) != 1L || !rank %in% sites$table$rank)
    stop("`rank` must be from 1 to ", nrow(sites$table), ".", call. = FALSE)
  dam_model(sites$dem, sites$dams[rank], sites$upstream[rank, ], z_unit = sites$z_unit,
            culverts = sites$culverts, max_cells = Inf)
}

#' @export
print.dam_sites <- function(x, ...) {
  cat("<dam_sites> ", if (is.null(x$table)) "no site meets the criteria" else
    paste(nrow(x$table), if (nrow(x$table) == 1) "site" else "sites", "selected"), " from ",
    nrow(x$crossings), " crossings evaluated\n", sep = "")
  if (!is.null(x$table)) {
    t <- x$table[intersect(c("rank", "storage_m3", "depth_m", "length_m", "area_m2", "fill_m3",
                             "storage_ratio", "score", "nondominated"), names(x$table))]
    for (n in names(t)) if (is.double(t[[n]]))
      t[[n]] <- if (n == "score") round(t[[n]], 3) else if (grepl("_m[23]$", n)) round(t[[n]]) else
        round(t[[n]], 1)
    print(t, row.names = FALSE)
  }
  invisible(x)
}

#' Map ranked sites
#'
#' @param x Result of [find_dam_sites()].
#' @param type `"sites"` for the ranked sites, or `"crossings"` for every crossing that was
#'   evaluated, coloured by outcome.
#' @param title Whether to draw a title.
#' @param units `"metric"` or `"us"`, for contours and the scale bar.
#' @param ... Not used.
#' @return `x`, invisibly.
#' @examples
#' v <- example_valley()
#' s <- find_dam_sites(v$dem, volume = 150000, max_length = 300, n = 3,
#'                     spacing = 100, angles = 0)
#' plot(s)
#' plot(s, "crossings")
#' @export
plot.dam_sites <- function(x, type = c("sites", "crossings"), title = TRUE,
                           units = c("metric", "us"), ...) {
  type <- match.arg(type)
  more <- list(...)
  us <- match.arg(units) == "us"
  .plot_terrain(x$dem, .z_factor(x$z_unit) / (if (us) 0.3048 else 1),
                if (title) if (type == "sites") "Ranked dam sites" else "Screening outcome by crossing",
                edge = if (is.null(more$edge)) 0.8 else more$edge)
  if (type == "crossings") {
    s <- x$crossings$status
    all <- c("selected", "meets criteria", sort(setdiff(unique(s), c("selected", "meets criteria"))))
    all <- all[all %in% s]
    look <- list(pch = c(19, 21, 4, 3, 2, 6, 8), col = c(.ink$dam, .ink$water, rep("#64737B", 5)))
    i <- match(s, all)
    first <- c("selected", "meets criteria") %in% all
    k <- c(which(first), 2L + seq_len(length(all) - sum(first)))
    graphics::points(x$crossings$x, x$crossings$y, pch = look$pch[k][i], col = look$col[k][i],
                     bg = "white", cex = 1.1, lwd = 1.5)
    graphics::legend("topleft", all, pch = look$pch[k], col = look$col[k], pt.bg = "white",
                     pt.lwd = 1.5, bg = "#FFFFFFE6", box.col = .ink$line, cex = 0.75, inset = 0.01)
  } else if (!is.null(x$table)) {
    terra::lines(x$dams, col = "white", lwd = 6)
    terra::lines(x$dams, col = .ink$dam, lwd = 3)
    p <- as.matrix(x$table[c("x", "y")])
    graphics::points(p, pch = 21, bg = "white", col = .ink$dam, cex = 2.6, lwd = 1.5)
    graphics::text(p, labels = x$table$rank, cex = 0.75, font = 2)
  }
  .plot_scale(x$dem, us)
  invisible(x)
}
