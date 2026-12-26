# Priority flood from the lowest upstream cell on the dam face. Each cell gets
# the lowest water level at which it joins the pool, moving between cells that
# share an edge. Order of processing makes the level final when a cell enters
# the queue. The search stops at the first level where water could leave:
# round the end of the dam, over the edge of the data, or into a gap in it.
#
# `gates` pairs cells joined by a culvert. Water enters the far end once it is
# above the ground at both ends, so the entry level still depends only on the
# receiving cell and the path so far. `enough` stops the search early, once this
# much water (depth times cells) has been stored.
.pool_flood <- function(z, nc, seed, links, cap, gates = NULL, enough = Inf) {
  n <- length(z)
  seen <- !is.finite(z)
  face <- integer(n)
  face[links[, 2]] <- 1L
  face[links[, 1]] <- 2L
  blocked <- split(links[, 2], links[, 1])
  gated <- length(gates) > 0L
  if (gated) {
    gate <- split(c(gates[, 2], gates[, 1]), c(gates[, 1], gates[, 2]))
    is_gate <- logical(n)
    is_gate[as.integer(names(gate))] <- TRUE
  }
  base <- z[seed]
  held <- 0
  offsets <- c(-nc, -1L, 1L, nc)
  cells <- integer(n)
  level <- numeric(n)
  heap <- integer(n)
  cost <- numeric(n)
  heap[1] <- seed
  cost[1] <- z[seed]
  seen[seed] <- TRUE
  size <- 1L
  count <- 0L
  reason <- "lower dam end"
  while (size > 0L) {
    id <- heap[1]
    h <- cost[1]
    if (h >= cap) break
    if ((h - base) * count - held >= enough) {
      reason <- "enough"
      cap <- h
      break
    }
    if (face[id] == 1L) {
      reason <- "bypass around dam"
      cap <- h
      break
    }
    if (id <= nc || id > n - nc || id %% nc < 2L) {
      reason <- "edge of DEM"
      cap <- h
      break
    }
    nb <- id + offsets
    if (face[id] == 2L) nb <- nb[!nb %in% blocked[[as.character(id)]]]
    if (any(!is.finite(z[nb]))) {
      reason <- "gap in DEM"
      cap <- h
      break
    }
    if (gated && is_gate[id]) nb <- c(nb, gate[[as.character(id)]])
    count <- count + 1L
    held <- held + z[id] - base
    cells[count] <- id
    level[count] <- h
    last <- heap[size]
    val <- cost[size]
    size <- size - 1L
    p <- 1L
    while (2L * p <= size) {
      q <- 2L * p
      if (q < size && cost[q + 1L] < cost[q]) q <- q + 1L
      if (val <= cost[q]) break
      heap[p] <- heap[q]
      cost[p] <- cost[q]
      p <- q
    }
    heap[p] <- last
    cost[p] <- val
    for (j in nb[!seen[nb]]) {
      seen[j] <- TRUE
      val <- max(h, z[j])
      if (val >= cap) next
      size <- size + 1L
      p <- size
      while (p > 1L) {
        q <- p %/% 2L
        if (cost[q] <= val) break
        heap[p] <- heap[q]
        cost[p] <- cost[q]
        p <- q
      }
      heap[p] <- j
      cost[p] <- val
    }
  }
  keep <- which(level[seq_len(count)] < cap)
  if (!length(keep)) return(NULL)
  list(cell = cells[keep], level = level[keep], limit = cap, reason = reason)
}
