# Moves the borders between groups so that groups touch where they share a
# border on the map, and don't touch where they don't (see anneal_borders()).
# The hexagons are unchanged, and the pieces of each group (on each landmass)
# swap hexagons in pairs across their borders. Regions of pieces that change
# are then reallocated to their piece's hexagons, nearest to the points the
# layout allocated them from (point, in the coordinates of the tiles), or else
# to the hexagons they had. With a border weight, the regions of every piece
# are reallocated, also keeping their distances to borders (see border_cost())
# on the map warped by warp. With parent (the outer group of each region),
# pieces only swap hexagons with pieces of the same outer group, so that the
# hexagons of each outer group are kept.
#
# Returns the tile of each region.
#' @importFrom sf st_centroid st_coordinates st_union
repair_groups <- function(tile, geometry, group, region_land, cellsize,
                          iterations = 30 * length(tile), border = 0,
                          weight = repair_weight(), point = NULL, warp = NULL,
                          parent = NULL) {
  piece <- as.integer(interaction(as.integer(factor(group, exclude = NULL)),
                                  region_land, drop = TRUE))
  n_piece <- max(piece)
  if (n_piece < 2 && border == 0) return(tile)
  centre <- st_centroid(tile)
  xy <- st_coordinates(centre) / cellsize
  adjacent <- hex_adjacency(centre, cellsize)

  best <- piece
  if (n_piece > 1 && iterations > 0) {
    # The pieces that share a border on the map
    shape <- do.call(c, lapply(split(geometry, piece), st_union))
    shape <- simplify_polygons(shape, cellsize / 10)
    first <- match(seq_len(n_piece), piece)
    same_land <- outer(region_land[first], region_land[first], "==")
    neighbour <- shared_border(shape, cellsize / 10) > 0 & same_land
    # Pieces that may swap hexagons: those of the same outer group and landmass
    if (is.null(parent)) parent <- rep(1L, length(piece))
    swappable <- outer(parent[first], parent[first], "==") & same_land
    # Anneal the hexagons in order of position, so that the result doesn't
    # depend on the order of the regions (which inner groups change)
    o <- order(xy[, 1], xy[, 2])
    best[o] <- anneal_borders(piece[o], lapply(adjacent[o], match, o), xy[o, , drop = FALSE],
                              neighbour, iterations, weight, swappable = swappable)
  }

  # Reallocate the regions of the pieces that changed. Reallocating from the
  # hexagons they had would compound how far they moved from their points.
  from <- if (is.null(point)) xy else point / cellsize
  changed <- unique(c(piece[best != piece], best[best != piece]))
  if (border > 0) {
    extra <- border_cost(geometry, group, region_land, best, piece, xy, adjacent,
                         cellsize, warp)
    changed <- seq_len(n_piece)
  }
  original <- tile
  for (p in changed) {
    i <- which(piece == p)
    j <- which(best == p)
    cost <- squared_distance(from[i, , drop = FALSE], xy[j, , drop = FALSE])
    if (border > 0) cost <- cost + border * extra(i, j)
    tile[i] <- original[j][as.integer(clue::solve_LSAP(cost))]
  }
  tile
}

# The weights of the cost minimised by anneal_borders(): the arguments
# `contact`, `compactness` and `position` of every layout
repair_weight <- function(contact = 20, compactness = 1, position = 0.3) {
  c(contact = contact, compactness = compactness, position = position)
}

# Swaps hexagons in pairs across the borders between pieces (by simulated
# annealing), so that pieces touch where they are neighbours (on the map) and
# don't touch where they aren't. label is the piece of each hexagon, adjacent
# the neighbouring hexagons of each, and xy their centres in hexagon widths.
# Each swap gives a hexagon on a border to the piece across it, and takes
# back a hexagon of that piece that touches the first piece, so the number of
# hexagons of each piece is kept, and swaps that split a piece into more parts
# are refused. Only pieces that are swappable (a matrix) swap hexagons.
#
# The cost minimised is the contacts that are wrong, weighted by contact, plus
# the cost of the arrangement. Pieces that touch but shouldn't count once, and
# again (halved) for each hexagon edge between them, so that contacts can be
# undone gradually; missing contacts count by how far apart the pieces are.
# The arrangement keeps the pieces as the layout drew them: by default, the
# number of hexagon edges between pieces (weighted by compactness, to keep
# the pieces compact), plus the size of each piece times the squared distance
# its centre moves (weighted by position, to keep the pieces in place). A
# layout can instead give the cost of each hexagon for each piece (cost, a
# matrix with a row for each hexagon and a column for each piece), which
# replaces both.
#
# Returns the piece of each hexagon in the arrangement with the lowest cost.
anneal_borders <- function(label, adjacent, xy, neighbour, iterations,
                           weight = repair_weight(), swappable = NULL, cost = NULL) {
  n_piece <- nrow(neighbour)
  if (is.null(swappable)) swappable <- matrix(TRUE, n_piece, n_piece)
  edge <- cbind(rep(seq_along(adjacent), lengths(adjacent)), unlist(adjacent))
  edge <- edge[edge[, 1] < edge[, 2], , drop = FALSE]
  # Nothing to do without pieces that touch and may swap hexagons
  a <- label[edge[, 1]]
  b <- label[edge[, 2]]
  if (iterations < 1 || !any(a != b & swappable[cbind(a, b)])) return(label)

  size <- tabulate(label, n_piece)
  start <- rowsum(xy, label) / size
  total <- function(label) {
    a <- label[edge[, 1]]
    b <- label[edge[, 2]]
    cut <- a != b
    touch <- matrix(FALSE, n_piece, n_piece)
    touch[cbind(c(a[cut], b[cut]), c(b[cut], a[cut]))] <- TRUE
    wrong <- sum(touch & !neighbour) / 2 + sum(cut & !neighbour[cbind(a, b)]) / 2
    for (p in which(neighbour & !touch & upper.tri(touch))) {
      pq <- arrayInd(p, dim(touch))
      from <- xy[label == pq[1], , drop = FALSE]
      to <- xy[label == pq[2], , drop = FALSE]
      wrong <- wrong + sqrt(min(outer(from[, 1], to[, 1], "-")^2 +
                                  outer(from[, 2], to[, 2], "-")^2))
    }
    arrangement <- if (is.null(cost)) {
      drift <- sum(size * rowSums((rowsum(xy, label) / size - start)^2))
      weight[["compactness"]] * sum(cut) + weight[["position"]] * drift
    } else {
      sum(cost[cbind(seq_along(label), label)])
    }
    weight[["contact"]] * wrong + arrangement
  }
  pieces <- function(label, p) max(0L, connected_components(adjacent, which(label == p)))

  # Random swaps, with R's random numbers (set.seed() makes them repeat). The
  # temperature falls linearly from 5 (in units of the cost) to near 0.
  current <- total(label)
  best <- label
  lowest <- current
  for (iter in seq_len(iterations)) {
    temperature <- 5 * (1 - iter / iterations) + 0.01
    # A hexagon on a border, and a hexagon across it that touches its piece
    i <- sample.int(length(label), 1)
    across <- adjacent[[i]][label[adjacent[[i]]] != label[i] &
                              swappable[label[adjacent[[i]]], label[i]]]
    if (!length(across)) next
    a <- label[i]
    b <- label[across[sample.int(length(across), 1)]]
    candidate <- which(label == b)
    candidate <- candidate[vapply(adjacent[candidate], function(k) any(label[k] == a),
                                  logical(1))]
    j <- candidate[sample.int(length(candidate), 1)]
    swapped <- label
    swapped[c(i, j)] <- c(b, a)
    if (pieces(swapped, a) > pieces(label, a) || pieces(swapped, b) > pieces(label, b)) next
    proposed <- total(swapped)
    if (proposed <= current || stats::runif(1) < exp((current - proposed) / temperature)) {
      label <- swapped
      current <- proposed
      if (current < lowest) {
        best <- label
        lowest <- current
      }
    }
  }
  best
}

# Returns a function giving the cost of placing regions i on hexagons j (the
# indices of the regions holding them, with hex_piece the piece of each), as
# the squared difference between how far each region is from each border and
# how far its hexagon is. The borders
# are the coast (the edge of the land, or of the hexagons) and each other
# group. Distances are measured from the region's polygon, so large regions
# touch more borders, in hexagon widths on the map warped by warp (if any),
# and are capped at cap widths, so only regions near a border are held to it.
#' @importFrom sf st_boundary st_distance st_union
border_cost <- function(geometry, group, region_land, hex_piece, piece, xy, adjacent,
                        cellsize, warp = NULL, cap = 3) {
  if (is.null(warp)) warp <- identity
  id <- as.integer(factor(group, exclude = NULL))
  union_by <- function(by) {
    shape <- do.call(c, lapply(split(geometry, by), st_union))
    warp(simplify_polygons(shape, cellsize / 10))
  }
  region <- warp(simplify_polygons(geometry, cellsize / 10))
  map <- matrix(as.numeric(st_distance(region, union_by(id))), length(id)) / cellsize
  map[cbind(seq_along(id), id)] <- NA
  coast <- st_boundary(union_by(region_land))
  land <- sort(unique(region_land))
  map <- cbind(map, as.numeric(st_distance(region, coast))[seq_along(id) +
    length(id) * (match(region_land, land) - 1)] / cellsize)

  # The same distances on the hexagons: from each hexagon to the nearest
  # hexagon of each group (0 if adjacent), and to the edge of the hexagons
  hex_group <- id[match(hex_piece, piece)]
  nearest <- function(to) {
    to <- xy[to, , drop = FALSE]
    vapply(seq_len(nrow(xy)), function(k) sqrt(min((to[, 1] - xy[k, 1])^2 + (to[, 2] - xy[k, 2])^2)),
           numeric(1))
  }
  hex <- vapply(seq_len(max(id)), function(g) pmax(nearest(which(hex_group == g)) - 1, 0),
                numeric(nrow(xy)))
  hex <- cbind(hex, nearest(which(lengths(adjacent) < 6)))

  map <- pmin(map, cap)
  hex <- pmin(hex, cap)
  function(i, j) {
    cost <- matrix(0, length(i), length(j))
    for (k in seq_len(ncol(map))) {
      m <- map[i, k]
      if (all(is.na(m)) || (all(m >= cap, na.rm = TRUE) && all(hex[j, k] >= cap))) next
      mismatch <- outer(m, hex[j, k], "-")^2
      mismatch[is.na(mismatch)] <- 0
      cost <- cost + mismatch
    }
    cost
  }
}
