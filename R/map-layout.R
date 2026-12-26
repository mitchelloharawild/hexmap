# Lays out each group as a compact block of hexagons, in the style of hand
# drawn election maps. Each group (on each landmass) is treated as a circle
# with the area of its hexagons. The circles are arranged so that each pair of
# neighbouring groups keeps its direction from the original map while just
# touching (weighted by the length of their shared border), and are then
# packed together without overlapping. The hexagons nearest the circles are used,
# filling the gaps between them, and split between groups by their distance
# to each group's centre, with one hexagon for each region.
#
# `anchor` (see anchor_levels()) optionally replaces the centroids of some
# outermost groups when finding the direction between groups, to adjust the
# layout. Anchors of inner groups move the positions of their regions within
# their outer group's block, so that nest_tiles() then gives the inner group
# the hexagons on that side of the block.
#
# Returns the hexagons and the hexagon of each region.
#' @importFrom sf st_area st_as_sfc st_bbox st_centroid st_coordinates st_crs
#' @importFrom sf st_make_grid st_point_on_surface st_union
compact_tiles <- function(geometry, group, region_land, cellsize, anchor = NULL,
                          spacing = 1) {
  hex_area <- sqrt(3) / 2 * cellsize^2
  point <- st_coordinates(st_point_on_surface(geometry))

  # The pieces of each group on each landmass
  piece <- interaction(as.integer(factor(group, exclude = NULL)), region_land,
                       drop = TRUE)
  region_piece <- as.integer(piece)
  first <- match(seq_len(nlevels(piece)), region_piece)
  piece_group <- group[first]
  piece_land <- region_land[first]
  shape <- do.call(c, lapply(split(geometry, piece), st_union))
  size <- tabulate(region_piece)
  radius <- sqrt(size * hex_area / pi)
  centroid <- st_coordinates(st_centroid(shape))[, 1:2, drop = FALSE]
  if (!is.null(anchor)) {
    at <- anchor[[1]]$xy[first, , drop = FALSE]
    pinned <- !is.na(at[, 1])
    centroid[pinned, ] <- at[pinned, ]
    for (level in anchor[-1]) {
      point <- move_to_anchor(point, rep(1, nrow(point)), level$key, level$xy,
                              region_land)
    }
  }

  # Arrange the circles, keeping the circles of different landmasses spacing
  # hexagons apart (beyond the hexagon that circles can spill into)
  same_land <- outer(piece_land, piece_land, "==")
  border <- shared_border(shape, cellsize / 10) * same_land
  distance <- outer(radius, radius, "+") + ifelse(same_land, 0, (spacing + 1) * cellsize)
  centre <- arrange_circles(centroid, distance, border / max(border, 1) + 0.05)
  centre <- spread_circles(centre, distance)

  # Each region's position within its piece, scaled to the piece's circle
  scale <- sqrt(size * hex_area / as.numeric(st_area(shape)))
  layout <- centre[region_piece, , drop = FALSE] +
    (point - centroid[region_piece, , drop = FALSE]) * scale[region_piece]

  # A lattice of hexagons covering the circles
  margin <- max(radius) + (2 + spacing) * cellsize
  bbox <- st_bbox(c(xmin = min(centre[, 1]) - margin, ymin = min(centre[, 2]) - margin,
                    xmax = max(centre[, 1]) + margin, ymax = max(centre[, 2]) + margin),
                  crs = st_crs(geometry))
  lattice <- st_make_grid(st_as_sfc(bbox), cellsize = cellsize, square = FALSE)
  to <- st_coordinates(st_centroid(lattice))
  adjacent <- hex_adjacency(st_centroid(lattice), cellsize)

  # Fill each landmass in turn, never using hexagons within spacing hexagons
  # of another landmass
  index <- integer(length(geometry))
  taken <- rep(FALSE, length(lattice))
  for (land in order(-tabulate(region_land))) {
    i <- which(region_land == land)
    if (!length(i)) next
    blocked <- near_tiles(taken, adjacent, spacing)

    # Use the hexagons nearest the landmass's circles, filling gaps between them
    # (a soft minimum of the distance outside each circle)
    p <- unique(region_piece[i])
    outside <- sqrt(outer(to[, 1], centre[p, 1], "-")^2 +
                    outer(to[, 2], centre[p, 2], "-")^2) -
      rep(radius[p], each = nrow(to))
    outside <- -log(rowSums(exp(-outside / cellsize)))
    outside[blocked] <- Inf
    j <- order(outside)[seq_along(i)]

    # Split the hexagons between groups, nearest to each group's centre
    cost <- squared_distance(to[j, , drop = FALSE], centre[p, , drop = FALSE])
    tile_group <- p[split_tiles(cost, size[p])]

    # Make each group's hexagons contiguous, then allocate them to regions
    tile_group <- contiguous_groups(tile_group, lapply(adjacent[j], function(k) {
      k <- match(k, j)
      k[!is.na(k)]
    }))
    if (!attr(tile_group, "contiguous")) {
      warning("Could not make the tiles of every group contiguous.", call. = FALSE)
    }
    for (g in p) {
      ig <- i[region_piece[i] == g]
      jg <- j[tile_group == g]
      index[ig] <- jg[solve_assignment(layout[ig, , drop = FALSE], to[jg, , drop = FALSE])]
    }
    taken[j] <- TRUE
  }
  list(tile = lattice, index = index)
}

# The length of the border shared by each pair of shapes, within a tolerance
#' @importFrom sf st_boundary st_buffer st_intersection st_intersects st_length
shared_border <- function(shape, tolerance) {
  n <- length(shape)
  boundary <- st_boundary(shape)
  near <- st_buffer(shape, tolerance)
  border <- matrix(0, n, n)
  # Only shapes within the tolerance of each other can share a border
  candidate <- st_intersects(near, near)
  for (a in seq_len(n)) for (b in candidate[[a]]) {
    if (a == b) next
    border[a, b] <- sum(as.numeric(st_length(st_intersection(boundary[a], near[b]))))
  }
  (border + t(border)) / 2
}

# Places circles so that the offset between each pair is as close as possible
# (in weighted least squares) to the direction between their original
# positions with the given distance, keeping the mean position unchanged.
arrange_circles <- function(xy, distance, weight) {
  n <- nrow(xy)
  if (n == 1) return(xy)
  dx <- outer(xy[, 1], xy[, 1], "-")
  dy <- outer(xy[, 2], xy[, 2], "-")
  d <- pmax(sqrt(dx^2 + dy^2), 1e-9)
  diag(weight) <- 0
  # Minimise sum(weight * |(p_i - p_j) - target_ij|^2) over positions p
  laplacian <- diag(rowSums(weight)) - weight
  target_x <- rowSums(weight * dx / d * distance)
  target_y <- rowSums(weight * dy / d * distance)
  # The mean position is fixed to remove the free translation
  system <- rbind(cbind(laplacian, 1), c(rep(1, n), 0))
  solve_xy <- function(target, mean) solve(system, c(target, n * mean))[seq_len(n)]
  cbind(solve_xy(target_x, mean(xy[, 1])), solve_xy(target_y, mean(xy[, 2])))
}

# Packs circles together by pulling them towards their (area weighted) centre,
# while moving them apart until each pair is at least the given distance apart
spread_circles <- function(xy, distance, iterations = 200) {
  radius <- diag(distance) / 2
  share <- outer(radius, radius, function(a, b) b / (a + b))
  diag(distance) <- 0
  for (iter in seq_len(iterations)) {
    middle <- colSums(xy * radius^2) / sum(radius^2)
    xy <- xy + (rep(middle, each = nrow(xy)) - xy) * 0.02
    for (pass in 1:5) {
      dx <- outer(xy[, 1], xy[, 1], "-")
      dy <- outer(xy[, 2], xy[, 2], "-")
      d <- pmax(sqrt(dx^2 + dy^2), 1e-9)
      # Smaller circles move more than larger ones
      step <- pmax(distance - d, 0) * share / d
      xy <- xy + cbind(rowSums(step * dx), rowSums(step * dy))
    }
  }
  xy
}
