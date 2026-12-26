# Spacing between hexagon centres such that n_tiles hexagons cover the land
#' @importFrom sf st_area st_union
hex_cellsize <- function(geometry, n_tiles) {
  hex_area <- as.numeric(st_area(st_union(geometry))) / n_tiles
  sqrt(2 * hex_area / sqrt(3))
}

# Groups the land into landmasses that are separated by more than island_gap
# hexagon widths. Only polygons that contain a region (or are large enough to
# hold a hexagon) form landmasses, so small islands don't act as stepping
# stones that join landmasses together.
#
# Returns the landmass geometries and the landmass of each region.
#' @importFrom sf st_area st_cast st_intersects st_is_within_distance
#' @importFrom sf st_nearest_feature st_point_on_surface st_union
landmasses <- function(geometry, cellsize, island_gap) {
  polygons <- st_cast(st_union(geometry), "POLYGON")
  points <- st_point_on_surface(geometry)
  where <- vapply(st_intersects(points, polygons),
                  function(i) if (length(i)) i[1] else NA_integer_, integer(1))
  where[is.na(where)] <- st_nearest_feature(points[is.na(where)], polygons)

  hex_area <- sqrt(3) / 2 * cellsize^2
  seed <- seq_along(polygons) %in% where |
    as.numeric(st_area(polygons)) >= hex_area
  near <- st_is_within_distance(polygons[seed], dist = island_gap * cellsize)
  id <- integer(length(polygons))
  id[seed] <- connected_components(near)

  geometry <- lapply(split(polygons[seed], id[seed]), st_union)
  list(geometry = do.call(c, geometry), landmass = id[where])
}

# Tiles each landmass with n[k] hexagons from a common hexagon lattice. Each
# landmass grows a contiguous set of hexagons, starting from the hexagon that
# overlaps it the most and repeatedly adding the neighbouring hexagon that
# overlaps it the most (or failing that, is nearest to it). Hexagons within
# spacing hexagons of another landmass's hexagons are never used, which
# keeps islands apart.
#
# Returns the hexagons and the landmass that each belongs to.
#' @importFrom sf st_area st_as_sfc st_bbox st_centroid st_distance
#' @importFrom sf st_intersection st_make_grid
landmass_grid <- function(land, n, cellsize, spacing = 1) {
  # Leave room around the land for landmasses with more tiles than area
  hex_area <- sqrt(3) / 2 * cellsize^2
  shortfall <- pmax(n - as.numeric(st_area(land)) / hex_area, 0)
  margin <- cellsize * (1 + spacing + sqrt(max(shortfall)))

  repeat {
    bbox <- st_bbox(land)
    bbox[] <- bbox + c(-1, -1, 1, 1) * margin
    lattice <- st_make_grid(st_as_sfc(bbox), cellsize = cellsize, square = FALSE)
    centre <- st_centroid(lattice)
    adjacent <- hex_adjacency(centre, cellsize)

    owner <- integer(length(lattice))
    for (k in order(n, decreasing = TRUE)) {
      if (n[k] == 0) next
      overlap <- numeric(length(lattice))
      inside <- st_intersection(lattice, land[k])
      overlap[attr(inside, "idx")[, 1]] <- as.numeric(st_area(inside))
      distance <- as.numeric(st_distance(centre, land[k]))

      blocked <- near_tiles(owner > 0, adjacent, spacing)
      tiles <- grow_tiles(n[k], order(-overlap, distance), adjacent, blocked)
      if (is.null(tiles)) break
      owner[tiles] <- k
    }
    if (sum(owner > 0) == sum(n)) break
    # The lattice was too small to fit every landmass, so enlarge it
    margin <- margin * 2
  }

  keep <- which(owner > 0)
  list(tile = lattice[keep], landmass = owner[keep])
}

# Greedily grows a contiguous set of n hexagons in order of priority
grow_tiles <- function(n, priority, adjacent, blocked) {
  rank <- integer(length(priority))
  rank[priority] <- seq_along(priority)
  rank[blocked] <- NA

  frontier <- rep(FALSE, length(rank))
  chosen <- integer(0)
  repeat {
    candidates <- if (length(chosen)) which(frontier) else seq_along(rank)
    if (all(is.na(rank[candidates]))) return(NULL)
    best <- candidates[which.min(rank[candidates])]
    chosen <- c(chosen, best)
    if (length(chosen) == n) return(chosen)
    rank[best] <- NA
    frontier[adjacent[[best]]] <- TRUE
  }
}

# The hexagons within the given number of steps of the chosen hexagons
# (including them), which other landmasses can't use so that at least that
# many empty hexagons separate them
near_tiles <- function(chosen, adjacent, steps) {
  for (step in seq_len(steps)) {
    chosen <- chosen | vapply(adjacent, function(i) any(chosen[i]), logical(1))
  }
  chosen
}

# Neighbouring hexagons have centres one cellsize apart. They are found from
# their coordinates rather than their positions in a lattice, so hexagons can be
# on different lattices.
#' @importFrom sf st_coordinates
hex_adjacency <- function(centre, cellsize) {
  if (!length(centre)) return(list())
  nearby_points(st_coordinates(centre), 1.2 * cellsize)
}

# Labels the connected components of a graph given as an adjacency list,
# optionally restricted to a subset of its nodes
connected_components <- function(adjacent, nodes = seq_along(adjacent)) {
  id <- integer(length(adjacent))
  id[-nodes] <- NA
  n <- 0L
  for (start in nodes) {
    if (id[start] != 0L) next
    n <- n + 1L
    id[start] <- n
    queue <- start
    while (length(queue)) {
      neighbours <- adjacent[[queue[1]]]
      neighbours <- neighbours[id[neighbours] %in% 0L]
      id[neighbours] <- n
      queue <- c(queue[-1], neighbours)
    }
  }
  id[nodes]
}

check_object <- function(object) {
  if (!inherits(object, c("sf", "sfc"))) {
    stop("`object` must be an sf object or a geometry column (sfc).", call. = FALSE)
  }
  if (NROW(object) == 0) {
    stop("`object` must contain at least one region.", call. = FALSE)
  }
}

#' @importFrom sf st_crs
check_has_crs <- function(object, arg = "object") {
  if (is.na(st_crs(object))) {
    stop("`", arg, "` must have a coordinate reference system. ",
         "Use `sf::st_set_crs()` first.", call. = FALSE)
  }
}

#' @importFrom sf st_crs st_is_longlat
check_projected <- function(object) {
  if (isTRUE(st_is_longlat(object)) || is.na(st_crs(object))) {
    stop(
      "`object` must use a projected coordinate reference system. ",
      "Use `sf::st_transform()` first, e.g. EPSG:3577 for Australia.",
      call. = FALSE
    )
  }
}

#' @importFrom sf st_is_empty
check_not_empty <- function(object) {
  if (any(st_is_empty(object))) {
    stop("`object` must not contain empty geometries.", call. = FALSE)
  }
}
