#' Measure how well a hexagon map keeps the original map
#'
#' Compares the hexagons of a map with its original regions: how far regions
#' move, how many neighbouring regions stay neighbours, and which groups (such
#' as states) touch when they shouldn't, or don't when they should. Use it to
#' choose between layouts and their settings, or to find the regions that a
#' hexagon map misplaces the most.
#'
#' Everything is measured from the shapes in `hex` and `map`, so `hex` can come
#' from any layout (including a custom one), and can have been changed since,
#' such as by adding columns or cutting a gap between groups.
#'
#' @section Measures:
#' \describe{
#'   \item{`displacement`}{How far the hexagon of a region is from where the
#'     region is on the map, in hexagon widths. The map is first moved and
#'     scaled (but not rotated) to fit the hexagons as closely as possible, so
#'     moving or enlarging all of the hexagons together has no effect. The
#'     position of a region is a point inside it, from
#'     [sf::st_point_on_surface()].}
#'   \item{`neighbours_kept`}{The share of the pairs of regions that share a
#'     border on the map with hexagons that also share a border. Regions that
#'     only meet at a corner aren't neighbours. A hexagon has at most six
#'     neighbours, fewer on the edge of the map, so not every pair can be kept
#'     on most maps.}
#'   \item{`missing_contacts`}{The number of pairs of groups that touch on the
#'     map (even at a corner) but not in the hexagons.}
#'   \item{`extra_contacts`}{The number of pairs of groups that touch in the
#'     hexagons but not on the map. Groups that only touch between different
#'     landmasses aren't counted, as no border on the map says whether they
#'     should. Landmasses are different if they are more than half a hexagon
#'     width apart on the map, the default `island_gap` of the layouts.}
#' }
#'
#' A gap between groups doesn't separate their hexagons, provided it is at most
#' half of the hexagon width (see the `gap` of [hexmap()]).
#'
#' @param hex A hexagon map, from [hexmap()], as an sf object or a geometry
#'   column (sfc).
#' @param map The original map, with the same regions as `hex` in the same
#'   order of rows. Only the number of rows can be checked, so filter, sort or
#'   join both in the same way. It is transformed to the coordinate reference
#'   system of `hex` if they differ. Each region should be in the map once, so
#'   measure a map with repeated regions (such as one for each year) from a
#'   single copy of them.
#' @param group The groups to measure the contacts of, as columns of `map`
#'   selected as in the layouts, such as `state`. Selecting several columns,
#'   such as `c(state, region)`, measures the innermost of the nested groups.
#'   They don't need to be the groups of the layout.
#' @param regions Whether to measure each region, instead of the whole map.
#'
#' @return
#' A data frame. By default, it has one row with a column for each measure of
#' the whole map, so the results of several maps can be combined with `rbind()`.
#' `displacement` is the mean over regions. The contacts are only included with
#' `group`.
#'
#' With `regions = TRUE`, it has a row for each region, in the same order as
#' `hex`, so `cbind(hex, ...)` adds the measures to the hexagons for plotting:
#' the `displacement` of the region, the share of its neighbours that are kept
#' (`neighbours_kept`, missing for regions without neighbours), and with
#' `group`, the numbers of other groups that the region is wrongly next to
#' (`extra_contacts`), and that the region borders on the map but its group
#' doesn't touch in the hexagons (`missing_contacts`).
#'
#' @seealso `vignette("layouts")` for how the layouts compare.
#'
#' @examples
#' election <- sf::st_transform(aus_election_2025, 3577)
#' hex <- hexmap(election, layout_compact(state))
#' hexmap_quality(hex, election, state)
#'
#' # The divisions that move the furthest
#' quality <- hexmap_quality(hex, election, state, regions = TRUE)
#' furthest <- order(quality$displacement, decreasing = TRUE)
#' head(cbind(division = election$division, quality)[furthest, ])
#'
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' library(ggplot2)
#' ggplot(cbind(hex, quality)) +
#'   geom_sf(aes(fill = displacement))
#'
#' @export
#' @importFrom sf st_centroid st_coordinates st_geometry st_point_on_surface
hexmap_quality <- function(hex, map, group = NULL, regions = FALSE) {
  group <- enquo(group)
  if (!isTRUE(regions) && !isFALSE(regions)) {
    stop("`regions` must be `TRUE` or `FALSE`.", call. = FALSE)
  }
  map <- check_quality_maps(hex, map)
  data <- if (inherits(map, "sf")) attribute_data(map) else attribute_data(hex)
  groups <- select_groups(group, data)
  tile <- st_geometry(hex)
  geometry <- st_geometry(map)

  centre <- st_centroid(tile)
  width <- hex_width(tile, centre)
  # Trimming moves the centres of neighbouring hexagons apart, and of other
  # hexagons together, so the limit is halfway between them (1.38 widths)
  adjacent <- hex_adjacency(centre, 1.15 * width)
  hex_pair <- cbind(rep(seq_along(adjacent), lengths(adjacent)),
                    as.integer(unlist(adjacent)))
  map_pair <- region_neighbours(geometry)
  kept <- pair_id(map_pair, length(tile)) %in% pair_id(hex_pair, length(tile))

  region <- data.frame(
    displacement = displacement(st_coordinates(st_point_on_surface(geometry)),
                                st_coordinates(centre)) / width
  )
  n_neighbour <- tabulate(map_pair[, 1], length(tile))
  region$neighbours_kept <- tabulate(map_pair[kept, 1], length(tile)) / n_neighbour
  region$neighbours_kept[n_neighbour == 0] <- NA
  whole <- data.frame(
    displacement = mean(region$displacement),
    neighbours_kept = if (length(kept)) mean(kept) else NA_real_
  )

  if (!is.null(groups)) {
    contacts <- group_contacts(nest_key(groups), geometry, hex_pair)
    region <- cbind(region, contacts$region)
    whole <- cbind(whole, contacts$whole)
  }
  if (regions) region else whole
}

# Checks that the hexagons and the map can be compared, and returns the map in
# the CRS of the hexagons
#' @importFrom sf st_area st_crs st_geometry st_is_empty st_transform
check_quality_maps <- function(hex, map) {
  maps <- list(hex = hex, map = map)
  for (arg in names(maps)) {
    if (!inherits(maps[[arg]], c("sf", "sfc"))) {
      stop("`", arg, "` must be an sf object or a geometry column (sfc).",
           call. = FALSE)
    }
  }
  if (NROW(hex) != NROW(map)) {
    stop("`hex` and `map` must have the same regions in the same order, but ",
         "`hex` has ", NROW(hex), " and `map` has ", NROW(map), ".", call. = FALSE)
  }
  if (!NROW(hex)) stop("`hex` must contain at least one region.", call. = FALSE)
  if (isTRUE(st_is_longlat(hex))) {
    stop("`hex` must use a projected coordinate reference system, such as the ",
         "one its hexagons were made in.", call. = FALSE)
  }
  if (st_crs(hex) != st_crs(map)) {
    for (arg in names(maps)) check_has_crs(maps[[arg]], arg)
    map <- st_transform(map, st_crs(hex))
  }
  maps$map <- map
  for (arg in names(maps)) {
    geometry <- st_geometry(maps[[arg]])
    if (any(st_is_empty(geometry)) || any(as.numeric(st_area(geometry)) <= 0)) {
      stop("Every region of `", arg, "` must be a polygon with an area.", call. = FALSE)
    }
  }
  # Hexagons have 6 corners, and a few more where they are trimmed. Giving the
  # maps in the wrong order would otherwise go unnoticed.
  corners <- vapply(st_geometry(hex), function(x) length(unlist(x)) / 2 - 1, numeric(1))
  if (max(corners) > 30) {
    stop("`hex` must be a hexagon map, such as from `hexmap()`. Are `hex` and ",
         "`map` the wrong way around?", call. = FALSE)
  }
  map
}

# The width of the hexagons before any were trimmed to make a gap between
# groups. The largest hexagon is usually whole. If every hexagon was trimmed
# (with small groups), the distance between neighbouring centres is wider,
# which is measured from hexagons that aren't much further apart than that.
#' @importFrom sf st_area st_coordinates
hex_width <- function(tile, centre) {
  width <- sqrt(2 * max(as.numeric(st_area(tile))) / sqrt(3))
  if (length(tile) < 2) return(width)
  d <- as.matrix(stats::dist(st_coordinates(centre)))
  diag(d) <- Inf
  nearest <- apply(d, 1, min)
  nearest <- nearest[nearest < 1.6 * width]
  if (length(nearest)) max(width, stats::median(nearest)) else width
}

# How far each point moves to its hexagon, after moving and scaling the points
# to be as close as possible to the hexagons (by least squares)
displacement <- function(from, to) {
  from <- scale(from, scale = FALSE)
  to <- scale(to, scale = FALSE)
  size <- sum(from^2)
  # Points can't be scaled if they are all in the same place, and hexagons
  # that reverse the map shouldn't turn it over
  scale <- if (size > 0) max(sum(from * to) / size, 0) else 0
  sqrt(rowSums((to - scale * from)^2))
}

# The pairs of regions that share a border on the map, as the rows of a
# matrix (with each pair both ways around). The borders of simplified maps may
# not match exactly, so a border is shared where it is within 1% of the width
# of the smaller region. A tolerance in hexagon widths would join city regions
# that are much smaller than a hexagon. The border must be longer than regions
# that meet at a corner have within that tolerance.
#' @importFrom sf st_area st_boundary st_buffer st_intersection st_length
region_neighbours <- function(geometry) {
  area <- as.numeric(st_area(geometry))
  tolerance <- 0.01 * sqrt(area)
  border <- st_intersection(st_boundary(geometry), st_buffer(geometry, tolerance))
  pair <- attr(border, "idx")
  # Measured along the border of the larger region
  length <- as.numeric(st_length(border))
  shared <- pair[, 1] != pair[, 2] & area[pair[, 1]] >= area[pair[, 2]] &
    length > 5 * tolerance[pair[, 2]]
  pair <- pair[shared, , drop = FALSE]
  unique(rbind(pair, pair[, 2:1, drop = FALSE]))
}

# A number for each pair of n regions
pair_id <- function(pair, n) (pair[, 1] - 1) * n + pair[, 2]

# Counts the pairs of groups that touch only on the map (missing) or only in
# the hexagons (extra), for the whole map and next to each region. Groups touch
# on the map as they do when repairing borders (see repair_groups()). hex_pair
# is the pairs of regions with neighbouring hexagons.
#' @importFrom sf st_is_within_distance st_union
group_contacts <- function(key, geometry, hex_pair) {
  n <- length(key)
  cellsize <- hex_cellsize(geometry, n)
  shape <- do.call(c, lapply(split(geometry, key), st_union))
  shape <- simplify_polygons(shape, cellsize / 10)
  on_map <- shared_border(shape, cellsize / 10) > 0
  touch <- function(pair) {
    m <- matrix(FALSE, length(shape), length(shape))
    m[cbind(key[pair[, 1]], key[pair[, 2]])] <- TRUE
    m
  }
  missing <- on_map & !touch(hex_pair)

  # Hexagons of different landmasses may touch, as their groups have no border
  land <- landmasses(geometry, cellsize, 0.5)$landmass
  same_land <- land[hex_pair[, 1]] == land[hex_pair[, 2]]
  hex_pair <- hex_pair[same_land, , drop = FALSE]
  extra <- touch(hex_pair) & !on_map
  diag(missing) <- diag(extra) <- FALSE

  # The groups wrongly next to each region, once for each group
  next_to <- unique(cbind(hex_pair[, 1], key[hex_pair[, 2]]))
  wrong <- extra[cbind(key[next_to[, 1]], next_to[, 2])]
  # The groups whose border each region is on, which its group doesn't touch
  n_missing <- integer(n)
  for (g in which(rowSums(missing) > 0)) {
    i <- which(key == g)
    near <- st_is_within_distance(geometry[i], shape[missing[g, ]], dist = cellsize / 10)
    n_missing[i] <- lengths(near)
  }
  list(
    whole = data.frame(missing_contacts = as.integer(sum(missing) / 2),
                       extra_contacts = as.integer(sum(extra) / 2)),
    region = data.frame(missing_contacts = n_missing,
                        extra_contacts = tabulate(next_to[wrong, 1], n))
  )
}
