#' Convert a map into a hexagon tile map
#'
#' Replaces each region of a map with a hexagon of equal size. The hexagons
#' tile the outline of the map, and regions are allocated hexagons by
#' minimising the total squared displacement of all regions (from where the
#' layout moves them), so regions keep their relative positions.
#'
#' Landmasses that are further apart than `island_gap` hexagon widths are
#' tiled separately, with one hexagon for each region on that landmass. Their
#' hexagons are separated by at least one empty hexagon, so islands such as
#' Tasmania remain distinct from the mainland.
#'
#' The hexagons are arranged by `layout`, which also sets the groups of
#' regions (e.g. states) to keep together, such as
#' `layout_shape(state)`. The hexagons of each group are kept contiguous,
#' and a gap of `gap` is cut along the borders between groups, so that each
#' group is visually distinct. Groups are columns of the map, and selecting several
#' columns nests them, such as `layout_shape(c(state, region))`, to keep
#' regions together within each state. Groups usually need
#' a very different area of hexagons than they cover on the map, so the map
#' is distorted to fit them, and each layout distorts it differently. Without
#' groups, all regions form a single group, so the layout only sets the shape
#' of the hexagons and where regions are placed within them. See [layouts]
#' for the available layouts, and `vignette("layouts")` for how they compare.
#' Grouping works best for groups that are spatially contiguous, such as
#' states.
#'
#' The hexagons are regular and equally sized in the coordinate reference
#' system (CRS) they are made in, which is the CRS of `object` unless `crs` is
#' given, or a Lambert azimuthal equal-area CRS centred on the data for
#' longitude/latitude input. The hexagons keep their location when plotted in
#' another projection, but are stretched by it, so make the hexagons in the
#' CRS you will plot in. Use an equal-area CRS for hexagons that also cover
#' equal areas on the ground. See `vignette("projections")` for details.
#'
#' @param object An sf object, or a geometry column (sfc), of regions in a
#'   projected or longitude/latitude coordinate reference system. Groups are
#'   columns of the map, so a layout with groups needs an sf object.
#' @param layout How the hexagons, and the groups of regions, are arranged,
#'   as a layout function such as [layout_shape()] (the default),
#'   [layout_diffusion()], [layout_compact()] or [layout_slice()], optionally
#'   wrapped in [layout_repair()] to fix which groups touch, or a custom
#'   layout (see the Custom layouts section of [layouts]). The groups are
#'   given to the layout, as in `layout_shape(state)`.
#' @param gap The width of the gap between groups, as a fraction of the
#'   hexagon width, from 0 to 1, or a vector with one for each level of nested
#'   groups (outermost first). The hexagons along group borders are trimmed to
#'   make this gap, so they are slightly smaller than other hexagons, and a
#'   border between outer groups takes the largest gap of any level it
#'   separates. Without groups, there are no borders to trim.
#' @param island_gap The distance, in hexagon widths, beyond which landmasses
#'   are tiled as separate islands. Use `Inf` to tile all land together.
#' @param crs The projected coordinate reference system to make the hexagons
#'   in, such as the one the map will be plotted in. `object` is transformed
#'   to `crs` with [sf::st_transform()]. Defaults to the CRS of `object`, or
#'   for longitude/latitude input, to a Lambert azimuthal equal-area CRS
#'   centred on the data (`"+proj=laea +lat_0=... +lon_0=..."`).
#'
#' @return
#' For an sf object, `object` with its geometry replaced by hexagons, keeping
#' all of its other columns and the order of its rows, so the hexagons can be
#' joined to or compared with the original regions. For a geometry column, a
#' geometry column of hexagons in the same order, so `hexmap()` (without
#' groups) can be used within `dplyr::mutate()` to add the hexagons as
#' another geometry column.
#' The hexagons are in the coordinate reference system they were made in.
#'
#' @seealso [layouts] for how the hexagons are arranged.
#'
#' @examples
#' library(sf)
#' # The 2025 Australian federal election, in the Australian Albers projection
#' election <- st_transform(aus_election_2025, 3577)
#' # A hexagon for each electoral division
#' election_hex <- hexmap(election)
#'
#' # Every column of the map is kept, in the same order
#' head(election_hex)
#'
#' \donttest{
#' # Keep the divisions of each state together (takes a few seconds)
#' election_hex <- hexmap(election, layout_shape(state))
#'
#' # A wider gap between states
#' election_wide <- hexmap(election, layout_shape(state), gap = 0.3)
#' }
#'
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' library(ggplot2)
#' ggplot(election_hex) +
#'   geom_sf(aes(fill = party))
#'
#' \donttest{
#' # Hexagons made for a globe centred on Australia
#' globe <- "+proj=ortho +lat_0=-25 +lon_0=134"
#' ggplot(hexmap(election, layout_shape(state), crs = globe)) +
#'   geom_sf(aes(fill = state)) +
#'   coord_sf(crs = globe)
#' }
#'
#' @examplesIf requireNamespace("dplyr", quietly = TRUE)
#' # Add the hexagons (without groups) as a second geometry column, alongside
#' # the regions
#' election <- dplyr::mutate(election, hex = hexmap(geometry))
#'
#' @export
hexmap <- function(object, layout = layout_shape(), gap = 0.1, island_gap = 0.5,
                   crs = NULL) {
  check_object(object)
  check_layout(layout)
  check_gap(gap)
  check_number(island_gap, 0, Inf)
  object <- prepare_crs(object, crs)
  check_not_empty(object)

  regions <- layout_regions(object, island_gap)
  result <- as_layout_result(layout(regions), regions)
  tile <- result$tile
  gap <- level_gap(gap, result$groups)
  if (any(gap > 0)) {
    tile <- inset_groups(tile, result$groups, gap * result$cellsize, result$cellsize)
  }
  set_geometry(object, tile)
}

# The regions given to a layout (see the Custom layouts section of ?layouts)
#' @importFrom sf st_geometry
layout_regions <- function(object, island_gap = 0.5) {
  geometry <- st_geometry(object)
  cellsize <- hex_cellsize(geometry, length(geometry))
  list(
    geometry = geometry,
    data = attribute_data(object),
    land = landmasses(geometry, cellsize, island_gap),
    cellsize = cellsize
  )
}

# The result of a layout (see the Custom layouts section of ?layouts), which
# every built-in layout builds here: the hexagon of each region (tile), the
# groups of regions (a data frame of levels, outermost first, or NULL), the
# width of the hexagons (cellsize), the landmass of each region, and
# optionally the point each region was placed from and a function that warps
# geometries like the map (warp), both used by repair_groups().
layout_result <- function(tile, groups, cellsize, landmass, point = NULL,
                          warp = NULL) {
  list(tile = tile, groups = groups, cellsize = cellsize, landmass = landmass,
       point = point, warp = warp)
}

# Checks the result of a layout, which must be a list with the elements of
# layout_result(), and completes its optional elements
#' @importFrom sf st_crs
as_layout_result <- function(result, regions) {
  n <- length(regions$geometry)
  required <- c("tile", "groups", "cellsize", "landmass")
  if (!is.list(result) || is.data.frame(result) || inherits(result, "sfc") ||
      is.null(names(result)) || !all(nzchar(names(result)))) {
    stop("A layout must return a list with elements ",
         paste0("`", required, "`", collapse = ", "),
         ". See the Custom layouts section of `?layouts`.", call. = FALSE)
  }
  unknown <- setdiff(names(result), names(formals(layout_result)))
  if (length(unknown)) {
    stop("The result of a layout has unknown elements: ",
         paste0("`", unknown, "`", collapse = ", "), ".", call. = FALSE)
  }
  missing <- setdiff(required, names(result))
  if (length(missing)) {
    stop("The result of a layout is missing ",
         paste0("`", missing, "`", collapse = ", "),
         ". Use `groups = NULL` for no groups.", call. = FALSE)
  }

  tile <- result$tile
  if (!inherits(tile, "sfc")) {
    stop("The `tile` of a layout must be the hexagon of each region, as an ",
         "`sfc`.", call. = FALSE)
  }
  if (length(tile) != n) {
    stop("A layout must return one hexagon for each region (", n, "), not ",
         length(tile), ".", call. = FALSE)
  }
  if (st_crs(tile) != st_crs(regions$geometry)) {
    stop("The `tile` of a layout must be in the CRS of `regions$geometry`.",
         call. = FALSE)
  }
  groups <- result$groups
  if (!is.null(groups)) {
    if (!is.data.frame(groups) || nrow(groups) != n || !ncol(groups)) {
      stop("The `groups` of a layout must be `NULL` or a data frame with one ",
           "row for each region, and a column for each level of groups.",
           call. = FALSE)
    }
    for (k in seq_along(groups)) check_level(groups[[k]], names(groups)[k])
  }
  cellsize <- result$cellsize
  if (!is.numeric(cellsize) || length(cellsize) != 1 || !is.finite(cellsize) ||
      cellsize <= 0) {
    stop("The `cellsize` of a layout must be the width of its hexagons, as a ",
         "positive number.", call. = FALSE)
  }
  landmass <- result$landmass
  if (!is.atomic(landmass) || length(landmass) != n || anyNA(landmass)) {
    stop("The `landmass` of a layout must give the landmass of each region, ",
         "as a vector without missing values.", call. = FALSE)
  }
  point <- result$point
  if (!is.null(point) && (!is.numeric(point) || !is.matrix(point) ||
                          nrow(point) != n || ncol(point) != 2)) {
    stop("The `point` of a layout must be `NULL` or a matrix with a row for ",
         "each region and two columns.", call. = FALSE)
  }
  if (!is.null(result$warp) && !is.function(result$warp)) {
    stop("The `warp` of a layout must be `NULL` or a function.", call. = FALSE)
  }
  layout_result(tile, groups, cellsize, landmass, point, result$warp)
}

# Projects longitude/latitude objects to an equal-area CRS centred on the data
# (unless crs is given), or transforms them to crs, and checks the result is
# projected
#' @importFrom sf st_is_longlat st_transform
prepare_crs <- function(object, crs = NULL) {
  if (is.null(crs) && isTRUE(st_is_longlat(object))) {
    crs <- equal_area_crs(object)
    message("Making hexagons in the equal-area CRS \"", crs, "\". ",
            "Use it with `coord_sf(crs = ...)`, or choose another with `crs`.")
  }
  if (!is.null(crs)) {
    check_has_crs(object)
    object <- st_transform(object, crs)
  }
  check_projected(object)
  object
}

# Replaces the geometry of an sf object, or the geometry column itself
#' @importFrom sf st_geometry<-
set_geometry <- function(object, geometry) {
  if (!inherits(object, "sf")) return(geometry)
  st_geometry(object) <- geometry
  object
}

# A Lambert azimuthal equal-area CRS centred on the bounding box of longlat
# data, or on the centroid of the data if it spans more than 180 degrees of
# longitude (such as data crossing the antimeridian)
#' @importFrom sf sf_use_s2 st_bbox st_centroid st_coordinates
equal_area_crs <- function(object) {
  box <- st_bbox(object)
  centre <- c((box[["xmin"]] + box[["xmax"]]) / 2, (box[["ymin"]] + box[["ymax"]]) / 2)
  if (box[["xmax"]] - box[["xmin"]] > 180) {
    s2 <- suppressMessages(sf_use_s2(TRUE))
    on.exit(suppressMessages(sf_use_s2(s2)))
    centre <- st_coordinates(st_centroid(st_union(st_geometry(object))))[1, 1:2]
  }
  centre <- round(centre, 2)
  paste0("+proj=laea +lat_0=", centre[2], " +lon_0=", centre[1])
}

# Trims gap[k] / 2 from each tile along the borders it shares with other
# groups of level k, so a border between outer groups takes the largest gap
# of any level it separates
#' @importFrom sf st_buffer st_centroid st_crs st_difference st_is_within_distance
#' @importFrom sf st_sfc st_union
inset_groups <- function(tile, groups, gap, cellsize) {
  near <- st_is_within_distance(st_centroid(tile), dist = 1.5 * cellsize)
  inset <- tile
  for (k in seq_along(gap)) {
    if (gap[k] <= 0) next
    key <- nest_key(groups, k)
    for (g in unique(key)) {
      i <- which(key == g)
      # Only neighbouring hexagons are close enough to trim
      others <- unique(unlist(near[i]))
      others <- others[key[others] != g]
      if (!length(others)) next
      border <- st_buffer(st_union(tile[others]), gap[k] / 2,
                          joinStyle = "MITRE", mitreLimit = 2)[[1]]
      inset[i] <- st_sfc(lapply(inset[i], st_difference, border), crs = st_crs(tile))
    }
  }
  inset
}
