#' Layouts of hexagons
#'
#' These functions create a layout for the `layout` argument of [hexmap()],
#' which arranges the hexagons, and the hexagons of each group of regions
#' (e.g. state). Groups usually need a very different area of hexagons than
#' they cover on the map (e.g. densely populated states have many small
#' regions), so the map has to be distorted, and each layout distorts it
#' differently. See `vignette("layouts")` for how they compare.
#'
#' * [layout_shape()] (the default) lays out the groups first, then the
#'   regions within each group, so that each group keeps its own shape.
#' * [layout_diffusion()] warps the map with a diffusion cartogram, keeping
#'   more of the outline of the map.
#' * [layout_compact()] draws each group as a compact block of hexagons.
#' * [layout_slice()] cuts the map into groups with straight borders.
#' * [layout_repair()] adjusts the borders of any other layout, so that
#'   groups touch where they share a border on the map.
#'
#' Without groups, all regions form a single group, which every layout keeps
#' close to the outline of the map, except [layout_compact()], which draws it
#' as one compact block, and [layout_slice()], which draws each landmass as a
#' rectangle of hexagons.
#'
#' @section Groups:
#' `group` is evaluated when the layout is used by [hexmap()], as a column of
#' the map, or else as a variable where the layout was created. It can be a
#' column given unquoted (`group = state`) or as a string (`group =
#' "state"`), or a vector with one value for each region. To use a layout
#' with a geometry column, such as inside `dplyr::mutate()`, create it where
#' the groups can be found, as in
#' `mutate(hex = hexmap(geometry, layout_shape(state)))`.
#'
#' Nested groups are separated by `/`, outermost first, such as `state /
#' region` for regions within states (or given as a character vector of
#' column names, such as `c("state", "region")`). Inner groups are nested in
#' their outer groups, so a region named "North" in two states is two groups.
#' The hexagons of each group are contiguous at every level, and each inner
#' group is kept within the hexagons of its outer group. [layout_slice()]
#' cuts apart the groups at every level, so all borders are straight. The
#' other layouts lay out the outermost groups, then split the hexagons of
#' each group between its inner groups by where their regions were placed
#' (and [layout_shape()] then adjusts the borders between inner groups,
#' as for outer groups). `gap` can give a gap for each level, such as `gap =
#' c(0.2, 0.05)`, and a border between outer groups takes the largest gap of
#' any level it separates.
#'
#' @section Arguments shared by layouts:
#' An argument has the same name, meaning and default in every layout that
#' takes it:
#'
#' * `group` (every layout except [layout_repair()], which uses the groups of
#'   the layout it repairs) is the groups of regions to keep together.
#' * `gap` (every layout except [layout_repair()]) is the width of the gap
#'   between groups.
#' * `resolution` ([layout_shape()], [layout_diffusion()]) is the size of
#'   the grid used to find the diffusion cartogram.
#' * `iterations` ([layout_shape()], [layout_repair()]) is the number of
#'   hexagon swaps tried per region when adjusting the borders between groups.
#'   [layout_shape()] already adjusts the borders of its groups, so
#'   `layout_repair(layout_shape())` only adds more swaps: increase the
#'   `iterations` of [layout_shape()] instead.
#' * `anchor` ([layout_compact()], [layout_slice()]) moves where groups are
#'   placed relative to each other.
#'
#' Arguments that set how far the map is distorted are named after what they
#' change, and range from 0 to 1: `cartogram` is how far the whole map is
#' warped towards a cartogram, and `shape` is how far each group is then
#' restored to its own shape. Arguments that weigh one thing to keep against
#' the position of regions are named after what they keep, range from 0
#' (ignore it) upwards, and keep it more as they increase: `proximity` (keep
#' groups' hexagons near their regions) and `border` (keep regions' distances
#' to borders).
#'
#' @section Custom layouts:
#' A layout is a function of one argument, `regions`, a list with:
#'
#' * `geometry`: the regions' geometry, as an `sfc` in the projected CRS the
#'   hexagons are made in.
#' * `data`: the other columns of the map, as a data frame (or `NULL` for a
#'   geometry column).
#' * `land`: the separately tiled landmasses, as a list with their geometry
#'   as `geometry`, and the landmass of each region as `landmass`.
#' * `cellsize`: the width of hexagons that would cover the land, one for
#'   each region.
#'
#' It returns the hexagon of each region as an `sfc` of polygons, in the
#' order of the regions, or a list with the hexagons as `tile` and
#' optionally:
#'
#' * `groups`: the groups of regions, as a data frame with one row for each
#'   region and a column for each level of groups (outermost first), so that
#'   [hexmap()] cuts gaps between them and [layout_repair()] can repair them.
#'   Each group's hexagons should be contiguous on each landmass.
#' * `gap`: the gap between groups at each level (by default 0.1).
#' * `cellsize`: the width of the hexagons, if it isn't `regions$cellsize`.
#' * `point`: a matrix with the position of each region (in the coordinates
#'   of the hexagons) that it was placed from, used by [layout_repair()].
#'
#' @return
#' A layout function, for the `layout` argument of [hexmap()].
#'
#' @seealso [hexmap()], `vignette("layouts")`
#' @name layouts
NULL

#' Diffusion cartogram layout
#'
#' Warps the map with a diffusion cartogram (Gastner & Newman, 2004), which
#' grows or shrinks each group while keeping its shape and its borders with
#' other groups. The hexagons tile the warped map, and are split between
#' groups along the warped borders. `cartogram` sets how far the map is
#' warped: with `cartogram = 0` the outline of the map is kept and groups are
#' squeezed into it, while with `cartogram = 1` the area of each group is
#' proportional to its number of regions and the outline is distorted to fit.
#'
#' Without groups, the single group is kept close to the outline of the map,
#' and each region is placed on the hexagon that minimises the total squared
#' displacement of all regions, so no two regions swap their relative
#' position. This is one of the [layouts] for [hexmap()].
#'
#' @inheritSection layouts Groups
#'
#' @inheritParams layout_shape
#' @param cartogram How far to warp the map, from 0 (keep the outline of the
#'   map, squeezing groups into it) to 1 (make each group's area proportional
#'   to its number of regions, distorting the outline). Each group's area is
#'   warped to `area^(1 - cartogram) * size^cartogram`, where `size` is its
#'   area in proportion to its number of regions.
#' @param resolution The width of the grid used to find the diffusion
#'   cartogram, in cells (at least 16). Larger grids are more accurate for
#'   small groups but slower.
#' @param proximity How much to keep each group's hexagons near its regions,
#'   from 0 upwards. Unless `cartogram = 1`, groups don't cover the area their
#'   regions need, so hexagons pass from group to group. Each hexagon is given
#'   to groups by its squared distance to the group's warped shape plus
#'   `proximity` times its squared distance to the group's nearest region, so
#'   that a group gives up the hexagons far from its regions (e.g. outback
#'   rather than near its cities). With 0, only the shapes are used.
#'
#' @inherit layouts return
#' @references
#' Gastner, M. T., & Newman, M. E. J. (2004). Diffusion-based method for
#' producing density-equalizing maps. *Proceedings of the National Academy of
#' Sciences*, 101(20), 7499--7504.
#'
#' @examples
#' library(sf)
#' # The 2025 Australian federal election, in Australian Albers
#' election <- st_transform(aus_election_2025, 3577)
#'
#' \donttest{
#' # Keep more of the outline of Australia
#' election_hex <- hexmap(election, layout_diffusion(state, cartogram = 0.5))
#' }
#' @export
layout_diffusion <- function(group = NULL, gap = 0.1, cartogram = 0.75,
                             resolution = 256, proximity = 0.1) {
  get_groups <- capture_group(substitute(group), parent.frame())
  check_gap(gap)
  check_number(cartogram, 0, 1)
  check_number(resolution, 16, Inf)
  check_number(proximity, 0, Inf)
  resolution <- 2 * round(resolution / 2)
  function(regions) {
    groups <- get_groups(regions)
    tile <- diffusion_tiles(regions$geometry, outer_group(groups, length(regions$geometry)),
                            regions$land, regions$cellsize, cartogram, resolution, proximity)
    nest_result(tile_result(tile), groups, gap, regions)
  }
}

#' Compact block layout
#'
#' Draws each group as a compact block of hexagons, in the style of hand
#' drawn election maps. Each group is treated as a circle with the area of its
#' hexagons, and the circles are arranged so that neighbouring groups keep
#' their direction from each other (weighting longer shared borders more),
#' then packed together without overlapping. Blocks only touch where they
#' happen to be packed together, so use [layout_repair()] to make groups touch
#' as they do on the map. This is one of the [layouts] for [hexmap()].
#'
#' Without groups, all regions are drawn as one compact block.
#'
#' @inheritSection layouts Groups
#'
#' @inheritParams layout_shape
#' @param anchor A data frame with columns `group` (the names of outermost
#'   groups), `x` and `y` giving positions (in the coordinates of the map,
#'   after any transformation by the `crs` argument of [hexmap()]) to use in
#'   place of the centroids of some groups when arranging the circles. For
#'   example, moving a group's anchor east of its neighbour places its block
#'   on the east side of that neighbour. The inner groups of an anchored
#'   group move with it.
#'
#' @inherit layouts return
#' @examples
#' library(sf)
#' # The 2025 Australian federal election, in Australian Albers
#' election <- st_transform(aus_election_2025, 3577)
#'
#' # Compact blocks, with the ACT on the east side of NSW
#' nsw <- st_coordinates(st_centroid(st_union(election[election$state == "NSW", ])))
#' anchor <- data.frame(group = "ACT", x = nsw[1] + 5e5, y = nsw[2])
#' election_hex <- hexmap(election, layout_compact(state, anchor = anchor))
#' @export
layout_compact <- function(group = NULL, gap = 0.1, anchor = NULL) {
  get_groups <- capture_group(substitute(group), parent.frame())
  check_gap(gap)
  check_anchor_shape(anchor)
  function(regions) {
    groups <- get_groups(regions)
    outer <- outer_group(groups, length(regions$geometry))
    layout <- compact_tiles(regions$geometry, outer, regions$land$landmass,
                            regions$cellsize, check_anchor(anchor, outer))
    nest_result(list(tile = layout$tile[layout$index]), groups, gap, regions)
  }
}

#' Slice layout
#'
#' Lays out groups as a spatial treemap (Wood & Dykes, 2008), so that the
#' borders between groups are long straight lines. Each landmass is drawn as a
#' rectangle of hexagons, which is recursively cut in two between rows or
#' columns of hexagons, giving each side exactly the hexagons of its groups.
#' Each cut is chosen so that neighbouring groups keep their relative position
#' (e.g. one above the other for a horizontal cut) and pieces don't become
#' thin. This is one of the [layouts] for [hexmap()].
#'
#' Without groups, each landmass is drawn as one rectangle of hexagons.
#'
#' Groups at every level are cut apart, so all borders are straight. Use
#' [layout_repair()] to bend them so that groups touch as they do on the map.
#'
#' @inheritSection layouts Groups
#'
#' @inheritParams layout_shape
#' @param tree The order in which the outermost groups are cut apart, as a
#'   nested list of group names. Each list is cut into its elements, along
#'   whichever axis best separates them, and each character vector of several
#'   groups is cut automatically. For example,
#'   `list("WA", list(list("NT", "SA"), list("QLD", "NSW", "VIC")))` first
#'   separates WA from the other states, then NT and SA from the eastern
#'   states. Every group must appear exactly once. Each group is then cut
#'   into its inner groups automatically.
#' @param anchor A data frame with columns `group` (the names of outermost
#'   groups), `x` and `y` giving positions (in the coordinates of the map,
#'   after any transformation by the `crs` argument of [hexmap()]) to use in
#'   place of the centroids of some groups when choosing each cut. For
#'   example, moving a group's anchor east of its neighbour cuts it to the
#'   east side of that neighbour. The inner groups of an anchored group move
#'   with it.
#'
#' @inherit layouts return
#' @references
#' Wood, J., & Dykes, J. (2008). Spatially ordered treemaps. *IEEE
#' Transactions on Visualization and Computer Graphics*, 14(6), 1348--1355.
#'
#' @examples
#' library(sf)
#' # The 2025 Australian federal election, in Australian Albers
#' election <- st_transform(aus_election_2025, 3577)
#'
#' # Nested groups: the city and country divisions of each state, with a
#' # wider gap between states
#' election$area <- ifelse(election$division %in% c("Sydney", "Melbourne"),
#'                         "city", "country")
#' election_hex <- hexmap(election, layout_slice(state / area, gap = c(0.2, 0.05)))
#' @export
layout_slice <- function(group = NULL, gap = 0.1, tree = NULL, anchor = NULL) {
  get_groups <- capture_group(substitute(group), parent.frame())
  check_gap(gap)
  check_anchor_shape(anchor)
  check_tree_shape(tree)
  function(regions) {
    groups <- get_groups(regions)
    outer <- outer_group(groups, length(regions$geometry))
    layout <- slice_tiles(regions$geometry, groups, regions$land$landmass,
                          regions$cellsize, check_anchor(anchor, outer),
                          check_tree(tree, outer))
    # Every level of groups is cut apart by the slices
    list(tile = layout$tile[layout$index], groups = groups,
         gap = level_gap(gap, groups))
  }
}

#' Shape layout
#'
#' Lays out the groups first, then the regions within each group, so that each
#' group keeps its own shape. The groups are warped by a diffusion cartogram
#' (Gastner & Newman, 2004), blended towards a scaled copy of each group's own
#' shape (by `shape`), so that groups keep their shapes while still touching
#' their neighbours, at the expense of the outline of the whole map. The
#' hexagons are split between groups nearest to these shapes, keeping groups
#' with little coast (such as the ACT) off the edge of the hexagons, and the
#' borders between groups are adjusted (by simulated annealing) so that groups
#' touch as they do on the map. Regions are then placed within each group by
#' matching the spread of the group on the map to the spread of its hexagons,
#' so each group's regions keep their positions within it.
#'
#' This is the default of [hexmap()], and one of the [layouts]. Without
#' groups, all regions form one group, which is kept close to the outline of
#' the map.
#'
#' @inheritSection layouts Groups
#'
#' @param group The groups of regions to keep together (e.g. states), as a
#'   column of the map given unquoted (`state`) or as a string (`"state"`),
#'   or as a vector with one value for each region. Nested groups are
#'   separated by `/`, outermost first (`state / region`). See the Groups
#'   section. Without groups (or if `group` evaluates to `NULL`), all regions
#'   form one group.
#' @param gap The width of the gap between groups, as a fraction of the
#'   hexagon width, from 0 to 1, or a vector with one for each level of nested
#'   groups (outermost first). The hexagons along group borders are trimmed to
#'   make this gap, so they are slightly smaller than other hexagons.
#' @param shape How far to restore each group's own shape after warping the
#'   map into a cartogram, from 0 (the cartogram) to 1 (a scaled copy of each
#'   group's shape). Larger values keep groups more recognisable, but values
#'   above about 0.5 can fold the map.
#' @param resolution The width of the grid used to find the diffusion
#'   cartogram, in cells (at least 16). Larger grids are more accurate for
#'   small groups but slower.
#' @param iterations The number of swaps of hexagons between groups to try,
#'   per region and for each level of groups, when adjusting the borders
#'   between groups (from 0 upwards). More iterations are slower, but more
#'   likely to make every group touch as on the map. With 0, the borders aren't
#'   adjusted.
#'
#' @inherit layouts return
#' @references
#' Gastner, M. T., & Newman, M. E. J. (2004). Diffusion-based method for
#' producing density-equalizing maps. *Proceedings of the National Academy of
#' Sciences*, 101(20), 7499--7504.
#'
#' @examples
#' library(sf)
#' # The 2025 Australian federal election, in Australian Albers
#' election <- st_transform(aus_election_2025, 3577)
#'
#' \donttest{
#' # Each state keeps its shape, at the expense of the outline of Australia
#' election_hex <- hexmap(election, layout_shape(state))
#' }
#' @export
layout_shape <- function(group = NULL, gap = 0.1, shape = 0.4,
                             resolution = 256, iterations = 30) {
  get_groups <- capture_group(substitute(group), parent.frame())
  check_gap(gap)
  check_number(shape, 0, 1)
  check_number(resolution, 16, Inf)
  check_number(iterations, 0, Inf)
  resolution <- 2 * round(resolution / 2)
  function(regions) {
    groups <- get_groups(regions)
    n <- length(regions$geometry)
    tile <- shape_tiles(regions$geometry, outer_group(groups, n), regions$land,
                            regions$cellsize, shape, resolution,
                            iterations = round(iterations * n))
    nest_result(tile_result(tile), groups, gap, regions, iterations = iterations)
  }
}

#' Repair the borders of a layout
#'
#' Wraps any layout (and uses its groups) to then adjust the borders between
#' groups, so that groups touch where they share a border on the map, and
#' don't touch where they don't. Pairs of hexagons are swapped across group
#' borders (by simulated annealing), which keeps the hexagons of the layout,
#' and keeps each group's hexagons contiguous and compact. Repairing a slice
#' layout bends its straight borders. With `border`, the regions are then
#' placed on their group's hexagons keeping their distances to borders as well
#' as their positions: regions near the coast or another group stay near it,
#' and regions away from borders stay away from them. This is one of the
#' [layouts] for [hexmap()].
#'
#' The groups, and the gap between them, are those of `layout`, so they are
#' not arguments of `layout_repair()`. [layout_shape()] already adjusts the
#' borders of its groups, so `layout_repair(layout_shape())` only adds more
#' swaps: increase the `iterations` of [layout_shape()] instead.
#'
#' @param layout The layout to repair, such as [layout_compact()].
#' @param iterations The number of swaps of hexagons between groups to try,
#'   per region and for each level of groups, when adjusting the borders
#'   between groups (from 0 upwards). More iterations are slower, but more
#'   likely to make every group touch as on the map. With 0, the borders aren't
#'   adjusted.
#' @param border How much to keep each region's distance to borders (the coast
#'   and each other group) when placing it, relative to keeping its position,
#'   from 0 upwards. Distances are measured from each region's polygon, in
#'   hexagon widths, and only up to 3 widths, so only regions near a border
#'   are held to it. With `border = 1`, a region one hexagon further from a
#'   border than on the map is as bad as a region one hexagon from its
#'   position. Larger values keep borders at the expense of the order of
#'   regions within groups. With 0, only regions of groups whose hexagons
#'   changed are placed again.
#'
#' @inherit layouts return
#' @examples
#' library(sf)
#' # The 2025 Australian federal election, in Australian Albers
#' election <- st_transform(aus_election_2025, 3577)
#'
#' \donttest{
#' # Compact blocks that touch as the states do
#' election_hex <- hexmap(election, layout_repair(layout_compact(state)))
#' }
#' @export
layout_repair <- function(layout, iterations = 30, border = 0) {
  check_layout(layout)
  check_number(iterations, 0, Inf)
  check_number(border, 0, Inf)
  function(regions) {
    result <- as_layout_result(layout(regions), regions)
    repair_levels(result, regions, from = 1, iterations = iterations, border = border)
  }
}

# The result of a layout from tiles with the attributes "point" and "warp"
tile_result <- function(tile) {
  point <- attr(tile, "point")
  warp <- attr(tile, "warp")
  attr(tile, "point") <- NULL
  attr(tile, "warp") <- NULL
  list(tile = tile, point = point, warp = warp)
}

# Checks that anchor is a data frame of group positions, before the groups
# are known
check_anchor_shape <- function(anchor) {
  if (is.null(anchor)) return(invisible())
  if (!is.data.frame(anchor) || !all(c("group", "x", "y") %in% names(anchor))) {
    stop("`anchor` must be a data frame with columns `group`, `x` and `y`.",
         call. = FALSE)
  }
  if (!is.numeric(anchor$x) || !is.numeric(anchor$y) ||
      anyNA(anchor$x) || anyNA(anchor$y)) {
    stop("`anchor` columns `x` and `y` must be numbers.", call. = FALSE)
  }
}

# Converts group anchors to a matrix of coordinates named by group
check_anchor <- function(anchor, group) {
  if (is.null(anchor)) return(NULL)
  check_anchor_shape(anchor)
  unknown <- setdiff(anchor$group, group)
  if (length(unknown)) {
    stop("`anchor` contains unknown groups: ",
         paste(unknown, collapse = ", "), call. = FALSE)
  }
  matrix(c(anchor$x, anchor$y), ncol = 2,
         dimnames = list(as.character(anchor$group), NULL))
}

# Checks that a slicing tree is a nested list of group names, before the
# groups are known
check_tree_shape <- function(tree) {
  if (is.null(tree)) return(invisible())
  name <- if (is.list(tree) || is.character(tree)) unlist(tree)
  if (!is.character(name)) {
    stop("`tree` must be a nested list of group names.", call. = FALSE)
  }
  repeated <- unique(name[duplicated(name)])
  if (length(repeated)) {
    stop("`tree` contains groups more than once: ",
         paste(repeated, collapse = ", "), call. = FALSE)
  }
}

# Checks that a slicing tree names every group exactly once
check_tree <- function(tree, group) {
  if (is.null(tree)) return(NULL)
  check_tree_shape(tree)
  name <- unlist(tree)
  unknown <- setdiff(name, group)
  if (length(unknown)) {
    stop("`tree` contains unknown groups: ",
         paste(unknown, collapse = ", "), call. = FALSE)
  }
  missing <- setdiff(as.character(group), name)
  if (length(missing)) {
    stop("`tree` is missing groups: ",
         paste(missing, collapse = ", "), call. = FALSE)
  }
  tree
}

check_number <- function(x, min, max) {
  if (!is.numeric(x) || length(x) != 1 || is.na(x) || x < min || x > max) {
    stop("`", deparse(substitute(x)), "` must be a number between ", min,
         " and ", max, ".", call. = FALSE)
  }
}

# Checks that layout is a layout function, which is called with one argument,
# regions. A layout_*() function passed without being called (e.g.
# `layout_compact` rather than `layout_compact()`) is detected by name.
check_layout <- function(layout) {
  arg <- deparse(substitute(layout))
  if (!is.function(layout)) {
    stop("`", arg, "` must be a layout function, such as ",
         "`layout_shape()`.", call. = FALSE)
  }
  factories <- c("layout_shape", "layout_diffusion", "layout_compact",
                 "layout_slice", "layout_repair")
  factory <- factories[vapply(factories, function(f) {
    identical(layout, get(f, envir = asNamespace("hexmap")))
  }, logical(1))]
  if (length(factory)) {
    stop("`", arg, "` must be a layout function, not a function that creates ",
         "one. Did you mean `", factory, "()`?", call. = FALSE)
  }
  # It must be callable with one argument
  args <- formals(layout)
  required <- names(args)[vapply(as.list(args), function(x) {
    is.symbol(x) && !nzchar(as.character(x))
  }, logical(1))]
  required <- setdiff(required, "...")
  if ((!length(args) || length(required) > 1) && !identical(names(args), "...")) {
    stop("`", arg, "` must be a layout function with one argument, `regions`.",
         call. = FALSE)
  }
}
