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
#' * [layout_diffusion()] warps the map with a flow-based cartogram, keeping
#'   more of the outline of the map.
#' * [layout_compact()] draws each group as a compact block of hexagons.
#' * [layout_slice()] cuts the map into groups with straight borders.
#'
#' Every layout then adjusts the borders between groups, so that groups touch
#' where they share a border on the map (see the Border repair section).
#'
#' Without groups, all regions form a single group, which every layout keeps
#' close to the outline of the map, except [layout_compact()], which draws it
#' as one compact block, and [layout_slice()], which draws each landmass as a
#' rectangle of hexagons.
#'
#' @section Groups:
#' `group` selects columns of the map, in the same way as
#' `dplyr::select()` (see [tidyselect::language]): a column given unquoted
#' (`group = state`) or as a string (`group = "state"`), several columns
#' (`group = c(state, region)`), or a character vector of column names in a
#' variable (`group = all_of(cols)`). The columns are selected when the layout
#' is used by [hexmap()], so one layout can be used with several maps. An
#' empty selection, like the default, means no groups. Groups are columns of
#' the map, so a layout with groups needs an sf object rather than a geometry
#' column.
#'
#' Selecting several columns gives nested groups, outermost first, such as
#' `c(state, region)` for regions within states. Inner groups are nested in
#' their outer groups, so a region named "North" in two states is two groups.
#' The hexagons of each group are contiguous at every level, and each inner
#' group is kept within the hexagons of its outer group. [layout_slice()]
#' cuts apart the groups at every level, with straight borders. The other
#' layouts lay out the outermost groups, then split the hexagons of each group
#' between its inner groups by where their regions were placed. Every layout
#' then repairs the borders at each level in turn (see the Border repair
#' section). The `gap` of [hexmap()] can give a gap for each level, such as
#' `gap = c(0.2, 0.05)`, and a border between outer groups takes the largest
#' gap of any level it separates.
#'
#' @section Anchors:
#' `anchor` ([layout_compact()], [layout_slice()]) gives positions to use in
#' place of the centroids of some groups when arranging them, to move a group
#' to another side of its neighbours. It is an sf object of points, which are
#' transformed into the CRS the hexagons are made in, or a data frame with
#' the positions as columns `x` and `y`, already in the coordinates the
#' hexagons are made in (the CRS of the map, or the `crs` given to
#' [hexmap()]).
#'
#' Its other columns name the group of each row, with a column for each level
#' of groups named after the column of the map it selects: a column for the
#' outermost groups (e.g. `state`), and optionally one for each inner level
#' in turn (e.g. `area`). Each row anchors the group of the innermost level
#' it gives, with missing values for the levels within it. A row with only
#' an outermost group (e.g. `state = "ACT"` with `area` missing, or without
#' an `area` column) anchors that group, and its inner groups move with it.
#' A row with an inner group (e.g. `state = "NSW"` and `area = "city"`)
#' anchors that inner group within its outer group, so it is placed on that
#' side of its outer group's hexagons. For example, with `layout_compact(c(state, area))`,
#'
#' ```
#' sf::st_sf(
#'   state = c("ACT", "NSW"), area = c(NA, "city"),
#'   geometry = sf::st_sfc(sf::st_point(c(153, -33)), sf::st_point(c(147, -36)),
#'                         crs = 4326)
#' )
#' ```
#'
#' anchors the ACT off the coast of NSW, placing it on the east side of NSW,
#' and anchors the city divisions of NSW in its south, placing them on the
#' south side of the hexagons of NSW. Each group can be anchored once.
#'
#' Anchors place the groups before their borders are repaired (see the
#' Border repair section), and repair makes groups touch as they do on the
#' map, so it can move an anchored group back towards its neighbours on the
#' map. Use `iterations = 0` to keep the groups as anchored.
#'
#' @section Border repair:
#' After placing the groups, every layout repairs the borders between them,
#' so that groups touch where they share a border on the map, and don't touch
#' where they don't. Pairs of hexagons are swapped across the borders between
#' groups (by simulated annealing), which keeps the hexagons of the layout,
#' the number of hexagons of each group, and each group's hexagons contiguous
#' and compact. Groups only swap hexagons with groups on the same landmass,
#' and inner groups only with groups of the same outer group, so the borders
#' are repaired at each level of nested groups in turn, outermost first.
#' Regions of groups whose hexagons changed are then placed again on their
#' group's hexagons.
#'
#' The swaps are made in ten separate runs from the layout's hexagons, which
#' differ in how readily they accept swaps that raise the cost below, and the
#' best result is used. `iterations` is the number of swaps tried per region at
#' each level, in each run: more are slower, but more likely to make every
#' group touch as on the map, and `iterations = 0` skips the repair (keeping
#' the straight borders of [layout_slice()], for example). Repair can't move
#' whole groups, so groups that are placed far apart stay apart.
#'
#' The swaps minimise a cost with three weights, from 0 upwards:
#'
#' * `contact` (default 20) weighs the contacts between groups that are
#'   wrong. Each pair of groups that touch but don't share a border on the
#'   map counts once, plus a half for each hexagon edge between them, and
#'   each pair that share a border but don't touch counts the distance
#'   between them, in hexagon widths.
#' * `compactness` (default 1) weighs the number of hexagon edges between
#'   groups, which keeps groups compact, with short, smooth borders.
#' * `position` (default 0.3) weighs how far each group's hexagons move: the
#'   number of hexagons of each group times the squared distance its centre
#'   moves, in hexagon widths. This keeps groups where the layout placed them.
#'
#' A larger `contact` makes more groups touch as on the map at the expense of
#' ragged borders, and with `contact = 0`, the swaps only smooth the borders.
#' [layout_shape()] keeps its outermost groups near their own shapes in place
#' of `compactness` and `position`, which apply to its inner groups.
#'
#' With `border`, the regions of every group are then placed on its hexagons
#' keeping their distances to borders as well as their positions: regions
#' near the coast or another group stay near it, and regions away from
#' borders stay away from them.
#'
#' Border repair is random: the swaps are chosen with R's random number
#' generator, so the borders between groups (and the places of the regions
#' near them) can differ each time a map is made. Call [set.seed()] before
#' [hexmap()] to make the same map again. Without groups, or with
#' `iterations = 0`, layouts don't use random numbers.
#'
#' @section Arguments shared by layouts:
#' An argument has the same name, meaning and default in every layout that
#' takes it:
#'
#' * `group` (every layout) is the groups of regions to keep together.
#' * `iterations` (every layout) is the number of hexagon swaps tried per
#'   region, at each level of groups, in each of ten runs that repair the
#'   borders between groups. See the Border repair section.
#' * `contact`, `compactness` and `position` (every layout) are the weights
#'   of the cost that border repair minimises: how much to keep the contacts
#'   between groups as on the map, keep groups compact, and keep groups
#'   where the layout placed them. See the Border repair section.
#' * `border` (every layout) is how much to keep each region's distances to
#'   borders when placing it. See the Border repair section.
#' * `island_gap` (every layout) is the distance on the map, in hexagon
#'   widths, beyond which landmasses are tiled separately, with one hexagon
#'   for each of their regions. `Inf` tiles all land together. See the
#'   Islands section.
#' * `island_spacing` (every layout) is the least number of empty hexagons
#'   between the hexagons of different landmasses.
#' * `resolution` ([layout_shape()], [layout_diffusion()]) is the size of
#'   the grid used to find the cartogram.
#' * `anchor` ([layout_compact()], [layout_slice()]) moves where groups are
#'   placed relative to each other. See the Anchors section.
#'
#' Arguments that set how far the map is distorted are named after what they
#' change, and range from 0 to 1: `cartogram` is how far the whole map is
#' warped towards a cartogram, `shape` is how far each group is then restored
#' to its own shape, and `copy` is how far each group's hexagons follow a
#' scaled copy of its shape rather than its warped shape. Arguments that weigh
#' one thing to keep against others are named after what they keep, range
#' from 0 (ignore it) upwards, and keep it more as they increase: `proximity`
#' (keep groups' hexagons near their regions), `coast` (keep inland groups off
#' the edge of the hexagons), `contact` (keep the contacts between groups),
#' `compactness` (keep groups compact), `position` (keep groups where they
#' were placed) and `border` (keep regions' distances to borders).
#'
#' @section Islands:
#' Each layout splits the land into landmasses: polygons of the map closer
#' than `island_gap` hexagon widths (measured on the map) are joined into one
#' landmass, so a narrow strait doesn't separate an island. Each landmass is
#' tiled separately with one hexagon for each of its regions, and its
#' hexagons are kept at least `island_spacing` empty hexagons from those of
#' other landmasses, so islands remain distinct from the mainland. A group
#' that spans several landmasses has a separate piece of hexagons on each.
#' With `island_gap = Inf`, all land is tiled together, and `island_spacing`
#' has no effect. Each layout's page describes how it places the landmasses.
#'
#' @section Custom layouts:
#' A layout is a function of one argument, `regions`, a list with:
#'
#' * `geometry`: the regions' geometry, as an `sfc` in the projected CRS the
#'   hexagons are made in.
#' * `data`: the other columns of the map, as a data frame (or `NULL` for a
#'   geometry column).
#' * `cellsize`: the width of hexagons that would cover the land, one for
#'   each region.
#' * `landmasses`: a function of `island_gap` (see the Islands section) that
#'   returns the landmasses the built-in layouts use, as a list with their
#'   geometry as `geometry`, and the landmass of each region (an integer) as
#'   `landmass`.
#'
#' Every layout returns a list with these elements, which [hexmap()] checks:
#'
#' * `tile`: the hexagon of each region, as an `sfc` of polygons in the CRS
#'   of `regions$geometry`, in the order of the regions.
#' * `groups`: the groups of regions, as a data frame with one row for each
#'   region and a column for each level of groups (outermost first), or
#'   `NULL` without groups. [hexmap()] cuts gaps between them. Each group's
#'   hexagons should be contiguous on each landmass.
#' * `cellsize`: the width of the hexagons (the distance between the centres
#'   of neighbouring hexagons), which sets the size of the gaps between
#'   groups. It is `regions$cellsize` unless the layout resizes the hexagons.
#' * `landmass`: the landmass of each region, as a vector with one value for
#'   each region, such as `regions$landmasses(0.5)$landmass`, or `rep(1, n)`
#'   for a layout that tiles all land together.
#'
#' [hexmap()] uses the hexagons as they are, so a custom layout's borders
#' are not repaired. Any other result is an error, including the hexagons
#' alone as an `sfc`, which can't give the width of the hexagons or their
#' landmasses. For example, this layout places the regions of each state in a
#' row of hexagons, from west to east:
#'
#' ```
#' layout_row <- function(regions) {
#'   size <- regions$cellsize
#'   x <- sf::st_coordinates(sf::st_point_on_surface(regions$geometry))[, 1]
#'   groups <- regions$data["state"]
#'   # The position of each region in the row
#'   position <- order(order(groups$state, x))
#'   corner <- seq(30, 330, by = 60) * pi / 180
#'   hexagon <- function(i) {
#'     xy <- cbind(i * size + size / sqrt(3) * cos(corner), size / sqrt(3) * sin(corner))
#'     sf::st_polygon(list(rbind(xy, xy[1, ])))
#'   }
#'   tile <- sf::st_sfc(lapply(position, hexagon), crs = sf::st_crs(regions$geometry))
#'   list(tile = tile, groups = groups, cellsize = size,
#'        landmass = rep(1, length(tile)))
#' }
#' hexmap(election, layout_row)
#' ```
#'
#' @return
#' A layout function, for the `layout` argument of [hexmap()].
#'
#' @seealso [hexmap()], `vignette("layouts")`
#' @examples
#' library(sf)
#' # The 2025 Australian federal election, in Australian Albers
#' election <- st_transform(aus_election_2025, 3577)
#'
#' # A custom layout: the regions of each state in a row of hexagons, from
#' # west to east
#' layout_row <- function(regions) {
#'   size <- regions$cellsize
#'   x <- st_coordinates(st_point_on_surface(regions$geometry))[, 1]
#'   groups <- regions$data["state"]
#'   # The position of each region in the row
#'   position <- order(order(groups$state, x))
#'   corner <- seq(30, 330, by = 60) * pi / 180
#'   hexagon <- function(i) {
#'     xy <- cbind(i * size + size / sqrt(3) * cos(corner), size / sqrt(3) * sin(corner))
#'     st_polygon(list(rbind(xy, xy[1, ])))
#'   }
#'   tile <- st_sfc(lapply(position, hexagon), crs = st_crs(regions$geometry))
#'   list(tile = tile, groups = groups, cellsize = size,
#'        landmass = rep(1, length(tile)))
#' }
#' election_row <- hexmap(election, layout_row)
#' @name layouts
NULL

#' Diffusion cartogram layout
#'
#' Warps the map with a flow-based cartogram (Gastner, Seguy & More, 2018),
#' which grows or shrinks each group while keeping its shape and its borders
#' with other groups. This is a faster successor of the diffusion cartogram
#' (Gastner & Newman, 2004) that the layout is named after: in both, density
#' spreads out from crowded groups until it is even, moving the map with it.
#' The hexagons tile the warped map, and are split between groups along the
#' warped borders. `cartogram` sets how far the map is warped: with
#' `cartogram = 0` the outline of the map is kept and groups are squeezed into
#' it, while with `cartogram = 1` the area of each group is proportional to its
#' number of regions and the outline is distorted to fit.
#'
#' Without groups, the single group is kept close to the outline of the map,
#' and each region is placed on the hexagon that minimises the total squared
#' displacement of all regions, so no two regions swap their relative
#' position. This is one of the [layouts] for [hexmap()].
#'
#' Each landmass (see the Islands section) is warped with the map, and grows
#' its own area of hexagons over its warped shape, starting from the hexagon
#' that overlaps it most. Landmasses are tiled largest first, and each keeps
#' at least `island_spacing` empty hexagons from the landmasses tiled before
#' it.
#'
#' @inheritSection layouts Groups
#' @inheritSection layouts Islands
#' @inheritSection layouts Border repair
#'
#' @inheritParams layout_shape
#' @param cartogram How far to warp the map, from 0 (keep the outline of the
#'   map, squeezing groups into it) to 1 (make each group's area proportional
#'   to its number of regions, distorting the outline). Each group's area is
#'   warped to `area^(1 - cartogram) * size^cartogram`, where `size` is its
#'   area in proportion to its number of regions.
#' @param resolution The width of the grid used to find the cartogram, in
#'   cells (at least 16). Larger grids are more accurate for small groups but
#'   slower. There is a warning if a group stays under half or over twice
#'   its target area.
#' @param proximity How much to keep each group's hexagons near its regions,
#'   from 0 upwards. Unless `cartogram = 1`, groups don't cover the area their
#'   regions need, so hexagons pass from group to group. Each hexagon is given
#'   to groups by its squared distance to the group's warped shape plus
#'   `proximity` times its squared distance to the group's nearest region, so
#'   that a group gives up the hexagons far from its regions (e.g. outback
#'   rather than near its cities). With 0, only the shapes are used. Not to be
#'   confused with the `copy` of [layout_shape()], which weighs a scaled copy
#'   of each group's shape against its warped shape.
#'
#' @inherit layouts return
#' @references
#' Gastner, M. T., & Newman, M. E. J. (2004). Diffusion-based method for
#' producing density-equalizing maps. *Proceedings of the National Academy of
#' Sciences*, 101(20), 7499--7504.
#'
#' Gastner, M. T., Seguy, V., & More, P. (2018). Fast flow-based algorithm for
#' creating density-equalizing map projections. *Proceedings of the National
#' Academy of Sciences*, 115(10), E2156--E2164. \doi{10.1073/pnas.1712674115}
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
layout_diffusion <- function(group = NULL, cartogram = 0.75, resolution = 256,
                             proximity = 0.1, iterations = 30, contact = 20,
                             compactness = 1, position = 0.3, border = 0,
                             island_gap = 0.5, island_spacing = 1) {
  get_groups <- capture_group(enquo(group))
  check_number(cartogram, 0, 1)
  check_number(resolution, 16, Inf)
  check_number(proximity, 0, Inf)
  repair <- check_repair(iterations, contact, compactness, position, border)
  check_number(island_gap, 0, Inf)
  check_count(island_spacing)
  resolution <- 2 * round(resolution / 2)
  function(regions) {
    groups <- get_groups(regions)
    land <- regions$landmasses(island_gap)
    layout <- diffusion_tiles(regions$geometry, outer_group(groups, length(regions$geometry)),
                              land, regions$cellsize, cartogram, resolution,
                              proximity, island_spacing)
    result <- nest_result(layout_result(layout$tile, groups, layout$cellsize,
                                        land$landmass), layout$point)
    repair_levels(result, regions, from = 1, iterations = iterations, border = border,
                  weight = repair, point = layout$point, warp = layout$warp)
  }
}

#' Compact block layout
#'
#' Draws each group as a compact block of hexagons, in the style of hand
#' drawn election maps. Each group is treated as a circle with the area of its
#' hexagons, and the circles are arranged so that neighbouring groups keep
#' their direction from each other (weighting longer shared borders more),
#' then packed together without overlapping. The borders between blocks are
#' then repaired so that groups touch as they do on the map (see the Border
#' repair section), though blocks packed next to groups they don't border on
#' the map can still touch them. This is one of the [layouts] for [hexmap()].
#'
#' Without groups, all regions are drawn as one compact block.
#'
#' The circles of each landmass (see the Islands section) are arranged and
#' packed separately from other landmasses, keeping the circles of different
#' landmasses `island_spacing` hexagons further apart than those of the same
#' landmass, and each landmass takes the hexagons nearest its own circles.
#' Landmasses are tiled largest first, and each keeps at least
#' `island_spacing` empty hexagons from the landmasses tiled before it.
#'
#' @inheritSection layouts Groups
#' @inheritSection layouts Islands
#' @inheritSection layouts Anchors
#' @inheritSection layouts Border repair
#'
#' @inheritParams layout_shape
#' @param anchor Positions to use in place of the centroids of some groups,
#'   as an sf object of points, or a data frame with columns `x` and `y` in
#'   the coordinates the hexagons are made in, and a column for each level
#'   of groups it names (see the Anchors section). An outermost group's
#'   anchor sets the direction of its block from its neighbours, so moving it
#'   east of a neighbour places its block on the east side of that
#'   neighbour. An inner group's anchor moves its regions within the block of
#'   its outer group, so it takes the hexagons on that side of the block.
#'
#' @inherit layouts return
#' @examples
#' library(sf)
#' # The 2025 Australian federal election, in Australian Albers
#' election <- st_transform(aus_election_2025, 3577)
#'
#' # Compact blocks, with the ACT on the east side of NSW (anchored off the
#' # coast, in longitude and latitude)
#' anchor <- st_sf(state = "ACT", geometry = st_sfc(st_point(c(153, -33)), crs = 4326))
#' election_hex <- hexmap(election, layout_compact(state, anchor = anchor))
#' @export
layout_compact <- function(group = NULL, anchor = NULL, iterations = 30,
                           contact = 20, compactness = 1, position = 0.3, border = 0,
                           island_gap = 0.5, island_spacing = 1) {
  get_groups <- capture_group(enquo(group))
  check_anchor_shape(anchor)
  repair <- check_repair(iterations, contact, compactness, position, border)
  check_number(island_gap, 0, Inf)
  check_count(island_spacing)
  function(regions) {
    groups <- get_groups(regions)
    outer <- outer_group(groups, length(regions$geometry))
    landmass <- regions$landmasses(island_gap)$landmass
    layout <- compact_tiles(regions$geometry, outer, landmass, regions$cellsize,
                            anchor_levels(anchor, groups, regions$geometry),
                            island_spacing)
    result <- layout_result(layout$tile[layout$index], groups, regions$cellsize,
                            landmass)
    repair_levels(nest_result(result), regions, from = 1, iterations = iterations,
                  border = border, weight = repair)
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
#' Groups at every level are cut apart with straight borders, which are then
#' bent so that groups touch as they do on the map (see the Border repair
#' section). Use `iterations = 0` to keep the borders straight.
#'
#' Each landmass (see the Islands section) is drawn as its own rectangle of
#' hexagons, with the aspect ratio of the landmass, and cut into its groups
#' separately. The rectangle of the largest landmass is placed first, and
#' each other rectangle is placed as near as possible to its position on the
#' map relative to the largest landmass (scaled to the hexagons), at least
#' `island_spacing` empty hexagons from the rectangles placed before it.
#'
#' @inheritSection layouts Groups
#' @inheritSection layouts Islands
#' @inheritSection layouts Anchors
#' @inheritSection layouts Border repair
#'
#' @inheritParams layout_shape
#' @param tree The order in which groups are cut apart, as a nested list of
#'   group names. Each list is cut into its elements, along whichever axis
#'   best separates them, and each character vector of several groups is cut
#'   automatically. For example,
#'   `list("WA", list(list("NT", "SA"), list("QLD", "NSW", "VIC")))` first
#'   separates WA from the other states, then NT and SA from the eastern
#'   states. Every outermost group must appear exactly once. Each group is
#'   then cut into its inner groups automatically, unless it is given as a
#'   list element named after it, whose value is a tree of its inner groups
#'   in the same form: `list("WA", NSW = list("city", "country"), ...)` cuts
#'   NSW into its city and country groups, which must each appear exactly
#'   once. Named elements can be nested for further levels.
#' @param anchor Positions to use in place of the centroids of some groups
#'   when choosing each cut, as an sf object of points, or a data frame with
#'   columns `x` and `y` in the coordinates the hexagons are made in, and a
#'   column for each level of groups it names (see the Anchors section). For
#'   example, moving a group's anchor east of its neighbour cuts it to the
#'   east side of that neighbour. Inner groups can be anchored in the same
#'   way, to move them within their outer group.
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
#' election_hex <- hexmap(election, layout_slice(c(state, area)), gap = c(0.2, 0.05))
#'
#' # Fix the first cuts, and cut NSW into its city and country groups with the
#' # city to the north
#' tree <- list("WA", list(list("NT", "SA"),
#'                         list("QLD", NSW = list("city", "country"), "ACT", "VIC")),
#'              "TAS")
#' anchor <- st_sf(state = "NSW", area = "city",
#'                 geometry = st_sfc(st_point(c(149, -29)), crs = 4326))
#' election_hex <- hexmap(election, layout_slice(c(state, area), tree = tree,
#'                                               anchor = anchor))
#' @export
layout_slice <- function(group = NULL, tree = NULL, anchor = NULL, iterations = 30,
                         contact = 20, compactness = 1, position = 0.3, border = 0,
                         island_gap = 0.5, island_spacing = 1) {
  get_groups <- capture_group(enquo(group))
  check_anchor_shape(anchor)
  check_tree_shape(tree)
  repair <- check_repair(iterations, contact, compactness, position, border)
  check_number(island_gap, 0, Inf)
  check_count(island_spacing)
  function(regions) {
    groups <- get_groups(regions)
    landmass <- regions$landmasses(island_gap)$landmass
    layout <- slice_tiles(regions$geometry, groups, landmass, regions$cellsize,
                          anchor_levels(anchor, groups, regions$geometry),
                          check_tree(tree, groups), island_spacing)
    # Every level of groups is cut apart by the slices
    result <- layout_result(layout$tile[layout$index], groups, regions$cellsize,
                            landmass)
    repair_levels(result, regions, from = 1, iterations = iterations, border = border,
                  weight = repair)
  }
}

#' Shape layout
#'
#' Lays out the groups first, then the regions within each group, so that each
#' group keeps its own shape. The groups are warped by a flow-based cartogram
#' (Gastner, Seguy & More, 2018), blended towards a scaled copy of each group's own
#' shape (by `shape`), so that groups keep their shapes while still touching
#' their neighbours, at the expense of the outline of the whole map. The
#' hexagons are split between groups nearest to these shapes and to scaled
#' copies of the groups (by `copy`), keeping groups with little coast (such as
#' the ACT) off the edge of the hexagons (by `coast`), and the borders between
#' groups are repaired so that groups touch as they do on the map, keeping
#' each group near its shapes (see the Border repair section). Regions are
#' then placed within each group by matching the spread of the group on the
#' map to the spread of its hexagons, so each group's regions keep their
#' positions within it, mixed (70% to 30%) with their positions on the warped
#' map, so regions near a border stay near the same neighbours.
#'
#' This is the default of [hexmap()], and one of the [layouts]. Without
#' groups, all regions form one group, which is kept close to the outline of
#' the map.
#'
#' Each landmass (see the Islands section) is warped with the map, and grows
#' its own area of hexagons nearest to the warped shapes and scaled copies of
#' its groups, which are then split between its groups. Landmasses are tiled
#' largest first, and each keeps at least `island_spacing` empty hexagons from
#' the landmasses tiled before it.
#'
#' @inheritSection layouts Groups
#' @inheritSection layouts Islands
#' @inheritSection layouts Border repair
#'
#' @param group The columns of the map that give the groups of regions to
#'   keep together (e.g. states), selected as in `dplyr::select()`, such as
#'   `state`, `"state"` or `all_of(cols)`. Several columns give nested groups,
#'   outermost first, such as `c(state, region)`. See the Groups section.
#'   Without groups (or with an empty selection), all regions form one group.
#' @param shape How far to restore each group's own shape after warping the
#'   map into a cartogram, from 0 (the cartogram) to 1 (a scaled copy of each
#'   group's shape). Larger values keep groups more recognisable, but values
#'   above about 0.5 can fold the map.
#' @param resolution The width of the grid used to find the cartogram, in
#'   cells (at least 16). Larger grids are more accurate for small groups but
#'   slower. There is a warning if a group stays under half or over twice
#'   its target area.
#' @param copy How far to split the hexagons between groups by a scaled copy
#'   of each group's own shape rather than by its warped shape, from 0 (the
#'   warped shape) to 1 (the scaled copy). Each hexagon goes to the group
#'   nearest to `1 - copy` times its distance to the warped shape plus `copy`
#'   times its distance to the copy, and the hexagons of each landmass are
#'   grown nearest to the same mix with half the weight on the copies. Larger
#'   values keep each group's own shape at the expense of how well groups fit
#'   together. Unlike `shape`, which changes the warp of the whole map,
#'   `copy` only changes which hexagons each group takes. It is not the
#'   `proximity` of [layout_diffusion()], which keeps hexagons near each
#'   group's regions.
#' @param coast How much to keep groups with little coast on the map (under
#'   15% of their boundary, such as the ACT) off the edge of the hexagons, from
#'   0 upwards. A hexagon `d` hexagon widths outside a group's shapes costs
#'   that group `d + d^2`, and each hexagon on the edge costs such a group
#'   `coast` more, so the default of 8 is as bad as being about 2.4 widths
#'   outside its shapes. With 0, these groups can take hexagons on the edge
#'   as any other group.
#' @param iterations The number of swaps of hexagons between groups to try,
#'   per region and for each level of groups, in each of ten runs that repair
#'   the borders between groups (from 0 upwards). More iterations are slower,
#'   but more likely to make every group touch as on the map. With 0, the
#'   borders aren't repaired. See the Border repair section.
#' @param contact How much to keep the contacts between groups as on the map
#'   when repairing borders, from 0 upwards: the weight on each pair of groups
#'   that touch but don't share a border on the map (plus a half for each
#'   hexagon edge between them), and on the distance, in hexagon widths,
#'   between groups that share a border but don't touch. Larger values make
#'   more groups touch as on the map, at the expense of ragged borders. With 0,
#'   repair only smooths the borders.
#' @param compactness How much to keep groups compact when repairing borders,
#'   from 0 upwards: the weight on the number of hexagon edges between groups.
#'   Larger values give shorter, smoother borders, at the expense of contacts
#'   between groups. In [layout_shape()], it only applies to inner groups, as
#'   the outermost groups are kept near their own shapes instead.
#' @param position How much to keep groups where the layout placed them when
#'   repairing borders, from 0 upwards: the weight on the number of hexagons
#'   of each group times the squared distance, in hexagon widths, that the
#'   centre of its hexagons moves. Larger values move groups less, at the
#'   expense of contacts between groups. In [layout_shape()], it only applies
#'   to inner groups.
#' @param border How much to keep each region's distances to borders (the
#'   coast and each other group) when placing it, relative to keeping its
#'   position, from 0 upwards. Distances are measured from each region's
#'   polygon (on the warped map, for layouts that warp it), in hexagon widths,
#'   and only up to 3 widths, so only regions near a border are held to it.
#'   With `border = 1`, a region one hexagon further from a border than on the
#'   map is as bad as a region one hexagon from its position. Larger values
#'   keep borders at the expense of the order of regions within groups. With
#'   0, only regions of groups whose hexagons changed are placed again.
#' @param island_gap The distance on the map, in hexagon widths, beyond which
#'   landmasses are tiled separately, from 0 upwards. Use `Inf` to tile all
#'   land together. See the Islands section.
#' @param island_spacing The least number of empty hexagons between the
#'   hexagons of different landmasses, as a whole number from 0 upwards. With
#'   0, landmasses can touch.
#'
#' @inherit layouts return
#' @references
#' Gastner, M. T., Seguy, V., & More, P. (2018). Fast flow-based algorithm for
#' creating density-equalizing map projections. *Proceedings of the National
#' Academy of Sciences*, 115(10), E2156--E2164. \doi{10.1073/pnas.1712674115}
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
layout_shape <- function(group = NULL, shape = 0.4, copy = 0.6, coast = 8,
                         resolution = 256, iterations = 30, contact = 20,
                         compactness = 1, position = 0.3, border = 0,
                         island_gap = 0.5, island_spacing = 1) {
  get_groups <- capture_group(enquo(group))
  check_number(shape, 0, 1)
  check_number(copy, 0, 1)
  check_number(coast, 0, Inf)
  check_number(resolution, 16, Inf)
  repair <- check_repair(iterations, contact, compactness, position, border)
  check_number(island_gap, 0, Inf)
  check_count(island_spacing)
  resolution <- 2 * round(resolution / 2)
  function(regions) {
    groups <- get_groups(regions)
    n <- length(regions$geometry)
    land <- regions$landmasses(island_gap)
    layout <- shape_tiles(regions$geometry, outer_group(groups, n), land,
                          regions$cellsize, shape, resolution,
                          iterations = round(iterations * n),
                          spacing = island_spacing, copy = copy, coast = coast,
                          repair = repair)
    result <- nest_result(layout_result(layout$tile, groups, layout$cellsize,
                                        land$landmass), layout$point)
    # The outermost groups were repaired as they were placed
    repair_levels(result, regions, from = 2, iterations = iterations, border = border,
                  weight = repair, point = layout$point, warp = layout$warp)
  }
}

# Checks that anchor is an sf object of points with a CRS, or a data frame
# with positions `x` and `y`, before the groups are known
#' @importFrom sf st_geometry st_geometry_type st_is_empty
check_anchor_shape <- function(anchor) {
  if (is.null(anchor)) return(invisible())
  if (inherits(anchor, "sf")) {
    geometry <- st_geometry(anchor)
    if (!all(st_geometry_type(geometry) == "POINT") || any(st_is_empty(geometry))) {
      stop("The geometry of `anchor` must be points.", call. = FALSE)
    }
    check_has_crs(anchor, "anchor")
    return(invisible())
  }
  if (!is.data.frame(anchor) || !all(c("x", "y") %in% names(anchor))) {
    stop("`anchor` must be an sf object of points, or a data frame with ",
         "columns `x` and `y`.", call. = FALSE)
  }
  if (!is.numeric(anchor$x) || !is.numeric(anchor$y) ||
      anyNA(anchor$x) || anyNA(anchor$y)) {
    stop("`anchor` columns `x` and `y` must be numbers.", call. = FALSE)
  }
}

# Matches the rows of anchor to groups. Each row gives a group at some level
# by its value at each level down to that one (outermost first), with
# missing values in the columns of inner levels. Returns, for each level of
# groups, the group of each region (`key`, see nest_key()) and the anchor of
# that group (`xy`, a matrix with a row for each region, NA where the group
# isn't anchored), with positions in the CRS of geometry.
#' @importFrom sf st_coordinates st_crs st_drop_geometry st_geometry st_transform
anchor_levels <- function(anchor, groups, geometry) {
  if (is.null(anchor)) return(NULL)
  check_anchor_shape(anchor)
  if (is.null(groups)) {
    stop("`anchor` moves groups, so the layout needs groups, such as ",
         "`layout_compact(state, anchor = anchor)`.", call. = FALSE)
  }
  if (inherits(anchor, "sf")) {
    point <- st_transform(st_geometry(anchor), st_crs(geometry))
    xy <- st_coordinates(point)[, 1:2, drop = FALSE]
    data <- as.data.frame(st_drop_geometry(anchor))
  } else {
    xy <- cbind(anchor$x, anchor$y)
    data <- as.data.frame(anchor)[setdiff(names(anchor), c("x", "y"))]
  }

  # The columns of anchor are the outermost levels of groups
  level <- names(groups)
  extra <- setdiff(names(data), level)
  if (length(extra)) {
    stop("`anchor` must only have columns for levels of groups (",
         paste0("`", level, "`", collapse = ", "), ") and positions, not ",
         paste0("`", extra, "`", collapse = ", "), ".", call. = FALSE)
  }
  k <- match(names(data), level)
  if (!length(k) || !setequal(k, seq_along(k))) {
    stop("`anchor` must have a column for the outermost groups (`", level[1],
         "`), and for each level of groups within it down to the innermost ",
         "level it anchors.", call. = FALSE)
  }
  data <- data[order(k)]

  # The level each row anchors: the number of values given, outermost first
  given <- vapply(data, function(x) !is.na(x), logical(nrow(data)))
  given <- matrix(given, nrow(data))
  depth <- rowSums(given)
  if (any(depth == 0) || any(given != (col(given) <= depth))) {
    stop("Each row of `anchor` must give the outermost group, and the group at ",
         "each level within it down to the group it anchors, with missing ",
         "values only for inner levels.", call. = FALSE)
  }

  label <- function(values, k) {
    do.call(paste, c(unname(lapply(values[seq_len(k)], as.character)), sep = "\r"))
  }
  row_label <- vapply(seq_len(nrow(data)), function(r) {
    label(data[r, , drop = FALSE], depth[r])
  }, character(1))
  shown <- vapply(seq_len(nrow(data)), function(r) {
    group_label(vapply(data[r, seq_len(depth[r]), drop = FALSE], as.character, character(1)))
  }, character(1))
  repeated <- duplicated(paste(depth, row_label))
  if (any(repeated)) {
    stop("`anchor` contains groups more than once: ",
         paste(unique(shown[repeated]), collapse = ", "), call. = FALSE)
  }

  n <- nrow(groups)
  lapply(seq_along(level), function(k) {
    at <- matrix(NA_real_, n, 2)
    rows <- which(depth == k)
    if (length(rows)) {
      region <- match(label(groups, k), row_label[rows])
      unknown <- setdiff(rows, rows[unique(region[!is.na(region)])])
      if (length(unknown)) {
        stop("`anchor` contains unknown groups: ",
             paste(shown[unknown], collapse = ", "), call. = FALSE)
      }
      at[!is.na(region), ] <- xy[rows[region[!is.na(region)]], , drop = FALSE]
    }
    list(key = nest_key(groups, k), xy = at)
  })
}

# Moves the positions xy of each anchored group (on each landmass) together,
# so that their mean position, weighted by size, is at the group's anchor.
# key is the group of each position, and at its anchor (NA if not anchored).
move_to_anchor <- function(xy, size, key, at, land) {
  for (i in split(seq_len(nrow(xy)), interaction(key, land, drop = TRUE))) {
    if (is.na(at[i[1], 1])) next
    middle <- colSums(xy[i, , drop = FALSE] * size[i]) / sum(size[i])
    xy[i, ] <- sweep(xy[i, , drop = FALSE], 2, at[i[1], ] - middle, "+")
  }
  xy
}

# A group named by its value at each level, outermost first, for messages
group_label <- function(values) {
  if (length(values) == 1) values else paste0("(", paste(values, collapse = ", "), ")")
}

# The groups named at the level of a node of a slicing tree, in order, and
# the subtrees of those given as named elements (whose subtrees name their
# inner groups). Unnamed lists are part of the same level.
tree_scope <- function(node) {
  if (is.character(node)) return(list(name = node, inner = list()))
  name <- character()
  inner <- list()
  label <- names(node)
  for (i in seq_along(node)) {
    if (!is.null(label) && nzchar(label[i])) {
      name <- c(name, label[i])
      inner <- c(inner, list(list(name = label[i], tree = node[[i]])))
    } else {
      scope <- tree_scope(node[[i]])
      name <- c(name, scope$name)
      inner <- c(inner, scope$inner)
    }
  }
  list(name = name, inner = inner)
}

# Checks that a slicing tree is a nested list of group names, each named once
# at its level, before the groups are known
check_tree_shape <- function(tree, path = character()) {
  if (is.null(tree)) return(invisible())
  valid <- function(node) {
    if (is.character(node)) return(length(node) > 0 && !anyNA(node) && is.null(names(node)))
    is.list(node) && length(node) > 0 && all(vapply(node, valid, logical(1)))
  }
  if (!valid(tree)) {
    stop("`tree` must be a nested list of group names, with the inner groups ",
         "of a group as a list element named after it.", call. = FALSE)
  }
  scope <- tree_scope(tree)
  repeated <- unique(scope$name[duplicated(scope$name)])
  if (length(repeated)) {
    stop("`tree` contains groups more than once", within_label(path), ": ",
         paste(repeated, collapse = ", "), call. = FALSE)
  }
  for (inner in scope$inner) check_tree_shape(inner$tree, c(path, inner$name))
}

within_label <- function(path) {
  if (length(path)) paste0(" within ", group_label(path)) else ""
}

# Checks that a slicing tree names each group of its level exactly once, and
# that named elements are groups with inner groups
check_tree <- function(tree, groups) {
  if (is.null(tree)) return(NULL)
  check_tree_shape(tree)
  if (is.null(groups)) {
    stop("`tree` cuts apart groups, so the layout needs groups, such as ",
         "`layout_slice(state, tree = tree)`.", call. = FALSE)
  }
  check_tree_groups(tree, groups, rep(TRUE, nrow(groups)))
  tree
}

# Checks the groups named by a node of a tree, at the level within the groups
# of path (the regions within)
check_tree_groups <- function(node, groups, within, path = character()) {
  k <- length(path) + 1
  if (k > ncol(groups)) {
    stop("`tree` gives inner groups of ", group_label(path), ", but `",
         names(groups)[k - 1], "` is the innermost level of groups.", call. = FALSE)
  }
  value <- unique(as.character(groups[[k]][within]))
  scope <- tree_scope(node)
  unknown <- setdiff(scope$name, value)
  if (length(unknown)) {
    stop("`tree` contains unknown groups", within_label(path), ": ",
         paste(unknown, collapse = ", "), call. = FALSE)
  }
  missing <- setdiff(value, scope$name)
  if (length(missing)) {
    stop("`tree` is missing groups", within_label(path), ": ",
         paste(missing, collapse = ", "), call. = FALSE)
  }
  for (inner in scope$inner) {
    check_tree_groups(inner$tree, groups,
                      within & as.character(groups[[k]]) == inner$name,
                      c(path, inner$name))
  }
}

# Checks the arguments of border repair shared by every layout, and returns
# the weights of its cost (see anneal_borders())
check_repair <- function(iterations, contact, compactness, position, border) {
  check_number(iterations, 0, Inf)
  if (is.infinite(iterations)) stop("`iterations` must be finite.", call. = FALSE)
  check_number(contact, 0, Inf)
  check_number(compactness, 0, Inf)
  check_number(position, 0, Inf)
  check_number(border, 0, Inf)
  repair_weight(contact, compactness, position)
}

check_count <- function(x) {
  if (!is.numeric(x) || length(x) != 1 || !is.finite(x) || x < 0 || x != round(x)) {
    stop("`", deparse(substitute(x)), "` must be a whole number from 0 upwards.",
         call. = FALSE)
  }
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
                 "layout_slice")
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
