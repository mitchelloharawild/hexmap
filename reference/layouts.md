# Layouts of hexagons

These functions create a layout for the `layout` argument of
[`hexmap()`](https://pkg.mitchelloharawild.com/hexmap/reference/hexmap.md),
which arranges the hexagons, and the hexagons of each group of regions
(e.g. state). Groups usually need a very different area of hexagons than
they cover on the map (e.g. densely populated states have many small
regions), so the map has to be distorted, and each layout distorts it
differently. See
[`vignette("layouts")`](https://pkg.mitchelloharawild.com/hexmap/articles/layouts.md)
for how they compare.

## Value

A layout function, for the `layout` argument of
[`hexmap()`](https://pkg.mitchelloharawild.com/hexmap/reference/hexmap.md).

## Details

- [`layout_shape()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_shape.md)
  (the default) lays out the groups first, then the regions within each
  group, so that each group keeps its own shape.

- [`layout_diffusion()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_diffusion.md)
  warps the map with a flow-based cartogram, keeping more of the outline
  of the map.

- [`layout_compact()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_compact.md)
  draws each group as a compact block of hexagons.

- [`layout_slice()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_slice.md)
  cuts the map into groups with straight borders.

Every layout then adjusts the borders between groups, so that groups
touch where they share a border on the map (see the Border repair
section).

Without groups, all regions form a single group, which every layout
keeps close to the outline of the map, except
[`layout_compact()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_compact.md),
which draws it as one compact block, and
[`layout_slice()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_slice.md),
which draws each landmass as a rectangle of hexagons.

## Groups

`group` selects columns of the map, in the same way as
[`dplyr::select()`](https://dplyr.tidyverse.org/reference/select.html)
(see
[tidyselect::language](https://tidyselect.r-lib.org/reference/language.html)):
a column given unquoted (`group = state`) or as a string
(`group = "state"`), several columns (`group = c(state, region)`), or a
character vector of column names in a variable (`group = all_of(cols)`).
The columns are selected when the layout is used by
[`hexmap()`](https://pkg.mitchelloharawild.com/hexmap/reference/hexmap.md),
so one layout can be used with several maps. An empty selection, like
the default, means no groups. Groups are columns of the map, so a layout
with groups needs an sf object rather than a geometry column.

Selecting several columns gives nested groups, outermost first, such as
`c(state, region)` for regions within states. Inner groups are nested in
their outer groups, so a region named "North" in two states is two
groups. The hexagons of each group are contiguous at every level, and
each inner group is kept within the hexagons of its outer group.
[`layout_slice()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_slice.md)
cuts apart the groups at every level, with straight borders. The other
layouts lay out the outermost groups, then split the hexagons of each
group between its inner groups by where their regions were placed. Every
layout then repairs the borders at each level in turn (see the Border
repair section). The `gap` of
[`hexmap()`](https://pkg.mitchelloharawild.com/hexmap/reference/hexmap.md)
can give a gap for each level, such as `gap = c(0.2, 0.05)`, and a
border between outer groups takes the largest gap of any level it
separates.

## Anchors

`anchor`
([`layout_compact()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_compact.md),
[`layout_slice()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_slice.md))
gives positions to use in place of the centroids of some groups when
arranging them, to move a group to another side of its neighbours. It is
an sf object of points, which are transformed into the CRS the hexagons
are made in, or a data frame with the positions as columns `x` and `y`,
already in the coordinates the hexagons are made in (the CRS of the map,
or the `crs` given to
[`hexmap()`](https://pkg.mitchelloharawild.com/hexmap/reference/hexmap.md)).

Its other columns name the group of each row, with a column for each
level of groups named after the column of the map it selects: a column
for the outermost groups (e.g. `state`), and optionally one for each
inner level in turn (e.g. `area`). Each row anchors the group of the
innermost level it gives, with missing values for the levels within it.
A row with only an outermost group (e.g. `state = "ACT"` with `area`
missing, or without an `area` column) anchors that group, and its inner
groups move with it. A row with an inner group (e.g. `state = "NSW"` and
`area = "city"`) anchors that inner group within its outer group, so it
is placed on that side of its outer group's hexagons. For example, with
`layout_compact(c(state, area))`,

    sf::st_sf(
      state = c("ACT", "NSW"), area = c(NA, "city"),
      geometry = sf::st_sfc(sf::st_point(c(153, -33)), sf::st_point(c(147, -36)),
                            crs = 4326)
    )

anchors the ACT off the coast of NSW, placing it on the east side of
NSW, and anchors the city divisions of NSW in its south, placing them on
the south side of the hexagons of NSW. Each group can be anchored once.

Anchors place the groups before their borders are repaired (see the
Border repair section), and repair makes groups touch as they do on the
map, so it can move an anchored group back towards its neighbours on the
map. Use `iterations = 0` to keep the groups as anchored.

## Border repair

After placing the groups, every layout repairs the borders between them,
so that groups touch where they share a border on the map, and don't
touch where they don't. Pairs of hexagons are swapped across the borders
between groups (by simulated annealing), which keeps the hexagons of the
layout, the number of hexagons of each group, and each group's hexagons
contiguous and compact. Groups only swap hexagons with groups on the
same landmass, and inner groups only with groups of the same outer
group, so the borders are repaired at each level of nested groups in
turn, outermost first. Regions of groups whose hexagons changed are then
placed again on their group's hexagons.

The swaps are made in ten separate runs from the layout's hexagons,
which differ in how readily they accept swaps that raise the cost below,
and the best result is used. `iterations` is the number of swaps tried
per region at each level, in each run: more are slower, but more likely
to make every group touch as on the map, and `iterations = 0` skips the
repair (keeping the straight borders of
[`layout_slice()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_slice.md),
for example). Repair can't move whole groups, so groups that are placed
far apart stay apart.

The swaps minimise a cost with three weights, from 0 upwards:

- `contact` (default 20) weighs the contacts between groups that are
  wrong. Each pair of groups that touch but don't share a border on the
  map counts once, plus a half for each hexagon edge between them, and
  each pair that share a border but don't touch counts the distance
  between them, in hexagon widths.

- `compactness` (default 1) weighs the number of hexagon edges between
  groups, which keeps groups compact, with short, smooth borders.

- `position` (default 0.3) weighs how far each group's hexagons move:
  the number of hexagons of each group times the squared distance its
  centre moves, in hexagon widths. This keeps groups where the layout
  placed them.

A larger `contact` makes more groups touch as on the map at the expense
of ragged borders, and with `contact = 0`, the swaps only smooth the
borders.
[`layout_shape()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_shape.md)
keeps its outermost groups near their own shapes in place of
`compactness` and `position`, which apply to its inner groups.

With `border`, the regions of every group are then placed on its
hexagons keeping their distances to borders as well as their positions:
regions near the coast or another group stay near it, and regions away
from borders stay away from them.

Border repair is random: the swaps are chosen with R's random number
generator, so the borders between groups (and the places of the regions
near them) can differ each time a map is made. Call
[`set.seed()`](https://rdrr.io/r/base/Random.html) before
[`hexmap()`](https://pkg.mitchelloharawild.com/hexmap/reference/hexmap.md)
to make the same map again. Without groups, or with `iterations = 0`,
layouts don't use random numbers.

## Arguments shared by layouts

An argument has the same name, meaning and default in every layout that
takes it:

- `group` (every layout) is the groups of regions to keep together.

- `iterations` (every layout) is the number of hexagon swaps tried per
  region, at each level of groups, in each of ten runs that repair the
  borders between groups. See the Border repair section.

- `contact`, `compactness` and `position` (every layout) are the weights
  of the cost that border repair minimises: how much to keep the
  contacts between groups as on the map, keep groups compact, and keep
  groups where the layout placed them. See the Border repair section.

- `border` (every layout) is how much to keep each region's distances to
  borders when placing it. See the Border repair section.

- `island_gap` (every layout) is the distance on the map, in hexagon
  widths, beyond which landmasses are tiled separately, with one hexagon
  for each of their regions. `Inf` tiles all land together. See the
  Islands section.

- `island_spacing` (every layout) is the least number of empty hexagons
  between the hexagons of different landmasses.

- `resolution`
  ([`layout_shape()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_shape.md),
  [`layout_diffusion()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_diffusion.md))
  is the size of the grid used to find the cartogram.

- `anchor`
  ([`layout_compact()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_compact.md),
  [`layout_slice()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_slice.md))
  moves where groups are placed relative to each other. See the Anchors
  section.

Arguments that set how far the map is distorted are named after what
they change, and range from 0 to 1: `cartogram` is how far the whole map
is warped towards a cartogram, `shape` is how far each group is then
restored to its own shape, and `copy` is how far each group's hexagons
follow a scaled copy of its shape rather than its warped shape.
Arguments that weigh one thing to keep against others are named after
what they keep, range from 0 (ignore it) upwards, and keep it more as
they increase: `proximity` (keep groups' hexagons near their regions),
`coast` (keep inland groups off the edge of the hexagons), `contact`
(keep the contacts between groups), `compactness` (keep groups compact),
`position` (keep groups where they were placed) and `border` (keep
regions' distances to borders).

## Islands

Each layout splits the land into landmasses: polygons of the map closer
than `island_gap` hexagon widths (measured on the map) are joined into
one landmass, so a narrow strait doesn't separate an island. Each
landmass is tiled separately with one hexagon for each of its regions,
and its hexagons are kept at least `island_spacing` empty hexagons from
those of other landmasses, so islands remain distinct from the mainland.
A group that spans several landmasses has a separate piece of hexagons
on each. With `island_gap = Inf`, all land is tiled together, and
`island_spacing` has no effect. Each layout's page describes how it
places the landmasses.

## Custom layouts

A layout is a function of one argument, `regions`, a list with:

- `geometry`: the regions' geometry, as an `sfc` in the projected CRS
  the hexagons are made in.

- `data`: the other columns of the map, as a data frame (or `NULL` for a
  geometry column).

- `cellsize`: the width of hexagons that would cover the land, one for
  each region.

- `landmasses`: a function of `island_gap` (see the Islands section)
  that returns the landmasses the built-in layouts use, as a list with
  their geometry as `geometry`, and the landmass of each region (an
  integer) as `landmass`.

Every layout returns a list with these elements, which
[`hexmap()`](https://pkg.mitchelloharawild.com/hexmap/reference/hexmap.md)
checks:

- `tile`: the hexagon of each region, as an `sfc` of polygons in the CRS
  of `regions$geometry`, in the order of the regions.

- `groups`: the groups of regions, as a data frame with one row for each
  region and a column for each level of groups (outermost first), or
  `NULL` without groups.
  [`hexmap()`](https://pkg.mitchelloharawild.com/hexmap/reference/hexmap.md)
  cuts gaps between them. Each group's hexagons should be contiguous on
  each landmass.

- `cellsize`: the width of the hexagons (the distance between the
  centres of neighbouring hexagons), which sets the size of the gaps
  between groups. It is `regions$cellsize` unless the layout resizes the
  hexagons.

- `landmass`: the landmass of each region, as a vector with one value
  for each region, such as `regions$landmasses(0.5)$landmass`, or
  `rep(1, n)` for a layout that tiles all land together.

[`hexmap()`](https://pkg.mitchelloharawild.com/hexmap/reference/hexmap.md)
uses the hexagons as they are, so a custom layout's borders are not
repaired. Any other result is an error, including the hexagons alone as
an `sfc`, which can't give the width of the hexagons or their
landmasses. For example, this layout places the regions of each state in
a row of hexagons, from west to east:

    layout_row <- function(regions) {
      size <- regions$cellsize
      x <- sf::st_coordinates(sf::st_point_on_surface(regions$geometry))[, 1]
      groups <- regions$data["state"]
      # The position of each region in the row
      position <- order(order(groups$state, x))
      corner <- seq(30, 330, by = 60) * pi / 180
      hexagon <- function(i) {
        xy <- cbind(i * size + size / sqrt(3) * cos(corner), size / sqrt(3) * sin(corner))
        sf::st_polygon(list(rbind(xy, xy[1, ])))
      }
      tile <- sf::st_sfc(lapply(position, hexagon), crs = sf::st_crs(regions$geometry))
      list(tile = tile, groups = groups, cellsize = size,
           landmass = rep(1, length(tile)))
    }
    hexmap(election, layout_row)

## See also

[`hexmap()`](https://pkg.mitchelloharawild.com/hexmap/reference/hexmap.md),
[`vignette("layouts")`](https://pkg.mitchelloharawild.com/hexmap/articles/layouts.md)

## Examples

``` r
library(sf)
# The 2025 Australian federal election, in Australian Albers
election <- st_transform(aus_election_2025, 3577)

# A custom layout: the regions of each state in a row of hexagons, from
# west to east
layout_row <- function(regions) {
  size <- regions$cellsize
  x <- st_coordinates(st_point_on_surface(regions$geometry))[, 1]
  groups <- regions$data["state"]
  # The position of each region in the row
  position <- order(order(groups$state, x))
  corner <- seq(30, 330, by = 60) * pi / 180
  hexagon <- function(i) {
    xy <- cbind(i * size + size / sqrt(3) * cos(corner), size / sqrt(3) * sin(corner))
    st_polygon(list(rbind(xy, xy[1, ])))
  }
  tile <- st_sfc(lapply(position, hexagon), crs = st_crs(regions$geometry))
  list(tile = tile, groups = groups, cellsize = size,
       landmass = rep(1, length(tile)))
}
election_row <- hexmap(election, layout_row)
```
