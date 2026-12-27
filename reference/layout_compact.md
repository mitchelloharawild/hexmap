# Compact block layout

Draws each group as a compact block of hexagons, in the style of hand
drawn election maps. Each group is treated as a circle with the area of
its hexagons, and the circles are arranged so that neighbouring groups
keep their direction from each other (weighting longer shared borders
more), then packed together without overlapping. The borders between
blocks are then repaired so that groups touch as they do on the map (see
the Border repair section), though blocks packed next to groups they
don't border on the map can still touch them. This is one of the
[layouts](https://pkg.mitchelloharawild.com/hexmap/reference/layouts.md)
for
[`hexmap()`](https://pkg.mitchelloharawild.com/hexmap/reference/hexmap.md).

## Usage

``` r
layout_compact(
  group = NULL,
  anchor = NULL,
  iterations = 30,
  contact = 20,
  compactness = 1,
  position = 0.3,
  border = 0,
  island_gap = 0.5,
  island_spacing = 1
)
```

## Arguments

- group:

  The columns of the map that give the groups of regions to keep
  together (e.g. states), selected as in
  [`dplyr::select()`](https://dplyr.tidyverse.org/reference/select.html),
  such as `state`, `"state"` or `all_of(cols)`. Several columns give
  nested groups, outermost first, such as `c(state, region)`. See the
  Groups section. Without groups (or with an empty selection), all
  regions form one group.

- anchor:

  Positions to use in place of the centroids of some groups, as an sf
  object of points, or a data frame with columns `x` and `y` in the
  coordinates the hexagons are made in, and a column for each level of
  groups it names (see the Anchors section). An outermost group's anchor
  sets the direction of its block from its neighbours, so moving it east
  of a neighbour places its block on the east side of that neighbour. An
  inner group's anchor moves its regions within the block of its outer
  group, so it takes the hexagons on that side of the block.

- iterations:

  The number of swaps of hexagons between groups to try, per region and
  for each level of groups, in each of ten runs that repair the borders
  between groups (from 0 upwards). More iterations are slower, but more
  likely to make every group touch as on the map. With 0, the borders
  aren't repaired. See the Border repair section.

- contact:

  How much to keep the contacts between groups as on the map when
  repairing borders, from 0 upwards: the weight on each pair of groups
  that touch but don't share a border on the map (plus a half for each
  hexagon edge between them), and on the distance, in hexagon widths,
  between groups that share a border but don't touch. Larger values make
  more groups touch as on the map, at the expense of ragged borders.
  With 0, repair only smooths the borders.

- compactness:

  How much to keep groups compact when repairing borders, from 0
  upwards: the weight on the number of hexagon edges between groups.
  Larger values give shorter, smoother borders, at the expense of
  contacts between groups. In
  [`layout_shape()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_shape.md),
  it only applies to inner groups, as the outermost groups are kept near
  their own shapes instead.

- position:

  How much to keep groups where the layout placed them when repairing
  borders, from 0 upwards: the weight on the number of hexagons of each
  group times the squared distance, in hexagon widths, that the centre
  of its hexagons moves. Larger values move groups less, at the expense
  of contacts between groups. In
  [`layout_shape()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_shape.md),
  it only applies to inner groups.

- border:

  How much to keep each region's distances to borders (the coast and
  each other group) when placing it, relative to keeping its position,
  from 0 upwards. Distances are measured from each region's polygon (on
  the warped map, for layouts that warp it), in hexagon widths, and only
  up to 3 widths, so only regions near a border are held to it. With
  `border = 1`, a region one hexagon further from a border than on the
  map is as bad as a region one hexagon from its position. Larger values
  keep borders at the expense of the order of regions within groups.
  With 0, only regions of groups whose hexagons changed are placed
  again.

- island_gap:

  The distance on the map, in hexagon widths, beyond which landmasses
  are tiled separately, from 0 upwards. Use `Inf` to tile all land
  together. See the Islands section.

- island_spacing:

  The least number of empty hexagons between the hexagons of different
  landmasses, as a whole number from 0 upwards. With 0, landmasses can
  touch.

## Value

A layout function, for the `layout` argument of
[`hexmap()`](https://pkg.mitchelloharawild.com/hexmap/reference/hexmap.md).

## Details

Without groups, all regions are drawn as one compact block.

The circles of each landmass (see the Islands section) are arranged and
packed separately from other landmasses, keeping the circles of
different landmasses `island_spacing` hexagons further apart than those
of the same landmass, and each landmass takes the hexagons nearest its
own circles. Landmasses are tiled largest first, and each keeps at least
`island_spacing` empty hexagons from the landmasses tiled before it.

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

## Anchors

`anchor` (`layout_compact()`,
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

## Examples

``` r
library(sf)
# The 2025 Australian federal election, in Australian Albers
election <- st_transform(aus_election_2025, 3577)

# Compact blocks, with the ACT on the east side of NSW (anchored off the
# coast, in longitude and latitude)
anchor <- st_sf(state = "ACT", geometry = st_sfc(st_point(c(153, -33)), crs = 4326))
election_hex <- hexmap(election, layout_compact(state, anchor = anchor))
```
