# Shape layout

Lays out the groups first, then the regions within each group, so that
each group keeps its own shape. The groups are warped by a flow-based
cartogram (Gastner, Seguy & More, 2018), blended towards a scaled copy
of each group's own shape (by `shape`), so that groups keep their shapes
while still touching their neighbours, at the expense of the outline of
the whole map. The hexagons are split between groups nearest to these
shapes and to scaled copies of the groups (by `copy`), keeping groups
with little coast (such as the ACT) off the edge of the hexagons (by
`coast`), and the borders between groups are repaired so that groups
touch as they do on the map, keeping each group near its shapes (see the
Border repair section). Regions are then placed within each group by
matching the spread of the group on the map to the spread of its
hexagons, so each group's regions keep their positions within it, mixed
(70% to 30%) with their positions on the warped map, so regions near a
border stay near the same neighbours.

## Usage

``` r
layout_shape(
  group = NULL,
  shape = 0.4,
  copy = 0.6,
  coast = 8,
  resolution = 256,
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

- shape:

  How far to restore each group's own shape after warping the map into a
  cartogram, from 0 (the cartogram) to 1 (a scaled copy of each group's
  shape). Larger values keep groups more recognisable, but values above
  about 0.5 can fold the map.

- copy:

  How far to split the hexagons between groups by a scaled copy of each
  group's own shape rather than by its warped shape, from 0 (the warped
  shape) to 1 (the scaled copy). Each hexagon goes to the group nearest
  to `1 - copy` times its distance to the warped shape plus `copy` times
  its distance to the copy, and the hexagons of each landmass are grown
  nearest to the same mix with half the weight on the copies. Larger
  values keep each group's own shape at the expense of how well groups
  fit together. Unlike `shape`, which changes the warp of the whole map,
  `copy` only changes which hexagons each group takes. It is not the
  `proximity` of
  [`layout_diffusion()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_diffusion.md),
  which keeps hexagons near each group's regions.

- coast:

  How much to keep groups with little coast on the map (under 15% of
  their boundary, such as the ACT) off the edge of the hexagons, from 0
  upwards. A hexagon `d` hexagon widths outside a group's shapes costs
  that group `d + d^2`, and each hexagon on the edge costs such a group
  `coast` more, so the default of 8 is as bad as being about 2.4 widths
  outside its shapes. With 0, these groups can take hexagons on the edge
  as any other group.

- resolution:

  The width of the grid used to find the cartogram, in cells (at least
  16). Larger grids are more accurate for small groups but slower. There
  is a warning if a group stays under half or over twice its target
  area.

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
  contacts between groups. In `layout_shape()`, it only applies to inner
  groups, as the outermost groups are kept near their own shapes
  instead.

- position:

  How much to keep groups where the layout placed them when repairing
  borders, from 0 upwards: the weight on the number of hexagons of each
  group times the squared distance, in hexagon widths, that the centre
  of its hexagons moves. Larger values move groups less, at the expense
  of contacts between groups. In `layout_shape()`, it only applies to
  inner groups.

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

This is the default of
[`hexmap()`](https://pkg.mitchelloharawild.com/hexmap/reference/hexmap.md),
and one of the
[layouts](https://pkg.mitchelloharawild.com/hexmap/reference/layouts.md).
Without groups, all regions form one group, which is kept close to the
outline of the map.

Each landmass (see the Islands section) is warped with the map, and
grows its own area of hexagons nearest to the warped shapes and scaled
copies of its groups, which are then split between its groups.
Landmasses are tiled largest first, and each keeps at least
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
borders. `layout_shape()` keeps its outermost groups near their own
shapes in place of `compactness` and `position`, which apply to its
inner groups.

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

## References

Gastner, M. T., Seguy, V., & More, P. (2018). Fast flow-based algorithm
for creating density-equalizing map projections. *Proceedings of the
National Academy of Sciences*, 115(10), E2156–E2164.
[doi:10.1073/pnas.1712674115](https://doi.org/10.1073/pnas.1712674115)

## Examples

``` r
library(sf)
# The 2025 Australian federal election, in Australian Albers
election <- st_transform(aus_election_2025, 3577)

# \donttest{
# Each state keeps its shape, at the expense of the outline of Australia
election_hex <- hexmap(election, layout_shape(state))
# }
```
