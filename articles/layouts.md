# Choosing a layout for groups

``` r

library(hexmap)
library(sf)
library(ggplot2)
```

When regions are grouped, such as electoral divisions into states,
[`hexmap()`](https://pkg.mitchelloharawild.com/hexmap/reference/hexmap.md)
keeps the hexagons of each group together. The groups are given to the
layout, as in `layout_shape(state)`. Groups rarely need the same space
in hexagons as they cover on the map: New South Wales has 46 of the 150
divisions at the 2025 Australian federal election, but only a tenth of
the land, while Western Australia has a third of the land but only 16
divisions. The map has to be distorted to fit, and the layout chooses
how.

Each layout keeps some things and gives up others:

- the **outline** of the whole map, such as the coastline of Australia;
- the **shape of each group**, such as the triangle of Tasmania or the
  long coast of Queensland;
- the **position of each group**, so that each group is in the right
  direction from the others and touches the same groups as on the map;
- the **position of regions within each group**, so that a state’s
  northern divisions are at the top of its hexagons, and its city
  divisions stay together.

The examples use the 2025 election results included in hexmap, in the
Australian Albers equal-area projection. Every layout repairs the
borders between groups at random, so a seed is set to make the same maps
each time:

``` r

election <- st_transform(aus_election_2025, 3577)
set.seed(2025)
```

## The layouts

``` r

shaped <- hexmap(election, layout_shape(state))
diffusion <- hexmap(election, layout_diffusion(state))
compact <- hexmap(election, layout_compact(state))
slice <- hexmap(election, layout_slice(state))
```

![](layouts_files/figure-html/layout-maps-1.png)

- **[`layout_shape()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_shape.md)**,
  the default, places the groups first and then the regions within each
  group. Each group keeps its own shape, in the right direction from its
  neighbours, at the expense of the outline of the whole map. It is the
  slowest layout.
- **[`layout_diffusion()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_diffusion.md)**
  stretches and squeezes the whole map, like a rubber sheet, until each
  group has the space it needs. It keeps more of the outline of the map
  than
  [`layout_shape()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_shape.md),
  but bends the shapes of groups more, and places regions within groups
  less accurately. It is usually faster than
  [`layout_shape()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_shape.md),
  by up to twice.
- **[`layout_compact()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_compact.md)**
  draws each group as a round block of hexagons, packed together like a
  hand drawn election map. Blocks are easy to compare, but the shape of
  each group and the outline of the map are lost, and neighbouring
  blocks don’t always touch where the groups do. It is the fastest
  layout.
- **[`layout_slice()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_slice.md)**
  cuts a rectangle into a piece for each group, separated by straight
  lines that are then bent so that groups touch as on the map. Every
  landmass becomes a rectangle, losing features such as Cape York and
  the Great Australian Bight, and groups lose their shapes as much as in
  the compact layout. It is nearly as fast as
  [`layout_compact()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_compact.md).

## Outline and shape

[`layout_diffusion()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_diffusion.md)
keeps the outline of the map, while
[`layout_shape()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_shape.md)
keeps the shape of each group. Outlining Australia, scaled to the area
of the hexagons, shows the difference: the diffusion layout fills more
of the coastline, while the shape layout lets the outline go so that
each state looks like itself. Queensland, for instance, keeps Cape York
as its northern tip in the shape layout, but is stretched into a band
along the top of the map in the diffusion layout.

![](layouts_files/figure-html/outline-1.png)

To keep even more of the outline, `layout_diffusion(cartogram = 0)`
squeezes the groups into the outline of the map as it is, at the cost of
bending their shapes further.

## Position of each group

Both
[`layout_shape()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_shape.md)
and
[`layout_diffusion()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_diffusion.md)
keep each group in the right direction from the others, with
[`layout_shape()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_shape.md)
slightly more accurate on most maps. The compact layout is the least
accurate, as round blocks have to be pushed apart to fit together.

After placing the groups, every layout repairs the borders between them:
it swaps hexagons across the borders until groups touch as they do on
the map. `iterations` sets how hard it tries, and `iterations = 0` turns
the repair off, which shows what it fixes. Without repair, the compact
layout gets five pairs of states wrong: the ACT touches South Australia
and Victoria, Western Australia touches Queensland and Victoria, and New
South Wales and Victoria don’t touch. Repair fixes four of them:

``` r

unrepaired <- hexmap(election, layout_compact(state, iterations = 0))
```

![](layouts_files/figure-html/repair-map-1.png)

Repair only swaps hexagons along the borders between groups, keeping the
hexagons of the layout, so it can’t move whole blocks: Western Australia
still reaches across to touch Queensland. On this map, the other layouts
make every state touch exactly the states it borders, though without
repair, the ACT touches Victoria in both the diffusion and slice
layouts. Repair bends the straight borders of
[`layout_slice()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_slice.md),
so use `layout_slice(iterations = 0)` to keep them straight.

## Position of regions within groups

[`layout_shape()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_shape.md)
places the regions of each group by fitting the group’s shape on the map
to the shape of its hexagons, so on most maps, regions keep their order
within each group better than with the other layouts. Colouring each
division by how far east it is within its state shows the order. Both
layouts keep Perth in the west of Western Australia and Brisbane in the
east of Queensland, but the shape layout keeps more of the outback in
Queensland’s west.

![](layouts_files/figure-html/order-1.png)

To measure the order, compare the rank of each division from west to
east (and from south to north) on the map with its rank in the hexagons
of its state. A rank correlation of 1 means that every division is in
the same order:

``` r

order_kept <- function(hex) {
  map <- st_coordinates(st_point_on_surface(st_geometry(election)))
  tile <- st_coordinates(st_centroid(st_geometry(hex)))
  states <- split(seq_len(nrow(map)), election$state)
  states <- states[lengths(states) >= 4]
  mean(sapply(states, function(i) {
    cor(map[i, ], tile[i, ], method = "spearman")[c(1, 4)]
  }))
}
sapply(list(shaped = shaped, diffusion = diffusion,
            compact = compact, slice = slice), order_kept)
#>    shaped diffusion   compact     slice 
#> 0.8568715 0.8587345 0.8045122 0.7256066
```

The shape and diffusion layouts are close on this map, and which one is
ahead changes with small differences in where the hexagons fall. Across
the whole map, the shape and diffusion layouts move regions by about the
same distance from where they are on the map. The shape layout keeps the
shape of each group, while the diffusion layout keeps more of the
outline.

## Measuring a map

[`hexmap_quality()`](https://pkg.mitchelloharawild.com/hexmap/reference/hexmap_quality.md)
measures how well a hexagon map keeps the original map, which helps to
compare layouts and their settings on your own map. It gives the mean
distance that regions move (in hexagon widths, after fitting the map to
the hexagons), the share of neighbouring regions that are still
neighbours, and the number of pairs of groups that touch on only the map
(missing) or only the hexagons (extra):

``` r

maps <- list(shaped = shaped, diffusion = diffusion, compact = compact, slice = slice)
do.call(rbind, lapply(maps, function(hex) hexmap_quality(hex, election, state)))
#>           displacement neighbours_kept missing_contacts extra_contacts
#> shaped        2.888712       0.5043478                0              0
#> diffusion     2.893507       0.5478261                0              0
#> compact       3.209319       0.4579710                0              0
#> slice         3.142906       0.4869565                0              0
```

With `regions = TRUE`, it measures each region instead, to show where a
map is least accurate:

``` r

quality <- hexmap_quality(shaped, election, state, regions = TRUE)
ggplot(cbind(shaped, quality)) +
  geom_sf(aes(fill = displacement), colour = "white", linewidth = 0.1) +
  scale_fill_viridis_c(name = "Hexagon widths\nmoved") +
  theme_void()
```

![](layouts_files/figure-html/quality-regions-1.png)

## Nested groups

Selecting several columns as groups nests them, outermost first, to keep
regions together within each group. Here, each state’s divisions are
split into those within 60 km of its capital city and the rest of the
state:

``` r

capitals <- data.frame(
  state = c("NSW", "VIC", "QLD", "WA", "SA", "TAS", "ACT", "NT"),
  lon = c(151.21, 144.96, 153.03, 115.86, 138.60, 147.33, 149.13, 130.84),
  lat = c(-33.87, -37.81, -27.47, -31.95, -34.93, -42.88, -35.28, -12.46)
)
capitals <- st_transform(st_as_sf(capitals, coords = c("lon", "lat"), crs = 4326), 3577)
centre <- st_point_on_surface(st_geometry(election))
to_capital <- st_distance(centre, capitals[match(election$state, capitals$state), ],
                          by_element = TRUE)
election$area <- ifelse(as.numeric(to_capital) < 60e3, "Capital city", "Rest of state")
```

Every layout keeps the hexagons of each inner group together, within the
hexagons of its outer group.
[`layout_slice()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_slice.md)
cuts apart the groups at every level with straight borders. The other
layouts lay out the states as before, then split each state’s hexagons
between its inner groups, by where their divisions were placed. Every
layout then repairs the borders between the inner groups of each state,
as it does between states. The `gap` of
[`hexmap()`](https://pkg.mitchelloharawild.com/hexmap/reference/hexmap.md)
can give a gap for each level, here a wide gap between states and a
narrow gap within them:

``` r

nested <- hexmap(election, layout_shape(c(state, area)), gap = c(0.25, 0.05))
nested_slice <- hexmap(election, layout_slice(c(state, area)), gap = c(0.25, 0.05))
```

![](layouts_files/figure-html/nested-plot-1.png)

## Islands

Each layout tiles landmasses that are far apart separately, with one
hexagon for each of their regions and empty hexagons between them.
`island_gap` is the distance on the map, in hexagon widths, beyond which
landmasses are separate. On this map, Bass Strait is narrower than half
a hexagon, so by default Tasmania is tiled together with the mainland. A
smaller `island_gap` separates it, and `island_spacing` sets the least
number of empty hexagons between landmasses:

``` r

islands <- hexmap(election, layout_compact(state, island_gap = 0.1))
islands_apart <- hexmap(election, layout_slice(state, island_gap = 0.1, island_spacing = 2))
```

![](layouts_files/figure-html/islands-plot-1.png)

Each layout places the landmasses in its own way:
[`layout_shape()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_shape.md)
and
[`layout_diffusion()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_diffusion.md)
grow the hexagons of each landmass over its warped shape,
[`layout_compact()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_compact.md)
packs the blocks of each landmass separately, and
[`layout_slice()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_slice.md)
draws each landmass as its own rectangle. Repairing the borders never
moves hexagons between landmasses. Use `island_gap = Inf` to tile all
land together.

## Which to choose

|  | Outline of the map | Shape of each group | Position of each group | Regions within groups | Speed |
|----|----|----|----|----|----|
| [`layout_shape()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_shape.md) | Fair | Best | Best | Best | Slowest |
| [`layout_diffusion()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_diffusion.md) | Best | Good | Good | Good | Medium |
| [`layout_compact()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_compact.md) | Poor | Poor | Fair | Good | Fastest |
| [`layout_slice()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_slice.md) | Rectangle | Poor | Good | Fair | Fast |

The table summarises how the layouts compare across five maps:
Australian electoral divisions and local government areas, US states and
counties, and the countries of the world. The ratings are relative to
each other, and one map can differ from the overall pattern. On the
world map, for instance, with a few large groups,
[`layout_diffusion()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_diffusion.md)
keeps the shapes of the continents better than
[`layout_shape()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_shape.md).

- Use
  [`layout_shape()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_shape.md),
  the default, when the groups should be recognisable and in the right
  places, such as states on an election map.
- Use
  [`layout_diffusion()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_diffusion.md)
  when the outline of the whole map matters more than the shape of each
  group, or for a faster layout.
- Use
  [`layout_compact()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_compact.md)
  or
  [`layout_slice()`](https://pkg.mitchelloharawild.com/hexmap/reference/layout_slice.md)
  for a stylised map, where the groups are easy to compare but don’t
  need to look like themselves. Use `layout_slice(iterations = 0)` to
  keep the straight borders between groups.
