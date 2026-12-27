# Measure how well a hexagon map keeps the original map

Compares the hexagons of a map with its original regions: how far
regions move, how many neighbouring regions stay neighbours, and which
groups (such as states) touch when they shouldn't, or don't when they
should. Use it to choose between layouts and their settings, or to find
the regions that a hexagon map misplaces the most.

## Usage

``` r
hexmap_quality(hex, map, group = NULL, regions = FALSE)
```

## Arguments

- hex:

  A hexagon map, from
  [`hexmap()`](https://pkg.mitchelloharawild.com/hexmap/reference/hexmap.md),
  as an sf object or a geometry column (sfc).

- map:

  The original map, with the same regions as `hex` in the same order of
  rows. Only the number of rows can be checked, so filter, sort or join
  both in the same way. It is transformed to the coordinate reference
  system of `hex` if they differ. Each region should be in the map once,
  so measure a map with repeated regions (such as one for each year)
  from a single copy of them.

- group:

  The groups to measure the contacts of, as columns of `map` selected as
  in the layouts, such as `state`. Selecting several columns, such as
  `c(state, region)`, measures the innermost of the nested groups. They
  don't need to be the groups of the layout.

- regions:

  Whether to measure each region, instead of the whole map.

## Value

A data frame. By default, it has one row with a column for each measure
of the whole map, so the results of several maps can be combined with
[`rbind()`](https://rdrr.io/r/base/cbind.html). `displacement` is the
mean over regions. The contacts are only included with `group`.

With `regions = TRUE`, it has a row for each region, in the same order
as `hex`, so `cbind(hex, ...)` adds the measures to the hexagons for
plotting: the `displacement` of the region, the share of its neighbours
that are kept (`neighbours_kept`, missing for regions without
neighbours), and with `group`, the numbers of other groups that the
region is wrongly next to (`extra_contacts`), and that the region
borders on the map but its group doesn't touch in the hexagons
(`missing_contacts`).

## Details

Everything is measured from the shapes in `hex` and `map`, so `hex` can
come from any layout (including a custom one), and can have been changed
since, such as by adding columns or cutting a gap between groups.

## Measures

- `displacement`:

  How far the hexagon of a region is from where the region is on the
  map, in hexagon widths. The map is first moved and scaled (but not
  rotated) to fit the hexagons as closely as possible, so moving or
  enlarging all of the hexagons together has no effect. The position of
  a region is a point inside it, from
  [`sf::st_point_on_surface()`](https://r-spatial.github.io/sf/reference/geos_unary.html).

- `neighbours_kept`:

  The share of the pairs of regions that share a border on the map with
  hexagons that also share a border. Regions that only meet at a corner
  aren't neighbours. A hexagon has at most six neighbours, fewer on the
  edge of the map, so not every pair can be kept on most maps.

- `missing_contacts`:

  The number of pairs of groups that touch on the map (even at a corner)
  but not in the hexagons.

- `extra_contacts`:

  The number of pairs of groups that touch in the hexagons but not on
  the map. Groups that only touch between different landmasses aren't
  counted, as no border on the map says whether they should. Landmasses
  are different if they are more than half a hexagon width apart on the
  map, the default `island_gap` of the layouts.

A gap between groups doesn't separate their hexagons, provided it is at
most half of the hexagon width (see the `gap` of
[`hexmap()`](https://pkg.mitchelloharawild.com/hexmap/reference/hexmap.md)).

## See also

[`vignette("layouts")`](https://pkg.mitchelloharawild.com/hexmap/articles/layouts.md)
for how the layouts compare.

## Examples

``` r
election <- sf::st_transform(aus_election_2025, 3577)
hex <- hexmap(election, layout_compact(state))
hexmap_quality(hex, election, state)
#>   displacement neighbours_kept missing_contacts extra_contacts
#> 1      3.14823       0.4666667                0              0

# The divisions that move the furthest
quality <- hexmap_quality(hex, election, state, regions = TRUE)
furthest <- order(quality$displacement, decreasing = TRUE)
head(cbind(division = election$division, quality)[furthest, ])
#>        division displacement neighbours_kept missing_contacts extra_contacts
#> 35  Corangamite     6.229220       0.5000000                0              0
#> 36        Corio     6.087167       0.6000000                0              0
#> 53     Flinders     6.049327       1.0000000                0              0
#> 45      Dunkley     5.705154       0.6666667                0              0
#> 142      Wannon     5.595103       0.2000000                0              0
#> 143   Warringah     5.577401       0.3333333                0              0

library(ggplot2)
ggplot(cbind(hex, quality)) +
  geom_sf(aes(fill = displacement))
```
