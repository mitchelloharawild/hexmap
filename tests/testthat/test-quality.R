# A square region, and a hexagon of width 1, at given positions
square <- function(x, y = 0, size = 1) {
  sf::st_polygon(list(cbind(x + c(0, size, size, 0, 0), y + c(0, 0, size, size, 0))))
}
hexagon <- function(x, y = 0) {
  angle <- pi * (seq(0, 6) %% 6) / 3 + pi / 6
  sf::st_polygon(list(cbind(x + cos(angle) / sqrt(3), y + sin(angle) / sqrt(3))))
}
as_map <- function(...) {
  geometry <- sf::st_sfc(..., crs = 3577)
  sf::st_sf(name = LETTERS[seq_along(geometry)], geometry = geometry)
}

# Three regions in a row, A B C, and hexagons in the order A C B
row <- as_map(square(0), square(1), square(2))
swapped <- as_map(hexagon(0), hexagon(2), hexagon(1))

test_that("a map of hexagons keeps itself perfectly", {
  box <- sf::st_as_sfc(sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 8, ymax = 8), crs = 3577))
  grid <- as_map(sf::st_make_grid(box, cellsize = 1, square = FALSE)[1:20])
  perfect <- data.frame(displacement = 0, neighbours_kept = 1, missing_contacts = 0L,
                        extra_contacts = 0L)
  expect_equal(hexmap_quality(grid, grid, name), perfect)
  # Moving and scaling the hexagons doesn't change what they keep
  larger <- grid
  sf::st_geometry(larger) <- sf::st_set_crs(sf::st_geometry(grid) * 3 + c(100, 50), 3577)
  expect_equal(hexmap_quality(larger, grid, name), perfect)
})

test_that("hexmap_quality() measures displacement, neighbours and contacts", {
  # The best scale of the map is 0.5, which puts the regions at -0.5, 0 and 0.5
  # and their hexagons are at -1, 1 and 0. The border of A and B is lost.
  expect_equal(
    hexmap_quality(swapped, row, name),
    data.frame(displacement = 2 / 3, neighbours_kept = 0.5, missing_contacts = 1L,
               extra_contacts = 1L)
  )
  expect_equal(
    hexmap_quality(swapped, row, name, regions = TRUE),
    data.frame(displacement = c(0.5, 1, 0.5), neighbours_kept = c(0, 0.5, 1),
               missing_contacts = c(1L, 1L, 0L), extra_contacts = c(1L, 0L, 1L))
  )
})

test_that("contacts are only measured with groups", {
  expect_named(hexmap_quality(swapped, row), c("displacement", "neighbours_kept"))
  expect_named(hexmap_quality(swapped, row, regions = TRUE),
               c("displacement", "neighbours_kept"))
  # Contacts within a group don't count
  row$group <- "all"
  expect_equal(hexmap_quality(swapped, row, group)$extra_contacts, 0)
  # Nested groups are the innermost groups
  row$part <- c("x", "y", "y")
  row$group <- c("a", "a", "b")
  expect_equal(hexmap_quality(swapped, row, c(group, part)), hexmap_quality(swapped, row, name))
})

test_that("regions that meet at a corner aren't neighbours", {
  squares <- sf::st_sfc(square(0, 0), square(1, 0), square(0, 1), square(1, 1), crs = 3577)
  pair <- region_neighbours(squares)
  expect_equal(nrow(pair), 8)
  expect_false(any(pair[, 1] + pair[, 2] == 5))
  # Small regions next to a large region are only neighbours if they touch
  squares <- sf::st_sfc(square(0, 0, 1000), square(1000, 0), square(1001, 0),
                        square(1002.5, 0), crs = 3577)
  pair <- region_neighbours(squares)
  expect_setequal(paste(pair[, 1], pair[, 2]), c("1 2", "2 1", "2 3", "3 2"))
})

test_that("groups on different landmasses are never wrong contacts", {
  islands <- as_map(square(0), square(1), square(50))
  touching <- as_map(hexagon(0), hexagon(1), hexagon(2))
  expect_equal(hexmap_quality(touching, islands, name)$extra_contacts, 0)
  expect_equal(hexmap_quality(touching, islands, name)$missing_contacts, 0)
  # The island has no neighbours to keep
  expect_equal(hexmap_quality(touching, islands, regions = TRUE)$neighbours_kept,
               c(1, 1, NA))
  # The same hexagons are wrong if the third region is on the same landmass
  land <- as_map(square(0), square(2), square(1))
  expect_equal(hexmap_quality(touching, land, name)$extra_contacts, 1)
  expect_equal(hexmap_quality(touching, land, name)$missing_contacts, 1)
})

test_that("maps of one region, or without touching hexagons, can be measured", {
  expect_equal(hexmap_quality(swapped[1, ], row[1, ], name),
               data.frame(displacement = 0, neighbours_kept = NA_real_,
                          missing_contacts = 0L, extra_contacts = 0L))
  apart <- as_map(hexagon(0), hexagon(3), hexagon(6))
  expect_equal(hexmap_quality(apart, row, name),
               data.frame(displacement = 0, neighbours_kept = 0, missing_contacts = 2L,
                          extra_contacts = 0L))
})

test_that("hexmap_quality() allows for a gap, and maps in another CRS", {
  election <- sf::st_transform(aus_election_2025, 3577)
  layout <- layout_compact(state, iterations = 0)
  whole <- hexmap(election, layout, gap = 0)
  quality <- hexmap_quality(whole, election, state)
  # Without repair, WA touches QLD and VIC, the ACT touches SA and VIC, and
  # NSW doesn't touch VIC (see vignette("layouts"))
  expect_equal(quality$extra_contacts, 4)
  expect_equal(quality$missing_contacts, 1)
  expect_gt(quality$neighbours_kept, 0.3)
  expect_lt(quality$displacement, 5)

  trimmed <- hexmap(election, layout, gap = 0.5)
  expect_equal(hexmap_quality(trimmed, election, state), quality, tolerance = 0.01)
  # The same map in longitude and latitude
  expect_equal(hexmap_quality(whole, aus_election_2025, state), quality, tolerance = 0.01)
  # Geometry columns, without attributes
  expect_equal(hexmap_quality(sf::st_geometry(whole), sf::st_geometry(election)),
               quality[1:2])
  expect_equal(nrow(hexmap_quality(whole, election, regions = TRUE)), 150)
})

test_that("the width of hexagons is found when all are trimmed", {
  box <- sf::st_as_sfc(sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 8, ymax = 8), crs = 3577))
  grid <- sf::st_make_grid(box, cellsize = 1, square = FALSE)
  # Every hexagon is its own group
  trimmed <- inset_groups(grid, data.frame(g = seq_along(grid)), 0.3, 1)
  expect_equal(hex_width(trimmed, sf::st_centroid(trimmed)), 1, tolerance = 0.02)
  expect_equal(hexmap_quality(trimmed, grid)$neighbours_kept, 1)
})

test_that("hexmap_quality() checks its maps", {
  expect_error(hexmap_quality(1, row), "`hex` must be an sf object")
  expect_error(hexmap_quality(swapped, 1), "`map` must be an sf object")
  expect_error(hexmap_quality(swapped, row[1:2, ]), "`hex` has 3 and `map` has 2")
  expect_error(hexmap_quality(swapped[0, ], row[0, ]), "at least one region")
  expect_error(hexmap_quality(sf::st_transform(swapped, 4326), row), "projected")
  expect_error(hexmap_quality(swapped, sf::st_set_crs(row, NA)), "`map` must have a coord")
  expect_error(hexmap_quality(swapped, sf::st_centroid(sf::st_geometry(row))),
               "Every region of `map`")
  expect_error(hexmap_quality(swapped, row, nothing), "nothing")
  expect_error(hexmap_quality(swapped, row, regions = NA), "`regions` must be")
  expect_error(hexmap_quality(sf::st_transform(aus_election_2025, 3577), aus_election_2025),
               "wrong way around")
})
