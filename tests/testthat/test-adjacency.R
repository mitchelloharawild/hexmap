test_that("the neighbours of hexagons are those next to them, on any lattice", {
  box <- sf::st_as_sfc(sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 8, ymax = 8)))
  centre <- sf::st_centroid(sf::st_make_grid(box, cellsize = 1, square = FALSE))
  by_distance <- function(centre) {
    near <- sf::st_is_within_distance(centre, dist = 1.2)
    lapply(seq_along(near), function(i) setdiff(near[[i]], i))
  }
  adjacent <- hex_adjacency(centre, 1)
  expect_identical(adjacent, by_distance(centre))
  expect_equal(max(lengths(adjacent)), 6)

  # A second landmass on a lattice that is offset, and turned
  turn <- matrix(c(cos(0.3), sin(0.3), -sin(0.3), cos(0.3)), 2)
  both <- c(centre, centre * turn + c(12.3, 0.4))
  adjacent <- hex_adjacency(both, 1)
  expect_identical(adjacent, by_distance(both))
  expect_equal(max(connected_components(adjacent)), 2)

  expect_identical(hex_adjacency(centre[1], 1), list(integer(0)))
  expect_identical(hex_adjacency(centre[0], 1), list())
})
