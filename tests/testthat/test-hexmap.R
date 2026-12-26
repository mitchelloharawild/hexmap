skip_if_not_installed("ozmaps")

cellsize <- hex_cellsize(sf::st_geometry(ced), nrow(ced))

# Number of separate pieces formed by the tiles of each group
group_pieces <- function(hex, group) {
  vapply(split(sf::st_geometry(hex), group), function(x) {
    length(sf::st_cast(sf::st_union(sf::st_buffer(x, 1)), "POLYGON"))
  }, integer(1))
}

# The least number of empty hexagons between the hexagons of Tasmania and
# the mainland (for up to 6). Hexagons with n empty hexagons between them have
# centres at least (n + 1) * sqrt(3) / 2 hexagon widths apart, and hexagons
# with fewer have centres at most n widths apart.
tasmania_steps <- function(hex) {
  size <- sqrt(2 * max(as.numeric(sf::st_area(hex))) / sqrt(3))
  centre <- sf::st_centroid(sf::st_geometry(hex))
  tas <- hex$state == "TAS"
  d <- min(sf::st_distance(centre[tas], centre[!tas])) / size
  max(which((seq_len(7) * sqrt(3) / 2) <= as.numeric(d) * (1 + 1e-6))) - 1
}

test_that("every layout gives each region a distinct hexagon without groups", {
  layouts <- list(layout_shape(), layout_diffusion(), layout_compact(),
                  layout_slice())
  for (layout in layouts) {
    hex <- hexmap(sf::st_geometry(ced), layout = layout)
    expect_length(hex, nrow(ced))
    expect_true(all(sf::st_geometry_type(hex) == "POLYGON"))
    expect_length(unique(hex), nrow(ced))
  }
})

test_that("hexmap() tiles distant islands separately", {
  islands <- sf::st_sfc(
    sf::st_buffer(sf::st_point(c(0, 0)), 1),
    sf::st_buffer(sf::st_point(c(100, 0)), 1),
    crs = 3577
  )
  grid <- hexmap(islands)
  expect_length(grid, 2)
  expect_true(all(lengths(sf::st_intersects(grid, islands)) == 1))
})

test_that("hexmap() assigns each region a unique tile", {
  hex <- hexmap(ced)
  expect_s3_class(hex, "sf")
  expect_equal(nrow(hex), nrow(ced))
  expect_equal(hex$division, ced$division)
  expect_length(unique(sf::st_geometry(hex)), nrow(ced))
})

test_that("layout_diffusion() never swaps the relative position of two regions", {
  hex <- hexmap(ced, layout = layout_diffusion(island_gap = Inf))
  from <- sf::st_coordinates(sf::st_point_on_surface(sf::st_geometry(ced)))
  to <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(hex)))
  inner <- outer(from[, 1], from[, 1], "-") * outer(to[, 1], to[, 1], "-") +
    outer(from[, 2], from[, 2], "-") * outer(to[, 2], to[, 2], "-")
  expect_gte(min(inner), -1e-6)
})

test_that("hexmap() keeps islands apart from the mainland", {
  hex <- hexmap(ced)
  tas <- hex$state == "TAS"
  gap <- sf::st_distance(sf::st_union(hex[tas, ]), sf::st_union(hex[!tas, ]))
  expect_gt(as.numeric(gap), cellsize / 2)
  expect_equal(unname(group_pieces(hex[tas, ], "TAS")), 1L)

  # With no island gap Tasmania is tiled together with the mainland
  hex <- hexmap(ced, layout_shape(island_gap = Inf))
  gap <- sf::st_distance(sf::st_union(hex[tas, ]), sf::st_union(hex[!tas, ]))
  expect_lt(as.numeric(gap), cellsize / 2)
})

centre_of <- function(x) {
  xy <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(x)))
  apply(xy, 2, function(v) tapply(v, x$state, mean))
}

# Each layout, given the names of the columns of groups
layouts <- list(
  function(g) layout_shape(all_of(g)),
  function(g) layout_diffusion(all_of(g)),
  function(g) layout_diffusion(all_of(g), cartogram = 0),
  function(g) layout_diffusion(all_of(g), cartogram = 1, iterations = 0),
  function(g) layout_compact(all_of(g)),
  function(g) layout_compact(all_of(g), iterations = 0),
  function(g) layout_slice(all_of(g)),
  function(g) layout_slice(all_of(g), iterations = 0)
)

# The pairs of states whose tiles touch
touching <- function(hex) {
  size <- sqrt(2 * max(as.numeric(sf::st_area(hex))) / sqrt(3))
  near <- sf::st_is_within_distance(sf::st_centroid(sf::st_geometry(hex)), dist = 1.2 * size)
  pair <- cbind(hex$state[rep(seq_along(near), lengths(near))], hex$state[unlist(near)])
  pair <- pair[pair[, 1] < pair[, 2], , drop = FALSE]
  sort(unique(paste(pair[, 1], pair[, 2], sep = "-")))
}
borders <- c("ACT-NSW", "NSW-QLD", "NSW-SA", "NSW-VIC", "NT-QLD", "NT-SA", "NT-WA",
             "QLD-SA", "SA-VIC", "SA-WA")

test_that("the diffusion layout keeps the borders between states", {
  set.seed(1)
  hex <- hexmap(ced, layout_diffusion(state), gap = 0)
  expect_equal(touching(hex), borders)
  # Without repair, the borders are close but not exact
  hex <- hexmap(ced, layout_diffusion(state, iterations = 0), gap = 0)
  expect_gte(length(intersect(touching(hex), borders)), length(borders) - 1)
})

test_that("groups far denser than the rest of the map can be warped", {
  # The smallest third of the divisions cover under a thousandth of the map
  valid <- sf::st_make_valid(ced)
  area <- as.numeric(sf::st_area(valid))
  valid$size <- cut(area, stats::quantile(area, 0:3 / 3), include.lowest = TRUE,
                    labels = c("urban", "regional", "rural"))
  hex <- hexmap(valid, layout_shape(size, iterations = 0))
  expect_length(unique(sf::st_geometry(hex)), nrow(ced))

  # The warp grows a square in a grid cell towards half of the area of the map
  square <- function(x, y, width) {
    sf::st_polygon(list(cbind(x + c(0, 1, 1, 0, 0) * width, y + c(0, 0, 1, 1, 0) * width)))
  }
  small <- square(50, 50, 2)
  shape <- sf::st_sfc(small, sf::st_difference(square(0, 0, 100), small))
  for (pass in 1:4) {
    f <- flow_map(shape, c(5000, 5000), resolution = 128)
    shape <- map_coordinates(shape, f)
    expect_true(all(is.finite(sf::st_coordinates(shape))))
  }
  area <- as.numeric(sf::st_area(shape))
  expect_gt(area[1] / sum(area), 0.25)
})

test_that("groups smaller than a grid cell are warped to their target area", {
  square <- function(x, y, width) {
    sf::st_polygon(list(cbind(x + c(0, 1, 1, 0, 0) * width, y + c(0, 0, 1, 1, 0) * width)))
  }
  # The square is on the corner of 4 cells, which are 5 wide
  small <- square(49.5, 49.5, 1)
  shape <- sf::st_sfc(small, sf::st_difference(square(0, 0, 100), small))
  centre <- expand.grid(x = c(42.5, 47.5, 52.5, 57.5), y = c(42.5, 47.5, 52.5, 57.5))
  centre <- sf::st_as_sf(centre, coords = c("x", "y"))
  density <- rasterise_density(shape, c(101, 1), 1, centre, 5)
  # The square covers a hundredth of each of the 4 cells around it
  expect_equal(density, ifelse(seq_len(16) %in% c(6, 7, 10, 11), 2, 1))
  # Cells that are partly outside every shape
  expect_equal(rasterise_density(sf::st_sfc(small), 101, 3, centre[6, ], 5), 3 + 0.98)

  # Cells are 2.5 wide (as the grid is 2.5 times as wide as the map), again
  # with a corner in the square. Its target is 400 times its area.
  area <- function(shape) as.numeric(sf::st_area(shape)) / 1e4
  warped <- warp_to_target(shape, c(0.04, 0.96), 25, c("small", "large"),
                           resolution = 100, tolerance = 0.25)$warped
  expect_gt(area(warped)[1], 0.02)
})

test_that("layouts warn when a group stays far from its target area", {
  # The ACT is much smaller than the cells of the smallest grid
  for (layout in list(layout_shape(state, resolution = 16, iterations = 0),
                      layout_diffusion(state, cartogram = 1, resolution = 16,
                                       iterations = 0))) {
    messages <- character()
    withCallingHandlers(hexmap(ced, layout), warning = function(w) {
      messages <<- c(messages, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
    far <- grep("target area", messages, value = TRUE)
    expect_length(far, 1)
    expect_match(far, "The furthest, `ACT`, has [0-9.]+% of its target area")
  }
  # The default grid is fine enough
  expect_no_warning(hexmap(ced, layout_diffusion(state, cartogram = 1, iterations = 0)))
})

test_that("border repair fixes the borders of compact blocks", {
  set.seed(1)
  wrong <- function(hex) {
    length(setdiff(touching(hex), borders)) + length(setdiff(borders, touching(hex)))
  }
  hex <- hexmap(ced, layout_compact(state), gap = 0)
  expect_true(all(borders %in% touching(hex)))
  unrepaired <- hexmap(ced, layout_compact(state, iterations = 0), gap = 0)
  expect_lt(wrong(hex), wrong(unrepaired))
  # Repair keeps the hexagons of the layout
  expect_setequal(sf::st_geometry(hex), sf::st_geometry(unrepaired))
})

test_that("border repair bends the straight borders of slices", {
  set.seed(1)
  hex <- hexmap(ced, layout_slice(state), gap = 0)
  straight <- hexmap(ced, layout_slice(state, iterations = 0), gap = 0)
  expect_setequal(sf::st_geometry(hex), sf::st_geometry(straight))
  expect_false(isTRUE(all.equal(hex, straight)))
  expect_true(all(group_pieces(hex, hex$state) == 1))
})

test_that("the default shape layout keeps borders, and the ACT inside NSW", {
  set.seed(1)
  hex <- hexmap(ced, layout_shape(state), gap = 0)
  expect_equal(touching(hex), borders)
  # Every hexagon of the ACT is surrounded by hexagons
  size <- sqrt(2 * max(as.numeric(sf::st_area(hex))) / sqrt(3))
  centre <- sf::st_centroid(sf::st_geometry(hex))
  near <- sf::st_is_within_distance(centre, dist = 1.2 * size)
  expect_true(all(lengths(near[hex$state == "ACT"]) == 7))
  # SA is west of VIC, and QLD north of NSW
  xy <- centre_of(hex)
  expect_lt(xy["SA", "X"], xy["VIC", "X"])
  expect_gt(xy["QLD", "Y"], xy["NSW", "Y"])
})

# Share of regions that touch another state on the map whose hexagon touches
# that state's hexagons
border_kept <- function(hex) {
  state <- unique(ced$state)
  shape <- do.call(c, lapply(state, function(s) sf::st_union(ced[ced$state == s, ])))
  on_map <- sf::st_is_within_distance(ced, shape, 1000, sparse = FALSE)
  size <- sqrt(2 * max(as.numeric(sf::st_area(hex))) / sqrt(3))
  centre <- sf::st_centroid(sf::st_geometry(hex))
  near <- sf::st_is_within_distance(centre, dist = 1.2 * size)
  on_hex <- t(vapply(near, function(k) state %in% hex$state[k], logical(length(state))))
  other <- outer(ced$state, state, "!=")
  sum(on_map & on_hex & other) / sum(on_map & other)
}

test_that("border keeps regions on the borders between states", {
  hex <- seeded(hexmap(ced, layout_diffusion(state), gap = 0))
  kept <- seeded(hexmap(ced, layout_diffusion(state, border = 2), gap = 0))
  # Only the placement within each state changes
  for (s in unique(ced$state)) {
    expect_setequal(sf::st_geometry(kept)[kept$state == s], sf::st_geometry(hex)[hex$state == s])
  }
  expect_gt(border_kept(kept), border_kept(hex))
})

test_that("the diffusion layout keeps the outline of the map without warping", {
  hex <- hexmap(ced, layout_diffusion(state, cartogram = 0), gap = 0)
  outline <- sf::st_geometry(hexmap(ced, layout = layout_diffusion()))
  expect_setequal(sf::st_geometry(hex), outline)
  # Warping moves the outline
  hex <- hexmap(ced, layout_diffusion(state), gap = 0)
  expect_false(setequal(sf::st_geometry(hex), outline))
})

test_that("hexmap() keeps the tiles of each group contiguous", {
  set.seed(1)
  for (layout in layouts) {
    hex <- hexmap(ced, layout("state"), gap = 0)
    expect_true(all(group_pieces(hex, hex$state) == 1))

    # Each piece of a group that spans islands is contiguous
    expect_warning(
      hex <- hexmap(ced, layout("band"), gap = 0),
      NA
    )
    pieces <- group_pieces(hex, hex$band)
    expect_true(all(pieces <= 2))
    tas <- hex$state == "TAS"
    expect_true(all(group_pieces(hex[!tas, ], hex$band[!tas]) == 1))
  }
})

test_that("hexmap() keeps each group in its place", {
  set.seed(1)
  for (layout in layouts) {
    xy <- centre_of(hexmap(ced, layout("state")))
    west_of <- function(a, b) all(xy[a, "X"] < xy[b, "X"])
    north_of <- function(a, b) all(xy[a, "Y"] > xy[b, "Y"])
    expect_true(west_of("WA", c("SA", "NT", "QLD", "NSW", "VIC")))
    expect_true(west_of(c("SA", "NT"), c("QLD", "NSW")))
    expect_true(north_of(c("NT", "QLD"), c("SA", "NSW", "VIC", "TAS")))
    expect_true(north_of("NSW", c("VIC", "TAS")))
    expect_true(north_of("VIC", "TAS"))
  }
})

test_that("hexmap() lays out groups as compact blocks", {
  hex <- hexmap(ced, layout_compact(state), gap = 0)
  tas <- hex$state == "TAS"
  # The mainland has no holes
  mainland <- sf::st_union(sf::st_buffer(sf::st_geometry(hex[!tas, ]), 1))
  expect_length(sf::st_cast(mainland, "POLYGON"), 1)
  expect_length(mainland[[1]], 1)
  # Tasmania is at least one hexagon away from the mainland
  size <- sqrt(2 * max(as.numeric(sf::st_area(hex))) / sqrt(3))
  gap <- sf::st_distance(sf::st_union(hex[tas, ]), sf::st_union(hex[!tas, ]))
  expect_gt(as.numeric(gap), size / 2)
})

test_that("anchor moves compact groups", {
  set.seed(1)
  nsw <- sf::st_coordinates(sf::st_centroid(sf::st_union(ced[ced$state == "NSW", ])))
  anchor <- data.frame(state = "ACT", x = nsw[1] + 5e5, y = nsw[2])
  xy <- centre_of(hexmap(ced, layout_compact(state, anchor = anchor)))
  expect_gt(xy["ACT", "X"], xy["NSW", "X"])
})

test_that("the slice layout cuts groups apart with straight borders", {
  set.seed(1)
  hex <- hexmap(ced, layout_slice(state), gap = 0)
  expect_length(unique(sf::st_geometry(hex)), nrow(ced))
  expect_true(all(group_pieces(hex, hex$state) == 1))

  # The mainland is a block with no holes, and Tasmania is kept apart
  tas <- hex$state == "TAS"
  mainland <- sf::st_union(sf::st_buffer(sf::st_geometry(hex[!tas, ]), 1))
  expect_length(sf::st_cast(mainland, "POLYGON"), 1)
  expect_length(mainland[[1]], 1)
  # At least one empty hexagon between them
  expect_gte(tasmania_steps(hex), 1)

  xy <- centre_of(hex)
  expect_gt(xy["NT", "Y"], xy["SA", "Y"])
  expect_lt(xy["WA", "X"], xy["SA", "X"])
  expect_lt(xy["VIC", "Y"], xy["NSW", "Y"])
})

test_that("tree sets the cuts of the slice layout", {
  set.seed(1)
  tree <- list(c("WA", "NT", "SA", "TAS"), c("QLD", "NSW", "ACT", "VIC"))
  hex <- hexmap(ced, layout_slice(state, tree = tree), gap = 0)
  expect_true(all(group_pieces(hex, hex$state) == 1))
  # The western states are all west of the eastern states
  x <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(hex)))[, 1]
  west <- hex$state %in% c("WA", "NT", "SA")
  east <- hex$state %in% c("QLD", "NSW", "ACT", "VIC")
  expect_lte(max(x[west]), min(x[east]))
})

test_that("hexmap() separates groups with a gap", {
  gap <- 0.1
  hex <- seeded(hexmap(ced, layout_shape(state), gap = gap))
  states <- split(sf::st_geometry(hex), hex$state)
  between <- sf::st_distance(sf::st_union(states$ACT), sf::st_union(states$NSW))
  size <- sqrt(2 * max(as.numeric(sf::st_area(hex))) / sqrt(3))
  expect_equal(as.numeric(between), gap * size, tolerance = 1e-6)

  # Hexagons only shrink along group borders
  ungrouped <- seeded(hexmap(ced, layout_shape(state), gap = 0))
  area <- as.numeric(sf::st_area(hex)) / as.numeric(sf::st_area(ungrouped))
  expect_true(all(area <= 1 + 1e-9))
  expect_true(any(area == 1))
  expect_true(any(area < 1))
})

test_that("inputs are validated", {
  no_crs <- sf::st_set_crs(ced, NA)
  expect_error(hexmap(no_crs), "projected")
  empty <- ced[1:3, ]
  sf::st_geometry(empty)[2] <- sf::st_polygon()
  expect_error(hexmap(empty), "empty")
  compact <- function(anchor) {
    hexmap(ced, layout_compact(state, anchor = anchor))
  }
  expect_error(compact(data.frame(group = "ACT")), "columns")
  expect_error(compact(data.frame(state = "X", x = 0, y = 0)), "unknown groups: X")
  expect_error(compact(data.frame(group = "ACT", x = 0, y = 0)),
               "only have columns for levels of groups \\(`state`\\) and positions, not `group`")
  expect_error(compact(data.frame(state = c("ACT", "ACT"), x = 0, y = 0)),
               "more than once: ACT")
  slice <- function(tree) {
    hexmap(ced, layout_slice(state, tree = tree))
  }
  expect_error(slice(list(1, 2)), "nested list of group names")
  expect_error(slice(list(unique(ced$state), "X")), "unknown groups: X")
  expect_error(slice(list("WA", "NT")), "missing groups")
  expect_error(slice(list(unique(ced$state), "WA")), "more than once: WA")
  expect_error(layout_diffusion(cartogram = 2), "between 0 and 1")
  expect_error(layout_shape(shape = 2), "between 0 and 1")
  expect_error(layout_compact(border = -1), "`border`")
  expect_error(layout_diffusion(proximity = -1), "`proximity`")
  expect_error(hexmap(ced, layout = "compact"), "layout function")
})

# Ratio of the shortest to the longest edge of each hexagon
edge_ratio <- function(hex) {
  vapply(sf::st_geometry(hex), function(p) {
    xy <- p[[1]]
    edge <- sqrt(rowSums(diff(xy)^2))
    min(edge) / max(edge)
  }, numeric(1))
}

test_that("crs sets the coordinate reference system of the hexagons", {
  expect_equal(hexmap(ced_ll, crs = 3577), hexmap(ced))

  globe <- "+proj=ortho +lat_0=-25 +lon_0=134"
  hex <- hexmap(ced_ll, crs = globe)
  expect_equal(sf::st_crs(hex), sf::st_crs(globe))
  expect_gt(min(edge_ratio(hex)), 1 - 1e-6)
  # Hexagons made in another CRS are stretched by the globe
  expect_lt(min(edge_ratio(sf::st_transform(hexmap(ced), globe))), 0.99)
})

test_that("longlat input defaults to an equal-area CRS centred on the data", {
  expect_message(hex <- hexmap(ced_ll), "+proj=laea", fixed = TRUE)
  crs <- sf::st_crs(hex)
  expect_match(crs$proj4string, "+proj=laea", fixed = TRUE)
  expect_false(sf::st_is_longlat(hex))
  # The hexagons cover equal areas on the ground
  area <- as.numeric(sf::st_area(sf::st_transform(hex, "OGC:CRS84")))
  expect_lt(max(area) / min(area), 1.02)

  # Projected input keeps its CRS
  expect_no_message(hex <- hexmap(ced))
  expect_equal(sf::st_crs(hex), sf::st_crs(ced))

  # Data crossing the antimeridian is centred near it
  square <- function(x) sf::st_polygon(list(cbind(x + c(0, 1, 1, 0, 0), c(0, 0, 1, 1, 0))))
  fiji <- sf::st_sf(id = 1:4, geometry = sf::st_sfc(
    square(178), square(179), square(-180), square(-179), crs = 4326
  ))
  expect_message(hex <- hexmap(fiji), "+lon_0=", fixed = TRUE)
  lon_0 <- as.numeric(sub(".*\\+lon_0=(\\S+).*", "\\1", sf::st_crs(hex)$proj4string))
  expect_gt(abs(lon_0), 179)
})

test_that("hexmap() shares hexagons between landmasses by their regions", {
  hex <- hexmap(sf::st_geometry(ced))
  # Tasmania and the mainland get one hexagon for each of their regions
  island <- connected_components(hex_adjacency(sf::st_centroid(hex), cellsize))
  expect_equal(sort(tabulate(island)), c(sum(ced$state == "TAS"), sum(ced$state != "TAS")))
})

test_that("hexmap() handles coordinate reference systems", {
  expect_message(hex <- hexmap(ced_ll), "+proj=laea", fixed = TRUE)
  expect_false(sf::st_is_longlat(hex))
  expect_equal(sf::st_crs(hexmap(ced_ll, crs = 3577)), sf::st_crs(ced))
  expect_error(hexmap(sf::st_set_crs(ced, NA), crs = 3577),
               "must have a coordinate reference system")
})

test_that("hexmap() keeps the columns and order of rows", {
  shuffled <- ced[rev(seq_len(nrow(ced))), ]
  hex <- hexmap(shuffled, layout_compact(state))
  expect_named(hex, names(shuffled))
  expect_equal(sf::st_drop_geometry(hex), sf::st_drop_geometry(shuffled))
})

test_that("hexmap() accepts a geometry column", {
  geometry <- sf::st_geometry(ced)
  hex <- hexmap(geometry)
  expect_s3_class(hex, "sfc")
  expect_equal(hex, sf::st_geometry(hexmap(ced)))

  # Groups are columns of the map, so they need an sf object
  expect_error(hexmap(geometry, layout_compact(state)), "needs an sf object")
  expect_error(hexmap(geometry, layout_compact("state")), "needs an sf object")
  expect_equal(hexmap(geometry, layout_compact(c())), hexmap(geometry, layout_compact()))

  skip_if_not_installed("dplyr")
  with_hex <- dplyr::mutate(ced, hex = hexmap(geometry))
  expect_equal(with_hex$hex, hex)
  expect_equal(with_hex$geometry, geometry)
})

test_that("group can be a column name", {
  expect_equal(
    seeded(hexmap(ced, layout_compact("state"))),
    seeded(hexmap(ced, layout_compact(state)))
  )
  # Unknown columns are named by tidyselect
  expect_error(hexmap(ced, layout_compact("states")), "`states` doesn't exist")
  expect_error(hexmap(ced, layout_compact(stat)), "`stat` doesn't exist")
  # Renamed columns can't name the groups
  expect_error(hexmap(ced, layout_compact(c(s = state))), "rename")
})

test_that("hexmap() has no other arguments", {
  expect_error(hexmap(ced, group = state), "unused argument")
})

test_that("more inputs are validated", {
  missing_group <- ced
  missing_group$state[c(2, 5)] <- NA
  expect_error(hexmap(missing_group, layout_compact(state)),
               "missing values \\(in rows 2, 5\\)")

  expect_error(hexmap(ced[0, ]), "at least one region")
  expect_error(hexmap(data.frame(x = 1)), "sf object or a geometry column")
  expect_error(layout_compact(island_gap = "a"), "`island_gap` must be a number")
  expect_error(layout_slice(island_gap = -1), "`island_gap` must be a number")
  expect_error(layout_shape(island_spacing = 0.5), "`island_spacing` must be a whole number")
  expect_error(layout_diffusion(island_spacing = -1), "`island_spacing` must be a whole number")
  expect_error(layout_compact(island_spacing = Inf), "`island_spacing` must be a whole number")
  expect_error(hexmap(ced, island_gap = 1), "unused argument")
  expect_error(hexmap(ced, gap = -0.1), "`gap` must be numbers")
  expect_error(hexmap(ced, gap = 1.5), "`gap` must be numbers")
  expect_error(hexmap(ced, gap = "a"), "`gap` must be numbers")
  expect_error(hexmap(ced, layout_compact(state), gap = c(0.1, 0.2)),
               "one for each of the 1 levels")

  # Without groups there are no borders, so gap has no effect
  expect_equal(hexmap(ced, layout_compact(), gap = 0.2), hexmap(ced, layout_compact(), gap = 0))
  # and gives no error for its number of values
  expect_equal(hexmap(ced, layout_compact(), gap = c(0.2, 0.1)), hexmap(ced, layout_compact()))
})

test_that("nested groups are contiguous at every level, within their outer groups", {
  set.seed(1)
  for (layout in layouts) {
    nested <- hexmap(ced, layout(c("state", "half")), gap = 0)
    expect_true(all(group_pieces(nested, nested$state) == 1))
    expect_true(all(group_pieces(nested, paste(nested$state, nested$half)) == 1))
  }
  # Layouts that place the outer groups first keep their hexagons
  for (layout in list(layout_shape, layout_diffusion, layout_compact)) {
    outer <- seeded(hexmap(ced, layout(state), gap = 0))
    nested <- seeded(hexmap(ced, layout(c(state, half)), gap = 0))
    for (s in unique(ced$state)) {
      expect_setequal(sf::st_geometry(nested)[ced$state == s],
                      sf::st_geometry(outer)[ced$state == s])
    }
  }
})

test_that("nested groups are selected columns, outermost first", {
  nested <- seeded(hexmap(ced, layout_compact(c(state, half))))
  expect_equal(seeded(hexmap(ced, layout_compact(c("state", "half")))), nested)
  cols <- c("state", "half")
  expect_equal(seeded(hexmap(ced, layout_compact(all_of(cols)))), nested)
  # The order of the selection is the order of the levels
  groups <- layout_compact(c(half, state))(layout_regions(ced))$groups
  expect_named(groups, c("half", "state"))
})

test_that("anchor moves outer and inner groups", {
  set.seed(1)
  nsw <- sf::st_coordinates(sf::st_centroid(sf::st_union(ced[ced$state == "NSW", ])))
  # The northern half of NSW anchored south of NSW
  anchor <- data.frame(state = "NSW", half = "north", x = nsw[1], y = nsw[2] - 5e5)
  for (layout in list(layout_compact, layout_slice)) {
    # Without border repair, which would move it back towards QLD
    hex <- hexmap(ced, layout(c(state, half), anchor = anchor, iterations = 0), gap = 0)
    nsw_hex <- hex[hex$state == "NSW", ]
    y <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(nsw_hex)))[, 2]
    expect_lt(mean(y[nsw_hex$half == "north"]), mean(y[nsw_hex$half == "south"]))
    expect_true(all(group_pieces(hex, paste(hex$state, hex$half)) == 1))
  }

  # A row with a missing inner level anchors the outer group, like a row
  # without the inner column
  outer <- data.frame(state = "ACT", x = nsw[1] + 5e5, y = nsw[2])
  missing_inner <- data.frame(state = "ACT", half = NA, x = nsw[1] + 5e5, y = nsw[2])
  hex <- seeded(hexmap(ced, layout_compact(c(state, half), anchor = outer)))
  expect_equal(seeded(hexmap(ced, layout_compact(c(state, half), anchor = missing_inner))),
               hex)
  xy <- centre_of(hex)
  expect_gt(xy["ACT", "X"], xy["NSW", "X"])

  # Both levels at once
  both <- data.frame(state = c("ACT", "NSW"), half = c(NA, "north"),
                     x = c(nsw[1] + 5e5, nsw[1]), y = c(nsw[2], nsw[2] - 5e5))
  hex <- hexmap(ced, layout_slice(c(state, half), anchor = both))
  expect_gt(centre_of(hex)["ACT", "X"], centre_of(hex)["NSW", "X"])
})

test_that("anchors of nested groups are validated", {
  compact <- function(anchor) hexmap(ced, layout_compact(c(state, half), anchor = anchor))
  expect_error(compact(data.frame(state = "NSW", half = "west", x = 0, y = 0)),
               "unknown groups: \\(NSW, west\\)")
  expect_error(compact(data.frame(half = "north", x = 0, y = 0)),
               "column for the outermost groups \\(`state`\\)")
  expect_error(compact(data.frame(state = c("NSW", NA), half = c(NA, "north"), x = 0, y = 0)),
               "missing values only for inner levels")
  expect_error(compact(data.frame(state = "NSW", half = c("north", "north"), x = 0, y = 0)),
               "more than once: \\(NSW, north\\)")
})

test_that("tree can cut inner groups, named by their outer group", {
  others <- setdiff(unique(ced$state), c("WA", "NSW"))
  tree <- list("WA", list(NSW = list("north", "south"), others))
  hex <- hexmap(ced, layout_slice(c(state, half), tree = tree), gap = 0)
  expect_true(all(group_pieces(hex, paste(hex$state, hex$half)) == 1))
  # A vector of inner groups is cut automatically, as without naming NSW
  auto <- list("WA", list(NSW = c("north", "south"), others))
  expect_equal(seeded(hexmap(ced, layout_slice(c(state, half), tree = auto))),
               seeded(hexmap(ced, layout_slice(c(state, half),
                                               tree = list("WA", list("NSW", others))))))

  slice <- function(tree) hexmap(ced, layout_slice(c(state, half), tree = tree))
  expect_error(slice(list("WA", list(NSW = list("north", "west"), others))),
               "unknown groups within NSW: west")
  expect_error(slice(list("WA", list(NSW = "north", others))),
               "missing groups within NSW: south")
  expect_error(layout_slice(tree = list("WA", NSW = list("north", "north"))),
               "more than once within NSW: north")
  expect_error(layout_slice(tree = list("WA", "NSW", NSW = "north")),
               "more than once: NSW")
  expect_error(layout_slice(tree = list("WA", c(NSW = "north"))),
               "nested list of group names")
  expect_error(hexmap(ced, layout_slice(state, tree = list("WA", list(NSW = "north", others)))),
               "`state` is the innermost level")
  expect_error(slice(list("WA", list(north = "NSW", others))), "unknown groups: north")
})

test_that("gap can differ between levels of nested groups", {
  set.seed(1)
  layout <- layout_compact(c(state, half))
  hex <- hexmap(ced, layout, gap = c(0.2, 0.05))
  size <- sqrt(2 * max(as.numeric(sf::st_area(hex))) / sqrt(3))
  between <- function(a, b) {
    as.numeric(sf::st_distance(sf::st_union(sf::st_geometry(hex)[a]),
                               sf::st_union(sf::st_geometry(hex)[b])))
  }
  nsw <- hex$state == "NSW"
  expect_equal(between(hex$state == "ACT", nsw), 0.2 * size, tolerance = 1e-6)
  expect_equal(between(nsw & hex$half == "north", nsw & hex$half == "south"),
               0.05 * size, tolerance = 1e-6)

  # A border between outer groups takes the largest gap of any level
  hex <- hexmap(ced, layout, gap = c(0.05, 0.2))
  nsw <- hex$state == "NSW"
  expect_equal(between(hex$state == "ACT", nsw), 0.2 * size, tolerance = 1e-6)
  # Without a gap between inner groups, only the outer groups are separated
  hex <- hexmap(ced, layout, gap = c(0.2, 0))
  nsw <- hex$state == "NSW"
  expect_equal(between(nsw & hex$half == "north", nsw & hex$half == "south"), 0)
})

test_that("every layout returns the standard result", {
  regions <- layout_regions(ced)
  for (layout in list(layout_shape(c(state, half)), layout_diffusion(state),
                      layout_compact(state), layout_slice(c(state, half)),
                      layout_compact())) {
    result <- layout(regions)
    expect_named(result, c("tile", "groups", "cellsize", "landmass"))
    expect_identical(as_layout_result(result, regions), result)
    # The hexagons are cellsize wide
    area <- as.numeric(sf::st_area(result$tile))
    expect_equal(area, rep(sqrt(3) / 2 * result$cellsize^2, nrow(ced)), tolerance = 1e-6)
    # Tasmania is a separate landmass
    expect_length(unique(result$landmass), 2)
  }
  expect_null(layout_compact()(regions)$groups)
  expect_named(layout_slice(c(state, half))(regions)$groups, c("state", "half"))
})

test_that("custom layouts return a list with the hexagons, groups, cellsize and landmasses", {
  compact <- layout_compact(state)
  plain <- function(regions) {
    result <- compact(regions)
    list(tile = result$tile, groups = NULL, cellsize = result$cellsize,
         landmass = result$landmass)
  }
  expect_equal(seeded(hexmap(ced, plain)), seeded(hexmap(ced, compact, gap = 0)))
  # Groups returned by the layout are separated by gaps
  grouped <- function(regions) {
    result <- plain(regions)
    result$groups <- regions$data["state"]
    result
  }
  expect_equal(seeded(hexmap(ced, grouped)), seeded(hexmap(ced, compact)))

  # The example of a custom layout in ?layouts
  layout_row <- function(regions) {
    size <- regions$cellsize
    x <- sf::st_coordinates(sf::st_point_on_surface(regions$geometry))[, 1]
    groups <- regions$data["state"]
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
  hex <- hexmap(ced, layout_row, gap = 0)
  expect_length(unique(sf::st_geometry(hex)), nrow(ced))
  expect_true(all(group_pieces(hex, hex$state) == 1))
  # The gap is a fraction of the cellsize the layout gives
  hex <- hexmap(ced, layout_row, gap = 0.2)
  states <- split(sf::st_geometry(hex), hex$state)
  between <- sf::st_distance(sf::st_union(states$NSW), sf::st_union(states$NT))
  expect_equal(as.numeric(between), 0.2 * cellsize, tolerance = 1e-6)
})

test_that("the results of custom layouts are validated", {
  # The compact layout with one element of its result replaced
  replace <- function(name, value) {
    function(regions) {
      result <- layout_compact(state)(regions)
      result[name] <- list(if (is.function(value)) value(result) else value)
      result
    }
  }
  expect_error(hexmap(ced, function(regions) 1), "must return a list with elements")
  expect_error(hexmap(ced, function(regions) layout_compact()(regions)$tile),
               "must return a list with elements")
  expect_error(hexmap(ced, function(regions) layout_compact()(regions)[c("tile", "cellsize")]),
               "missing `groups`, `landmass`")
  expect_error(hexmap(ced, replace("gap", 0.1)), "unknown elements: `gap`")
  expect_error(hexmap(ced, replace("tile", 1)), "`tile` of a layout must be")
  expect_error(hexmap(ced, replace("tile", function(result) result$tile[1:3])),
               "one hexagon for each region")
  expect_error(hexmap(ced, replace("tile", function(result) sf::st_set_crs(result$tile, NA))),
               "in the CRS of `regions\\$geometry`")
  expect_error(hexmap(ced, replace("groups", 1)), "must be `NULL` or a data frame")
  expect_error(hexmap(ced, replace("groups", data.frame(state = rep(NA, nrow(ced))))),
               "must not contain missing values")
  expect_error(hexmap(ced, replace("cellsize", -1)), "`cellsize` of a layout")
  expect_error(hexmap(ced, replace("cellsize", c(1, 2))), "`cellsize` of a layout")
  expect_error(hexmap(ced, replace("landmass", 1)), "`landmass` of a layout")
  expect_error(hexmap(ced, replace("point", matrix(0, 2, 2))), "unknown elements: `point`")
})


test_that("every layout tiles landmasses by island_gap, island_spacing apart", {
  regions <- layout_regions(ced)
  n_tas <- sum(ced$state == "TAS")
  for (layout in list(layout_shape, layout_diffusion, layout_compact, layout_slice)) {
    # Tasmania is a separate landmass with a hexagon for each of its regions
    result <- layout(state)(regions)
    expect_equal(sort(tabulate(result$landmass)), c(n_tas, nrow(ced) - n_tas))
    expect_gte(tasmania_steps(hexmap(ced, layout(state), gap = 0)), 1)
    # Further apart with more spacing
    expect_gte(tasmania_steps(hexmap(ced, layout(state, island_spacing = 3), gap = 0)), 3)
    # With 0, they can touch, but are still tiled separately
    result <- layout(state, island_spacing = 0)(regions)
    expect_equal(sort(tabulate(result$landmass)), c(n_tas, nrow(ced) - n_tas))
    # All land is tiled together without an island gap
    result <- layout(state, island_gap = Inf)(regions)
    expect_equal(unique(result$landmass), 1)
    # Bass Strait is under a hexagon wide on this map, so a gap of one
    # hexagon joins Tasmania to the mainland
    expect_equal(unique(layout(island_gap = 1)(regions)$landmass), 1)
  }
})

test_that("border repair keeps the hexagons of each landmass", {
  set.seed(1)
  # Without spacing, the hexagons of Tasmania can touch those of the mainland,
  # but groups only swap hexagons with groups on the same landmass
  tas <- ced$state == "TAS"
  for (layout in list(layout_shape, layout_compact, layout_slice)) {
    hex <- hexmap(ced, layout(band, island_spacing = 0), gap = 0)
    unrepaired <- hexmap(ced, layout(band, island_spacing = 0, iterations = 0), gap = 0)
    expect_setequal(sf::st_geometry(hex)[tas], sf::st_geometry(unrepaired)[tas])
  }
})

test_that("custom layouts can use the landmasses of the built-in layouts", {
  regions <- layout_regions(ced)
  expect_equal(regions$landmasses()$landmass, layout_compact()(regions)$landmass)
  expect_equal(regions$landmasses(Inf)$landmass, rep(1L, nrow(ced)))
  expect_error(regions$landmasses(-1), "`island_gap` must be a number")
})

test_that("border repair is random, and repeats with set.seed()", {
  layout <- layout_compact(state)
  set.seed(1)
  before <- .Random.seed
  hex <- hexmap(ced, layout)
  expect_false(identical(.Random.seed, before))
  expect_equal(seeded(hexmap(ced, layout)), hex)
  # Without groups, or without repair, layouts use no random numbers
  for (layout in list(layout_shape(), layout_compact(), layout_slice(state, iterations = 0))) {
    before <- .Random.seed
    hexmap(ced, layout)
    expect_identical(.Random.seed, before)
  }
})

test_that("the weights of border repair and the shape layout are used", {
  set.seed(1)
  # Without the contact weight, repair doesn't fix the contacts between blocks
  free <- hexmap(ced, layout_compact(state, contact = 0), gap = 0)
  expect_gt(length(setdiff(touching(free), borders)) + length(setdiff(borders, touching(free))), 0)
  expect_true(all(group_pieces(free, free$state) == 1))
  # The weights of the shape layout change its hexagons
  shaped <- seeded(hexmap(ced, layout_shape(state, iterations = 0), gap = 0))
  copied <- seeded(hexmap(ced, layout_shape(state, copy = 0, coast = 0, iterations = 0), gap = 0))
  expect_false(isTRUE(all.equal(shaped, copied)))
})
