election <- sf::st_transform(aus_election_2025, 3577)

test_that("layout functions passed without calling them are detected", {
  expect_error(hexmap(election, layout_compact), "Did you mean `layout_compact\\(\\)`")
  expect_error(check_layout(layout_shape), "Did you mean `layout_shape\\(\\)`")
  expect_error(check_layout(hexmap::layout_slice), "Did you mean `layout_slice\\(\\)`")
  layout <- layout_diffusion
  expect_error(check_layout(layout), "`layout` must be a layout function")
  expect_error(check_layout(function() 1), "one argument, `regions`")
  expect_error(check_layout(function(geometry, group, land, cellsize) NULL),
               "one argument, `regions`")
})

test_that("layout functions and custom layouts pass check_layout()", {
  for (layout in list(layout_shape(), layout_diffusion(), layout_compact(),
                      layout_slice())) {
    expect_silent(check_layout(layout))
  }
  expect_silent(check_layout(function(regions) NULL))
  expect_silent(check_layout(function(regions, extra = 1) NULL))
  expect_silent(check_layout(function(...) NULL))
})

test_that("layout arguments use the shared names", {
  repair <- c("iterations", "contact", "compactness", "position", "border")
  island <- c("island_gap", "island_spacing")
  expect_named(formals(layout_diffusion),
               c("group", "cartogram", "resolution", "proximity", repair, island))
  expect_named(formals(layout_shape),
               c("group", "shape", "copy", "coast", "resolution", repair, island))
  expect_named(formals(hexmap), c("object", "layout", "gap", "crs"))
  expect_named(formals(layout_compact), c("group", "anchor", repair, island))
  expect_named(formals(layout_slice), c("group", "tree", "anchor", repair, island))
  # Shared arguments have the same default in every layout
  for (layout in list(layout_shape, layout_diffusion, layout_compact, layout_slice)) {
    expect_equal(formals(layout)[c(repair, island)],
                 formals(layout_shape)[c(repair, island)])
  }
  expect_error(layout_diffusion(alpha = 0.5), "unused argument")
  expect_error(layout_shape(blend = 0.5), "unused argument")
})

test_that("layout arguments are validated when the layout is created", {
  expect_error(layout_diffusion(cartogram = -0.1), "`cartogram` must be a number between 0 and 1")
  expect_error(layout_shape(shape = 1.5), "`shape` must be a number between 0 and 1")
  expect_error(layout_shape(resolution = 8), "`resolution`")
  for (layout in list(layout_shape, layout_diffusion, layout_compact, layout_slice)) {
    expect_error(layout(iterations = -1), "`iterations` must be a number")
    expect_error(layout(iterations = Inf), "`iterations` must be finite")
    expect_error(layout(border = -1), "`border` must be a number")
    expect_error(layout(contact = -1), "`contact` must be a number")
    expect_error(layout(compactness = "a"), "`compactness` must be a number")
    expect_error(layout(position = NA), "`position` must be a number")
  }
  expect_error(layout_shape(copy = 1.5), "`copy` must be a number between 0 and 1")
  expect_error(layout_shape(coast = -1), "`coast` must be a number")
  expect_error(layout_compact(anchor = c(x = 1, y = 2)), "`anchor` must be an sf object of points")
  expect_error(layout_slice(anchor = data.frame(group = "ACT", x = "a", y = 1)),
               "`x` and `y` must be numbers")
  expect_error(layout_slice(tree = 1:3), "`tree` must be a nested list of group names")
  expect_error(layout_slice(tree = list("WA", list("WA", "NT"))), "more than once: WA")
})

test_that("anchor and tree groups are checked against the map's groups", {
  anchor <- data.frame(state = "Atlantis", x = 0, y = 0)
  expect_error(hexmap(election, layout_compact(state, anchor = anchor)),
               "unknown groups: Atlantis")
  expect_error(hexmap(election, layout_slice(state, tree = list("WA", "NT"))),
               "missing groups")
})

test_that("layouts with renamed arguments run on the bundled data", {
  hex <- hexmap(election, layout_diffusion(state, cartogram = 0.5, resolution = 64))
  expect_equal(nrow(hex), nrow(election))
  expect_length(unique(sf::st_geometry(hex)), nrow(election))

  nsw <- sf::st_coordinates(sf::st_centroid(sf::st_union(election[election$state == "NSW", ])))
  anchor <- data.frame(state = "ACT", x = nsw[1] + 5e5, y = nsw[2])
  hex <- hexmap(election, layout_compact(state, anchor = anchor), gap = 0)
  centre <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(hex)))[, 1]
  expect_gt(mean(centre[hex$state == "ACT"]), mean(centre[hex$state == "NSW"]))
})

test_that("groups are evaluated when the layout is used", {
  # Created before the data exists, and reused across maps
  layout <- layout_compact(state)
  expect_equal(nrow(hexmap(election, layout)), nrow(election))
  expect_equal(nrow(hexmap(election[election$state != "WA", ], layout)),
               sum(election$state != "WA"))
  # Columns selected by tidyselect
  cols <- "state"
  same <- seeded(hexmap(election, layout))
  expect_equal(seeded(hexmap(election, layout_compact(all_of(cols)))), same)
  expect_equal(seeded(hexmap(election, layout_compact(starts_with("sta")))), same)
})

test_that("the tree of a slice layout names outer groups, which are cut into inner groups", {
  election$area <- ifelse(election$division %in% c("Sydney", "Melbourne"), "city", "country")
  tree <- list("WA", list(list("NT", "SA"), list("QLD", "NSW", "ACT", "VIC")), "TAS")
  hex <- hexmap(election, layout_slice(c(state, area), tree = tree))
  expect_equal(nrow(hex), nrow(election))
  expect_error(hexmap(election, layout_slice(c(state, area), tree = list("city", "country"))),
               "unknown groups")
})

test_that("an empty selection of groups is no groups", {
  ungrouped <- hexmap(election, layout_compact())
  expect_equal(hexmap(election, layout_compact(NULL)), ungrouped)
  expect_equal(hexmap(election, layout_compact(c())), ungrouped)
  expect_equal(hexmap(election, layout_compact(all_of(character()))), ungrouped)
})

test_that("anchor can be an sf object of points, transformed to the CRS of the hexagons", {
  point <- sf::st_sfc(sf::st_point(c(153, -33)), crs = 4326)
  anchor <- sf::st_sf(state = "ACT", geometry = point)
  xy <- sf::st_coordinates(sf::st_transform(point, 3577))
  plain <- data.frame(state = "ACT", x = xy[1], y = xy[2])
  expect_equal(seeded(hexmap(election, layout_compact(state, anchor = anchor))),
               seeded(hexmap(election, layout_compact(state, anchor = plain))))
  expect_equal(seeded(hexmap(election, layout_slice(state, anchor = anchor))),
               seeded(hexmap(election, layout_slice(state, anchor = plain))))

  expect_error(layout_compact(anchor = sf::st_set_crs(anchor, NA)),
               "`anchor` must have a coordinate reference system")
  line <- sf::st_sf(state = "ACT", geometry = sf::st_sfc(
    sf::st_linestring(rbind(c(150, -33), c(153, -33))), crs = 4326))
  expect_error(layout_compact(anchor = line), "must be points")
})

test_that("anchor and tree need groups", {
  anchor <- data.frame(state = "ACT", x = 0, y = 0)
  expect_error(hexmap(election, layout_compact(anchor = anchor)), "needs groups")
  expect_error(hexmap(election, layout_slice(tree = list("WA", "NT"))), "needs groups")
})
