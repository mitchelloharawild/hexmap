# Tiles a map warped by a flow-based cartogram, so that each group keeps its
# shape and the borders between groups. The (simplified) shape of each group
# is warped so that its area is area^(1 - cartogram) * size^cartogram, where size is
# the area in proportion to its number of regions, so that cartogram moves from
# the real map (0) to a cartogram (1). The hexagons tile the warped
# landmasses, and are split between groups along the warped borders.
#
# Returns the tile of each region, the width of the hexagons (cellsize), the
# warped point that each region was allocated from (point), and the function
# that warps geometries (warp), both used by repair_groups().
#' @importFrom sf st_area st_coordinates st_make_valid st_point_on_surface
#' @importFrom sf st_union
diffusion_tiles <- function(geometry, group, land, cellsize, cartogram = 0.75,
                            resolution = 256, proximity = 0.1, spacing = 1) {
  id <- as.integer(factor(group, exclude = NULL))
  shape <- do.call(c, lapply(split(geometry, id), st_union))
  shape <- simplify_polygons(shape, cellsize / 10)
  area <- as.numeric(st_area(shape))
  size <- tabulate(id) / length(id) * sum(area)
  target <- area^(1 - cartogram) * size^cartogram
  target <- target / sum(target)

  maps <- list()
  warped <- shape
  if (cartogram > 0) {
    equalised <- warp_to_target(shape, target, length(id), group_labels(group),
                                resolution, tolerance = 0.5)
    maps <- equalised$maps
    warped <- equalised$warped
  }
  warp <- function(x) {
    for (f in maps) x <- map_coordinates(x, f)
    x
  }

  # Without warping, the landmasses are tiled as they are
  land_shape <- land$geometry
  if (length(maps)) {
    land_shape <- simplify_polygons(land_shape, cellsize / 10)
    land_shape <- st_make_valid(warp(land_shape))
    cellsize <- hex_cellsize(land_shape, length(geometry))
  }
  point <- warp(st_point_on_surface(geometry))
  n <- tabulate(land$landmass, nbins = length(land_shape))
  grid <- landmass_grid(land_shape, n, cellsize, spacing)
  index <- allocate_tiles(point, grid$tile, group, land$landmass, grid$landmass,
                          warped[id], proximity, cellsize)
  list(tile = grid$tile[index], cellsize = cellsize,
       point = st_coordinates(point)[, 1:2, drop = FALSE], warp = warp)
}

# Repeats the warp of flow_map() until the area of every shape is within
# tolerance hexagons of its target (a share of the total area, which n_region
# hexagons cover), for at most passes. Flowing around steps in density turns
# small areas next to them, so the first passes, which move the map most, blur
# the density more. The later passes resolve small shapes.
#
# It warns if it stops with a shape far from its target: under half or over
# twice as large, by at least half a hexagon. Smaller differences don't matter,
# as the hexagons are split between groups with exactly their number of
# regions. label is the name of each shape.
#
# Returns the functions of each pass that move coordinates (maps), and the
# warped shapes (warped).
#' @importFrom sf st_area st_make_valid
warp_to_target <- function(shape, target, n_region, label, resolution,
                           tolerance, passes = 8) {
  maps <- list()
  warped <- shape
  repeat {
    area <- as.numeric(st_area(warped))
    share <- area / sum(area)
    error <- abs(share - target) * n_region
    if (max(error) < tolerance || length(maps) == passes) break
    f <- flow_map(warped, target * sum(area), resolution,
                  blur = max(4 / 2^length(maps), 0.5))
    warped <- st_make_valid(map_coordinates(warped, f))
    maps <- c(maps, f)
  }

  ratio <- share / target
  far <- which(error >= 0.5 & (ratio < 0.5 | ratio > 2))
  if (length(far)) {
    furthest <- far[which.max(abs(log(ratio[far])))]
    warning("Could not warp every group to its target area. The furthest, `",
            label[furthest], "`, has ", signif(100 * ratio[furthest], 2),
            "% of its target area. Try a larger `resolution`.", call. = FALSE)
  }
  list(maps = maps, warped = warped)
}

# The name of each group, in the order of as.integer(factor(group))
group_labels <- function(group) {
  levels(factor(group, exclude = NULL))
}

# Finds the flow-based cartogram (Gastner, Seguy & More, 2018) that resizes
# each shape to its target area. The density of each shape (target over area)
# is rasterised onto a square grid, with the mean density elsewhere, and
# blurred (by blur, in grid cells) so that the grid can resolve its steps.
# Density then flows from its starting value to the mean, changing linearly
# over time (from 0 to 1), so the flux is the same at every time and is found
# by solving a single Poisson equation (with the Fourier transform). Points of
# a regular grid of tracers are moved with the flow (flux over density), and
# other points are moved by interpolating between the tracers.
#
# As the density at any time is a mix of the starting density (kept above 0)
# and the mean, dividing by it is safe however much denser one shape is than
# another.
#
# Returns a function that moves a matrix of coordinates.
#' @importFrom sf st_as_sf st_bbox st_crs
flow_map <- function(shape, target, resolution = 256, padding = 0.75, blur = 1) {
  n <- resolution
  area <- as.numeric(st_area(shape))
  bbox <- st_bbox(shape)
  width <- max(bbox[3] - bbox[1], bbox[4] - bbox[2]) * (1 + 2 * padding)
  x0 <- (bbox[1] + bbox[3]) / 2 - width / 2
  y0 <- (bbox[2] + bbox[4]) / 2 - width / 2
  h <- width / n

  # The density of each grid cell, in units of the mean
  centre <- expand.grid(x = x0 + (seq_len(n) - 0.5) * h,
                        y = y0 + (seq_len(n) - 0.5) * h)
  centre <- st_as_sf(centre, coords = c("x", "y"), crs = st_crs(shape))
  density <- rasterise_density(shape, target / area, sum(target) / sum(area), centre, h)
  density <- matrix(density / mean(density), n, n)

  # The blurred density (in units of its mean), and the flux that evens it
  # out: the gradient of a potential whose Laplacian is the density less its
  # mean. The highest frequency has no gradient on the grid.
  k <- 2 * pi * c(0:(n / 2), -((n / 2 - 1):1)) / n
  k2 <- outer(k^2, k^2, "+")
  spectrum <- stats::fft(density) * exp(-k2 * blur^2 / 2) / n^2
  density <- Re(stats::fft(spectrum, inverse = TRUE))
  # A narrow blur leaves some ringing, below 0 next to very dense shapes
  density <- pmax(density, 1e-3)
  k[n / 2 + 1] <- 0
  kx <- matrix(k, n, n)
  ky <- t(kx)
  k2[1] <- Inf
  # Both directions of the flux are real, so they are packed as x + iy
  flux <- stats::fft((ky - 1i * kx) * spectrum / k2, inverse = TRUE)
  field <- list(x = Re(flux), y = Im(flux), density = density)
  velocity <- function(x, y, t) {
    at <- interpolate_grid(field, x, y)
    density <- (1 - t) * at$density + t
    list(x = at$x / density, y = at$y / density)
  }

  # Move a tracer at every other grid point with midpoint steps. Steps are
  # shortened until the velocity at the midpoint moves no tracer more than a
  # tenth of a cell from where the velocity at the start would.
  m <- n / 2
  gx <- matrix(2 * (seq_len(m) - 1), m, m)
  gy <- t(gx)
  x <- as.vector(gx)
  y <- as.vector(gy)
  t <- 0
  dt <- 0.01
  while (t < 1) {
    dt <- min(dt, 1 - t)
    start <- velocity(x, y, t)
    middle <- velocity(x + start$x * dt / 2, y + start$y * dt / 2, t + dt / 2)
    error <- max(abs(start$x - middle$x), abs(start$y - middle$y)) * dt
    if (error > 0.1 && dt > 1e-5) {
      dt <- dt / 2
      next
    }
    x <- x + middle$x * dt
    y <- y + middle$y * dt
    t <- t + dt
    if (error < 0.04) dt <- dt * 1.5
  }
  moved <- list(x = matrix(x, m, m) - gx, y = matrix(y, m, m) - gy)

  function(xy) {
    shift <- interpolate_grid(moved, ((xy[, 1] - x0) / h - 0.5) / 2,
                              ((xy[, 2] - y0) / h - 0.5) / 2)
    cbind(xy[, 1] + shift$x * h, xy[, 2] + shift$y * h)
  }
}

# The density of each grid cell (with centres centre and width h): that of the
# shape containing its centre, or else elsewhere. Shapes that are small
# relative to the cells can miss every centre, so the cells near them are a
# mix of the shapes by the area of the cell that each covers.
#' @importFrom sf st_area st_bbox st_buffer st_coordinates st_intersection
#' @importFrom sf st_intersects
rasterise_density <- function(shape, density, elsewhere, centre, h, small = 16) {
  owner <- vapply(st_intersects(centre, shape), function(i) c(i, NA)[1], integer(1))
  cell <- ifelse(is.na(owner), elsewhere, density[owner])

  xy <- st_coordinates(centre)
  near <- lapply(which(as.numeric(st_area(shape)) < small * h^2), function(s) {
    bbox <- st_bbox(shape[s])
    which(xy[, 1] > bbox[1] - h / 2 & xy[, 1] < bbox[3] + h / 2 &
            xy[, 2] > bbox[2] - h / 2 & xy[, 2] < bbox[4] + h / 2)
  })
  near <- unique(unlist(near))
  if (!length(near)) return(cell)
  square <- st_buffer(st_geometry(centre)[near], h / 2, endCapStyle = "SQUARE")
  overlap <- st_intersection(square, shape)
  part <- attr(overlap, "idx")
  covered <- matrix(0, length(near), length(shape))
  covered[part] <- as.numeric(st_area(overlap)) / h^2
  # Shapes that were simplified separately can overlap slightly
  covered <- covered / pmax(rowSums(covered), 1)
  cell[near] <- drop(covered %*% density) + (1 - rowSums(covered)) * elsewhere
  cell
}

# Bilinear interpolation of each of a list of square grids (of the same size)
# at (0 based) grid coordinates
interpolate_grid <- function(grids, x, y) {
  n <- nrow(grids[[1]])
  x <- pmin(pmax(x, 0), n - 1.001)
  y <- pmin(pmax(y, 0), n - 1.001)
  i <- floor(x)
  j <- floor(y)
  fx <- x - i
  fy <- y - j
  k <- i + j * n + 1
  lapply(grids, function(m) {
    (m[k] * (1 - fx) + m[k + 1] * fx) * (1 - fy) +
      (m[k + n] * (1 - fx) + m[k + n + 1] * fx) * fy
  })
}

# Moves every vertex of a geometry with a function of a coordinate matrix
#' @importFrom sf st_crs st_sfc
map_coordinates <- function(geometry, f) {
  move <- function(m) {
    m[, 1:2] <- f(m[, 1:2, drop = FALSE])
    m
  }
  st_sfc(lapply(geometry, function(x) {
    if (is.matrix(x)) return(structure(move(x), class = class(x)))
    if (is.numeric(x)) return(structure(move(matrix(x, 1))[1, ], class = class(x)))
    structure(rapply(unclass(x), move, classes = "matrix", how = "replace"),
              class = class(x))
  }), crs = st_crs(geometry))
}

# Simplifies each polygon separately, as GEOS simplifies the polygons of a
# multipolygon in an order that can differ between runs (giving different
# results)
#' @importFrom sf st_cast st_crs st_make_valid st_sfc st_simplify st_union
simplify_polygons <- function(geometry, tolerance) {
  do.call(c, lapply(geometry, function(x) {
    x <- st_cast(st_sfc(x, crs = st_crs(geometry)), "POLYGON")
    x <- st_simplify(x, preserveTopology = TRUE, dTolerance = tolerance)
    st_union(st_make_valid(x))
  }))
}
