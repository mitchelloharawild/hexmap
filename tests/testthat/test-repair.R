# A block of hexagons, 1 wide, with their neighbours
block <- function(columns, rows) {
  xy <- as.matrix(expand.grid(x = seq_len(columns), y = seq_len(rows)))
  xy <- cbind(xy[, 1] + (xy[, 2] %% 2) / 2, xy[, 2] * sqrt(3) / 2)
  near <- as.matrix(stats::dist(xy)) < 1.2
  diag(near) <- FALSE
  list(xy = xy, adjacent = lapply(seq_len(nrow(xy)), function(i) unname(which(near[i, ]))))
}

# Which pieces touch
contacts <- function(label, adjacent, n = max(label)) {
  touch <- matrix(FALSE, n, n)
  for (i in seq_along(label)) touch[label[i], label[adjacent[[i]]]] <- TRUE
  diag(touch) <- FALSE
  touch
}

test_that("border repair makes pieces touch only where they should", {
  hex <- block(12, 9)
  # Three bands, where the first and last should touch
  label <- rep(1:3, each = 36)
  neighbour <- matrix(TRUE, 3, 3)
  diag(neighbour) <- FALSE
  expect_false(contacts(label, hex$adjacent)[1, 3])
  new <- seeded(anneal_borders(label, hex$adjacent, hex$xy, neighbour, 5000))
  expect_identical(contacts(new, hex$adjacent), neighbour)
  expect_identical(tabulate(new), tabulate(label))
  for (p in 1:3) expect_equal(max(connected_components(hex$adjacent, which(new == p))), 1)

  # Four quarters, where only one pair of opposite corners should touch
  label <- 1L + (hex$xy[, 1] > 6.6) + 2L * (hex$xy[, 2] > 4)
  neighbour <- matrix(TRUE, 4, 4)
  diag(neighbour) <- FALSE
  for (apart in list(c(1, 4), c(2, 3))) {
    allowed <- neighbour
    allowed[rbind(apart, rev(apart))] <- FALSE
    new <- seeded(anneal_borders(label, hex$adjacent, hex$xy, allowed, 5000))
    expect_identical(contacts(new, hex$adjacent), allowed)
  }
})

test_that("border repair follows the costs of a layout", {
  hex <- block(10, 6)
  label <- rep(1:2, each = 30)
  neighbour <- matrix(c(FALSE, TRUE, TRUE, FALSE), 2)
  # The pieces are cheapest side by side, rather than one above the other
  cost <- cbind(hex$xy[, 1], -hex$xy[, 1])
  new <- seeded(anneal_borders(label, hex$adjacent, hex$xy, neighbour, 20000, cost = cost))
  total <- function(label) sum(cost[cbind(seq_along(label), label)])
  expect_lt(total(new), total(rep(rep(1:2, each = 5), 6)) + 5)
})

test_that("border repair leaves pieces that can't swap, and their random numbers", {
  hex <- block(6, 4)
  label <- rep(1:2, each = 12)
  neighbour <- matrix(c(FALSE, TRUE, TRUE, FALSE), 2)
  set.seed(1)
  before <- .Random.seed
  expect_identical(anneal_borders(label, hex$adjacent, hex$xy, neighbour, 0), label)
  expect_identical(anneal_borders(label, hex$adjacent, hex$xy, neighbour, 100,
                                  swappable = diag(2) == 1), label)
  expect_identical(.Random.seed, before)
  # Swaps use R's random numbers, and move them on
  one <- seeded(anneal_borders(label, hex$adjacent, hex$xy, !neighbour, 500))
  expect_false(identical(.Random.seed, before))
  expect_identical(seeded(anneal_borders(label, hex$adjacent, hex$xy, !neighbour, 500)), one)
})
