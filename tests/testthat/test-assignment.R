# Every order of 1:n, as the rows of a matrix
permutations <- function(n) {
  if (n < 2) return(matrix(seq_len(n), 1))
  smaller <- permutations(n - 1)
  do.call(rbind, lapply(seq_len(n), function(first) {
    cbind(first, matrix(setdiff(seq_len(n), first)[smaller], nrow(smaller)))
  }))
}

# The lowest total cost of assigning each row to its own column
lowest_cost <- function(cost) {
  n <- nrow(cost)
  min(apply(permutations(n), 1, function(p) sum(cost[cbind(seq_len(n), p)])))
}

test_that("assignments have the lowest cost of every assignment", {
  set.seed(1)
  for (n in 1:6) for (kind in 1:4) {
    cost <- switch(kind,
      matrix(stats::runif(n^2), n),
      matrix(stats::rnorm(n^2, -5), n),
      # Many ties
      matrix(as.numeric(sample(0:2, n^2, replace = TRUE)), n),
      squared_distance(matrix(stats::rnorm(2 * n), n), matrix(stats::rnorm(2 * n), n))
    )
    assigned <- assign_columns(cost)
    expect_setequal(assigned, seq_len(n))
    expect_equal(sum(cost[cbind(seq_len(n), assigned)]), lowest_cost(cost))
  }
})

test_that("assignments work without a choice, and need finite square costs", {
  expect_identical(assign_columns(matrix(0, 0, 0)), integer(0))
  expect_identical(assign_columns(matrix(3, 1, 1)), 1L)
  expect_setequal(assign_columns(matrix(0, 4, 4)), 1:4)
  for (bad in c(NA, NaN, Inf, -Inf)) {
    expect_error(assign_columns(matrix(c(1, bad, 1, 1), 2)), "finite")
  }
  expect_error(assign_columns(matrix(0, 2, 3)), "capacities")
})
