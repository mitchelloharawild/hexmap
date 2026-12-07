# Evaluates code with a fixed seed, as border repair is random, so that two
# maps made in the same way can be compared
seeded <- function(code, seed = 1) {
  set.seed(seed)
  code
}
