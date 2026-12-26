# Groups are given to layouts as a tidyselect selection of columns of the map
# (e.g. `layout_shape(c(state, region))`), which is captured when the layout
# is created and resolved against the attribute data of the map when it runs,
# so that one layout can be used with several maps. The selected columns are
# the levels of nested groups, outermost first.

# Captures the group selection of a layout (a quosure, from rlang::enquo()).
# Returns a function of the regions (see hexmap()) that selects the levels of
# groups, as a data frame with one column per level (outermost first), or
# NULL without groups.
capture_group <- function(group) {
  function(regions) select_groups(group, regions$data)
}

#' @importFrom rlang quo_is_null
#' @importFrom tidyselect eval_select
select_groups <- function(group, data) {
  if (quo_is_null(group)) return(NULL)
  if (is.null(data)) {
    # A geometry column has no columns, so only an empty selection works
    empty <- tryCatch(!length(eval_select(group, data.frame())),
                      error = function(e) FALSE)
    if (empty) return(NULL)
    stop("Groups are columns of the map, so a layout with groups needs an sf ",
         "object, not a geometry column.", call. = FALSE)
  }
  # Renaming would leave groups without the names of their columns
  position <- eval_select(group, data, allow_rename = FALSE, error_call = NULL)
  if (!length(position)) return(NULL)
  groups <- as.data.frame(data)[position]
  rownames(groups) <- NULL
  for (k in seq_along(groups)) check_level(groups[[k]], names(groups)[k])
  groups
}

check_level <- function(value, label) {
  if (!is.atomic(value)) {
    stop("The groups `", label, "` must be a column of values, not a list.",
         call. = FALSE)
  }
  if (anyNA(value)) {
    row <- which(is.na(value))
    stop("The groups `", label, "` must not contain missing values (in rows ",
         paste(row[seq_len(min(5, length(row)))], collapse = ", "),
         if (length(row) > 5) ", ...", ").", call. = FALSE)
  }
}

# The groups of the first k levels combined, as integers. Groups of an inner
# level are nested in their outer groups, so the same name in two outer
# groups is two groups.
nest_key <- function(groups, k = ncol(groups)) {
  if (is.null(groups)) return(NULL)
  key <- do.call(paste, c(unname(lapply(groups[seq_len(k)], as.character)), sep = "\r"))
  as.integer(factor(key, levels = unique(key)))
}

# The outermost groups, or a single group without groups
outer_group <- function(groups, n) {
  if (is.null(groups)) rep(1L, n) else groups[[1]]
}

# Checks gap, the width of the gap between groups at each level (see hexmap())
check_gap <- function(gap) {
  if (!is.numeric(gap) || !length(gap) || anyNA(gap) || any(gap < 0 | gap > 1)) {
    stop("`gap` must be numbers between 0 and 1.", call. = FALSE)
  }
}

# The gap for each level of groups
level_gap <- function(gap, groups) {
  if (is.null(groups)) return(numeric(0))
  if (length(gap) != 1 && length(gap) != ncol(groups)) {
    stop("`gap` must have one value, or one for each of the ", ncol(groups),
         " levels of groups.", call. = FALSE)
  }
  rep_len(gap, ncol(groups))
}

# Completes the result of a layout (see layout_result()) that placed only
# the outermost groups: the hexagons of each group are split between its
# inner groups, level by level, nearest to the points regions were placed
# from (point, see nest_tiles()).
nest_result <- function(result, point = NULL) {
  groups <- result$groups
  if (is.null(groups) || ncol(groups) < 2) return(result)
  result$tile <- nest_tiles(result$tile, groups, result$landmass, result$cellsize,
                            point, from = 2)
  result
}

# Splits the hexagons of each group between its inner groups, for levels from
# `from` inwards. Within each group (on each landmass), each hexagon starts
# with the inner group of the region placed on it, the inner groups are made
# contiguous, and the regions of each inner group are placed on its hexagons
# nearest to their points (or to the hexagons they had).
#' @importFrom sf st_centroid st_coordinates
nest_tiles <- function(tile, groups, landmass, cellsize, point = NULL, from = 2) {
  if (from > ncol(groups)) return(tile)
  for (k in seq(from, ncol(groups))) {
    centre <- st_centroid(tile)
    xy <- st_coordinates(centre)
    at <- if (is.null(point)) xy else point
    parent <- interaction(nest_key(groups, k - 1), landmass, drop = TRUE)
    child <- nest_key(groups, k)
    new <- tile
    for (i in split(seq_along(tile), parent)) {
      if (length(unique(child[i])) < 2) next
      label <- contiguous_groups(child[i], hex_adjacency(centre[i], cellsize))
      if (!attr(label, "contiguous")) {
        warning("Could not make the tiles of every group contiguous.", call. = FALSE)
      }
      for (g in unique(child[i])) {
        ig <- i[child[i] == g]
        jg <- i[label == g]
        new[ig] <- tile[jg][solve_assignment(at[ig, , drop = FALSE], xy[jg, , drop = FALSE])]
      }
    }
    tile <- new
  }
  tile
}

# Repairs the borders between groups of the result of a layout at each level
# from `from` inwards (see repair_groups()), on the layout's landmasses, with
# iterations swaps per region at each level. Inner groups only swap hexagons
# with groups of the same outer group, and are split again within any outer
# group that changed. With a border weight, the regions of the innermost
# groups are then placed keeping their distances to borders, even if no
# level is repaired. point and warp are the points regions were placed from
# and the warp of the map, if the layout has them (see repair_groups()).
repair_levels <- function(result, regions, from = 1, iterations = 30, border = 0,
                          weight = repair_weight(), point = NULL, warp = NULL) {
  groups <- result$groups
  n_level <- if (is.null(groups)) 1 else ncol(groups)
  landmass <- result$landmass
  n <- length(regions$geometry)
  levels <- seq_len(n_level)[seq_len(n_level) >= from]
  if (!length(levels) && border > 0) {
    levels <- n_level
    iterations <- 0
  }
  for (k in levels) {
    key <- if (is.null(groups)) rep(1L, n) else nest_key(groups, k)
    parent <- if (k > 1) nest_key(groups, k - 1)
    repair <- function() {
      repair_groups(result$tile, regions$geometry, key, landmass,
                    result$cellsize, iterations = round(iterations * n),
                    border = if (k == n_level) border else 0,
                    weight = weight, point = point, warp = warp, parent = parent)
    }
    if (k == n_level) {
      result$tile <- repair()
      next
    }
    # The hexagons of a repaired group can have a shape that no split between
    # its inner groups keeps contiguous (nest_tiles() then warns), so repair it
    # again, with other random swaps, a few times before accepting that
    attempts <- if (iterations > 0) 5 else 1
    for (attempt in seq_len(attempts)) {
      contiguous <- TRUE
      repaired <- repair()
      tile <- withCallingHandlers(
        nest_tiles(repaired, groups, landmass, result$cellsize, point, from = k + 1),
        warning = function(w) {
          contiguous <<- FALSE
          if (attempt < attempts) invokeRestart("muffleWarning")
        }
      )
      if (contiguous) break
    }
    result$tile <- tile
  }
  result
}
