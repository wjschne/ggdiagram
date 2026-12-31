# A long chain of variables ----
#
# With one variable in every layer, a path model is one row, which is too wide
# for a page if the chain is long. It goes down like stairs instead: right,
# down, right, down. Paths that skip a variable are then straight diagonals.

# the fewest variables in a chain that is drawn as stairs
path_stairs_least <- 5
# the widest its nodes become for their names (the default nodes are 2 wide)
path_stairs_widest <- 5
# and the farthest apart they are for the labels of paths
path_stairs_farthest <- 4
# the least distance to error nodes, so that their arrows fit on a page
path_stairs_error_sep <- 1.5

#' Whether a model is a long chain: observed variables, one in each layer
#'
#' Paths that skip more than one variable would go through the stairs, and
#' covariances through the residuals beside them, so a chain with either stays
#' in a row.
#' @param pt the parameter table
#' @keywords internal
#' @noRd
path_is_chain <- function(pt) {
  if (any(pt$op %in% path_indicator_ops)) {
    return(FALSE)
  }
  vars <- path_variables(pt)
  k <- pt$op == "~"
  if (length(vars) < path_stairs_least || !any(k)) {
    return(FALSE)
  }
  ranks <- node_ranks(vars, data.frame(from = pt$rhs[k], to = pt$lhs[k]))
  skips <- abs(ranks[match(pt$lhs[k], vars)] - ranks[match(pt$rhs[k], vars)])
  !anyDuplicated(ranks) && all(skips <= 2) && !any(pt$op == "~~" & pt$lhs != pt$rhs)
}

#' Turn the row of a chain into stairs
#'
#' The edges of neighbors are as far apart going down as going right.
#' @param lay from `path_layout()`, with one variable in each layer, from left
#'   to right
#' @param sizes the sizes of the nodes, as in `path_layout()`
#' @returns `lay`, with its direction noted, because it cannot be read back from
#'   the coordinates
#' @keywords internal
#' @noRd
path_stairs <- function(lay, sizes) {
  lay <- lay[order(lay$rank), ]
  k <- match(lay$id, sizes$id)
  between <- \(z) (z[-1] + z[-length(z)]) / 2
  step <- diff(lay$x)
  right <- seq_along(step) %% 2 == 1
  down <- step - between(sizes$width[k]) + between(sizes$height[k])
  x <- cumsum(c(0, ifelse(right, step, 0)))
  y <- -cumsum(c(0, ifelse(right, 0, down)))
  lay$x <- x - mean(range(x))
  lay$y <- y - mean(range(y))
  attr(lay, "direction") <- "right"
  lay
}

#' The sides of the variables of a staircase that have no paths
#' @returns angles, as from `path_outward()`: the residuals of the first variable
#'   and of those on the outside of the steps are above them, and those of the
#'   others are below, where they do not make the diagram wider
#' @keywords internal
#' @noRd
path_stairs_outward <- function(lay) {
  n <- nrow(lay)
  angle <- ifelse(seq_len(n) %% 2 == 0, 90, 270)
  angle[c(1, n)] <- c(90, 270)
  stats::setNames(as.list(angle), lay$id[order(lay$rank)])
}

#' The width of the default nodes of a staircase, and the distance between them
#'
#' Nodes fit their names, and arrows have room for their labels. Text is larger,
#' relative to the diagram, the wider the diagram is, so both are found in a few
#' steps.
#' @param text the names
#' @param sep the least distance between the edges of neighbors
#' @param labeled whether the paths have labels
#' @returns a list: `width`, and `sep`
#' @keywords internal
#' @noRd
path_stairs_room <- function(text, sep, labeled = TRUE) {
  least <- 2 * path_observed_half
  width <- least
  apart <- sep
  n <- length(text)
  for (i in 1:20) {
    em <- (n %/% 2 * (width + apart) + least) * path_label_share
    # broken wherever they can be
    words <- unlist(strsplit(path_wrap_names(text, rep(0.01, n), em), "<br>|\n"))
    needed <- (max(label_size_estimate(words, em = em)$width) + 0.25 * em) / 0.92
    width <- min(max(least, needed), path_stairs_widest)
    # a label, an arrowhead, and as much of the line on the other side
    apart <- max(sep, min(if (labeled) 3.6 * em else 0, path_stairs_farthest))
  }
  list(width = width, sep = apart)
}
