# What the redraws share. Some of it is what ggdiagram lacks (see README.md).

cherry <- "#A41E35"
cherry_pale <- "#EBCBD1"
blue <- "#2B6C8A"
blue_pale <- "#CFE1E9"
sky <- "#DEEFEC"
cream <- "#FFF2E8"

# A path as wide as its interval: pale to the end farthest from zero, and
# dark to the end nearest zero (nothing dark if the interval holds zero).
# Color shows the sign of the estimate. The path starts at the edge of its
# first node, so that the band grows out of it, and stops before the arrowhead.
interval_path <- function(from, to, estimate, low, high, scale = 14,
                          position = 0.5, resect = 1.5, size = 10, digits = 2) {
  far <- max(abs(c(low, high)))
  near <- if (low * high <= 0) 0 else min(abs(c(low, high)))
  dark <- if (estimate < 0) blue else cherry
  pale <- if (estimate < 0) blue_pale else cherry_pale
  number <- function(x) {
    sub("-", "\u2212", sub("0\\.", ".", formatC(x, digits = digits, format = "f")))
  }
  band <- function(width, color) {
    connect(from, to, linewidth = scale * width, color = color,
      arrow_head = list(), resect_fins = 0, resect_head = resect + 4.5)
  }
  out <- list(band(far, pale))
  if (near > 0) out <- c(out, band(near, dark))
  c(out, connect(from, to, linewidth = 0.4, color = "black",
    resect_fins = 0, resect_head = resect,
    label_sloped = FALSE,
    label = ob_label(number(estimate), position = position, size = size,
      color = "black", fill = "white", label.r = grid::unit(2, "pt"),
      label.padding = ggplot2::margin(1, 2, 1, 2))))
}

node <- redefault(ob_rectangle, fill = "white", color = "black",
  vertex_radius = grid::unit(2, "pt"))
text <- redefault(ob_label, fill = NA)
