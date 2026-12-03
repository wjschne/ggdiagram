# The ggarrow parameters (e.g., length, distort, force_arrow) of the first
# layer that an arrow-like object makes
arrow_geom_params <- function(x) {
  g <- as.geom(x)
  if (!inherits(g, "LayerInstance")) {
    g <- g[[1]]
  }
  g$geom_params
}
