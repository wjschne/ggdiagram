# Children of the drawn fill gTrees, one list element per
# patterned, shaded, or shadowed layer
forced_children <- function(x) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  print(ggdiagram() + x)
  grid::grid.force()
  g <- grid::grid.get(grid::gPath("ggdiagram_fill"), grep = TRUE, global = TRUE)
  if (inherits(g, "gTree")) g <- list(g)
  lapply(g, \(gg) gg$children)
}
