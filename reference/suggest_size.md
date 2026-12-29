# Suggest a size for the figure of a diagram

Finds the shape of figure that a diagram fills, with no empty space at
its sides or above and below it, and then the smallest figure of that
shape in which
[`check_diagram()`](https://wjschne.github.io/ggdiagram/reference/check_diagram.md)
finds the fewest problems. Text has the same size in a small figure as
in a large one, so a larger figure has more room for it.

## Usage

``` r
suggest_size(
  plot = ggplot2::last_plot(),
  width = 7,
  max_size = 10,
  ignore = character(0)
)
```

## Arguments

- plot:

  a plot made with
  [`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md).
  The default is the last plot made or shown.

- width:

  the least width of the figure in inches (e.g., that of the page). The
  suggested figure is narrower only if it would otherwise be taller than
  `max_size`.

- max_size:

  the longest that the width or height can be, in inches

- ignore:

  the names of checks to leave out (e.g., `"overlap"` for a diagram
  whose shapes are meant to overlap)

## Value

a tibble with one row for each size that was tried, which prints as a
sentence. The suggested size is in the first row. Its columns are
`width`, `height`, and `problems` (how many were found).

## Details

The figure starts at `width` and is made larger, in steps of about 15%,
until there are no problems or a side is `max_size` inches long. The
plot is laid out for each size, which can take a few seconds for a large
diagram.

Some problems do not depend on the size (e.g., an arrow that goes
through a shape). If they remain, the diagram itself needs a change.

## See also

[`check_diagram()`](https://wjschne.github.io/ggdiagram/reference/check_diagram.md)

## Examples

``` r
p <- ggdiagram() + ob_path_diagram("m ~ .5 * x\ny ~ .4 * m + .2 * x")
size <- suggest_size(p, width = 6)
size
#> 6 x 1.7 inches: no problems found

# To save the figure at that size
# ggplot2::ggsave("diagram.pdf", p, width = size$width[1], height = size$height[1])
```
