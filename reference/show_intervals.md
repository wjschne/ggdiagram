# Draw paths as wide as their confidence intervals

Shows the size and the precision of effects together, in a diagram made
by
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
from a fitted lavaan model. Each path has a pale band as wide as the end
of its 95% confidence interval that is farthest from zero, and over it a
dark band as wide as the end nearest zero. The estimate is between the
two. An interval that includes zero has no dark band, and one that
barely excludes zero has a thread. A path that is known precisely is
mostly dark, and one that is not is mostly pale.

## Usage

``` r
show_intervals(
  x,
  id = "regressions",
  width = 5,
  limit = NULL,
  color = c("#A41E35", "#2B6C8A")
)
```

## Arguments

- x:

  a diagram made by
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  from a lavaan model fitted to data, or from a parameter table with
  columns `std.lower` and `std.upper`, the ends of the intervals of its
  standardized estimates (`std.all`)

- id:

  which paths have bands, chosen as in
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  (e.g., `paths_to("y")`, or `c("y ~ x", "y ~ m")`): loadings,
  regressions, and the arrows of moderators. `FALSE` removes the bands.

- width:

  the width in millimeters of the widest band

- limit:

  the standardized value that `width` stands for, so that figures can
  have the same scale. If `NULL`, the interval's end that is farthest
  from zero in this diagram.

- color:

  two colors, for positive and for negative estimates. The pale bands
  are tints of them.

## Value

the diagram, with its bands. The numbers are in `@intervals`: a tibble
with a row for each band and columns `id`, `est`, `lower`, and `upper`
(and `group`, with several groups).

## Details

The intervals are always those of the standardized estimates (from
[`lavaan::standardizedSolution()`](https://rdrr.io/pkg/lavaan/man/standardizedSolution.html)),
whatever the labels show, because widths can be compared only on a
common scale. Width shows size, not sign, which has a color. The colors
can look the same in gray print, so keep the labels, which have the
minus signs.

Readers need to be told what the widths mean. `@interval_note` has a
sentence or two for the figure's note.

Paths with bands that end on the same side of a variable are spread
along it, and variables that they start from are filled with the color
of the page if they have no `fill`. Bands need more room than arrows do:
give
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
a larger `layer_sep` or `node_sep`, or the bands less `width`. Bands on
loadings, which are usually large, can hide the paths that the model is
about, so only regressions have them unless `id` says otherwise.

The bands follow paths that are moved, restyled, or removed later. In a
diagram with several groups, every group has the same scale.

## See also

[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
[`show_variance()`](https://wjschne.github.io/ggdiagram/reference/show_variance.md),
[`show_effects()`](https://wjschne.github.io/ggdiagram/reference/show_effects.md)

## Examples

``` r
set.seed(1)
d <- data.frame(x = rnorm(100))
d$m <- .5 * d$x + rnorm(100)
d$y <- .4 * d$m - .2 * d$x + rnorm(100)
fit <- lavaan::sem("m ~ x\ny ~ m + x", d)
dg <- show_intervals(ob_path_diagram(fit, residuals = "none"))
ggdiagram(font_size = 14) + dg


# for the figure's note
dg@interval_note
#> [1] "The width of a path shows the 95% confidence interval of its standardized estimate: the pale band is as wide as the end farthest from 0, and the dark band is as wide as the end nearest 0. A path with no dark band has an interval that includes 0. Red paths are positive, and blue paths are negative."
```
