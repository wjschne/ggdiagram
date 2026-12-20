# Remove parts of a path diagram

Removes chosen paths, variances, or covariances from a diagram made by
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
keeping everything else, including changes made with
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md),
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md), and
[`align_labels()`](https://wjschne.github.io/ggdiagram/reference/align_labels.md).
Removed parts stay removed when nodes are moved later. Removing a path
from an error node also removes the error node and its label.
Covariances are redrawn, so that they can use a side freed by a removed
variance.

## Usage

``` r
omit(x, id)
```

## Arguments

- x:

  a diagram made by
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)

- id:

  which parts to remove, chosen as in
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md):
  their `id`s (e.g., `"x1 ~~ x1"` or `"visual ~~ textual"`), keywords
  such as `"observed variances"` or `"covariances"`, or a
  \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
  selection of the `id`s

## Value

the diagram, without the chosen parts

## Details

To leave parts out from the start, leave them out of the model syntax or
the parameter table given to
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
(e.g., with `residuals = "none"` for all variances).

## See also

[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
to change parts instead

## Examples

``` r
model <- "
visual  =~ x1 + x2 + x3
textual =~ x4 + x5 + x6
"
fit <- lavaan::cfa(model, data = lavaan::HolzingerSwineford1939)
dg <- ob_path_diagram(fit)

# one covariance and one variance, by their ids
ggdiagram(font_size = 14) +
  omit(dg, c("visual ~~ textual", "x1 ~~ x1"))


# all variances of the observed variables
ggdiagram(font_size = 14) +
  omit(dg, "observed variances")
```
