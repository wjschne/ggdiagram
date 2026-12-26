# Remove parts of a path diagram

Removes chosen paths, variances, or covariances, or only their labels,
from a diagram made by
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
keeping everything else, including changes made with
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md),
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md), and
[`align_labels()`](https://wjschne.github.io/ggdiagram/reference/align_labels.md).
Removed parts stay removed when nodes are moved later. Removing a path
from an error node also removes the error node and its label, and so
does choosing the error node (e.g., `errors_of("x1")`). Removing the
residual variance beside an error node (e.g., `"e_x1 label"`,
`"error labels"`, or `variances_of(errors_of("x1"))`) keeps the error
node and its path. Covariances are redrawn, so that they can use a side
freed by a removed variance.

## Usage

``` r
omit(x, id, group = NULL)
```

## Arguments

- x:

  a diagram made by
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  or
  [`ob_graph()`](https://wjschne.github.io/ggdiagram/reference/ob_graph.md)
  (where removing a node removes its arrows, too)

- id:

  which parts to remove, chosen as in
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md):
  their `id`s (e.g., `"x1 ~~ x1"` or `"visual ~~ textual"`), keywords
  such as `"observed variances"`, `"covariances"`, `"loading labels"`,
  or `"error labels"`,
  [path_selectors](https://wjschne.github.io/ggdiagram/reference/path_selectors.md)
  (e.g., `covariances_of("visual")`, or `labels_of("loadings")`), or a
  \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
  selection of the `id`s

- group:

  in a diagram with several groups, the names of the groups to change;
  `NULL` for all of them

## Value

the diagram, without the chosen parts

## Details

Removing a label (e.g., `"visual =~ x1 label"`, `"loading labels"`, or
`labels_of("loadings")`) keeps the path, variance, or covariance it was
on. To bring a label back, give it text with
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
(e.g., `restyle(dg, "visual =~ x1", label = ".80")`). The labels of
variables cannot be removed with `omit()`.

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
visual  =~ .8*x1 + .7*x2 + .6*x3
textual =~ .9*x4 + .8*x5
visual ~~ .5*textual
"
dg <- ob_path_diagram(model)

# one covariance and one variance, by their ids
dg <- omit(dg, c("visual ~~ textual", "x1 ~~ x1"))

# all variances of the latent variables
dg <- omit(dg, "latent variances")

# the labels of the loadings of textual, but not their paths
dg <- omit(dg, labels_of(loadings_of("textual")))
ggdiagram(font_size = 14) + dg
```
