# Line up the labels of paths in a path diagram

`align_labels()` slides the labels of chosen paths in a diagram made by
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
along their paths, so that the labels of paths between the same two
layers line up: at the same height when the layers are stacked
(`direction = "up"` or `"down"`), or at the same `x` when they run side
by side (`"left"` or `"right"`). Each label stays on its own path,
whether the path is straight or curved.

Where labels of paths from different nodes would overlap at the shared
coordinate, as where the loadings of the intercept and slope of a growth
model with many waves cross on their way to the same indicators, each
node's labels get a coordinate of their own, a label apart and centered
on the shared one. The node first in reading order (leftmost, or
topmost) has its labels nearest the nodes.

The alignment is kept with the diagram: when
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
or [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)
redraws a path, its label is lined up again, so the order of these steps
does not matter. Aligning a path again replaces its earlier alignment.

A path that does not reach the shared coordinate (e.g., one given a
`value` beyond its ends) keeps its label where it was, with a warning.
When the alignment is applied again (by
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md),
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md), and
others, often while a layout is half rearranged), such a label goes
quietly to `position` along its path instead.

## Usage

``` r
align_labels(x, id = "paths", position = 0.5, value = NULL)
```

## Arguments

- x:

  a diagram made by
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)

- id:

  which paths, chosen as in
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md):
  their `id`s, in lavaan syntax (e.g., `"visual =~ x1"`, `"x4 ~ x1"`),
  as a character vector; one or more of the keywords `"paths"` (all
  loadings, regressions, and paths from error nodes), `"loadings"`,
  `"weights"`, `"regressions"`, and `"error paths"`; or a
  \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
  selection of the `id`s, such as `starts_with("visual =~")`. Only paths
  can be chosen.

- position:

  where along the paths the labels go, from 0 (the start of each path)
  to 1 (its end). The labels of paths between the same two layers line
  up where this position falls on them, on average. For weights beside
  loadings, whose arrows run the other way, it counts from the
  composite. `NULL` (with no `value`) removes the alignment of the
  chosen paths, putting their labels back where
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  had them (e.g., before placing a label by hand, which a later
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  or [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)
  would otherwise align again).

- value:

  a coordinate (`y`, or `x` when the layers run side by side) for every
  chosen label, used instead of `position`

## Value

the diagram, with the labels of the chosen paths lined up

## See also

[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md),
[place_path_diagram](https://wjschne.github.io/ggdiagram/reference/place_path_diagram.md)

## Examples

``` r
model <- "
visual  =~ .8*x1 + .4*x2 + .6*x3
textual =~ .9*x4 + .8*x5
"

# the labels of loadings are at one height already; move those of visual
# nearer the indicators
dg <- ob_path_diagram(model, residuals = "none") |>
  align_labels(starts_with("visual =~"), position = 0.7)
ggdiagram(font_size = 14) + dg
```
