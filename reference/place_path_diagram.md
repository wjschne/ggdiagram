# Move variables in a path diagram

`place(x, id, from = , where = , sep = )` moves the nodes named `id` in
a diagram made by
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
next to `from`, as
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md) does
for any shape, and redraws everything attached to them: their paths,
variances, covariances, and error nodes. Their variances turn to point
away from the variables they are connected to. Settings given with
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
are kept.

Give the names of the variables unnamed after the diagram, and name
`from` (e.g.,
`place(dg, "x2", from = "visual", where = "left", sep = 2)`). Several
variables can be moved at once, each beside its own `from` (e.g.,
`place(dg, c("i", "s"), from = bind(c(box1, box2)), where = "above")`);
`from`, `where`, and `sep` can have one value for all or one for each.
Moving them at once is faster than one at a time, because what is
attached to them is drawn once, from where they all end up. Names in
`from` refer to where the variables are before any of them moves. So
does a function (or formula) of the diagram given as `from`, which lets
a chain of steps refer to where earlier steps put things without naming
the diagram in between (e.g.,
`from = ~ midpoint(.x@latent["F1"], .x@latent["F2"])`).

`with` carries other variables along, moved as far as the variable they
go with, so that a group keeps its shape (e.g.,
`place(dg, "eta_1", from = "xi_1", where = "right", sep = 5, with = "indicators")`
moves `eta_1` with its indicators). `nudge(dg, x, y, id = , with = )`
moves variables by a distance (`x` and `y`, or an
[`ob_point()`](https://wjschne.github.io/ggdiagram/reference/ob_point.md));
without `id`, it moves them all. To put a latent variable's indicators
in a row on one side of it, use
[`arrange_indicators()`](https://wjschne.github.io/ggdiagram/reference/arrange_indicators.md).

## Usage

``` r
## S7 method for class <ob_path_diagram>
place(x, from, where = "right", sep = 1, ..., with = NULL)

## S7 method for class <ob_path_diagram>
nudge(object, x, y, ..., id = NULL, with = NULL)
```

## Arguments

- x:

  a diagram made by
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)

- from:

  the name of another variable in the diagram, or any shape or point to
  place `id` beside; or one of them for each variable moved (names in a
  character vector, shapes or points combined with
  [`bind()`](https://wjschne.github.io/ggdiagram/reference/bind.md)); or
  a function (or formula, as in
  [`rlang::as_function()`](https://rlang.r-lib.org/reference/as_function.html))
  of the diagram, before the variables move, that returns one of these
  (e.g., `from = ~ midpoint(.x@latent["F1"], .x@latent["F2"])`), so that
  a chain of steps can refer to where earlier steps put things

- where:

  direction from `from`: numeric (degrees), an angle, or a named
  direction (e.g., `"left"`, `"above"`, `"northwest"`); one for all, or
  one for each variable moved

- sep:

  distance between the edges of `from` and the moved node; one for all,
  or one for each variable moved

- ...:

  the variables to move (`id`): their names, the keywords `"latent"` and
  `"observed"`, or a
  \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
  selection of the names of variables (e.g., `starts_with("x")`,
  `c(x1, x2)`). Names given in order keep it, which matters when `from`,
  `where`, or `sep` has one value for each; helpers such as
  `starts_with()` and the keywords follow the order of the diagram.

- with:

  variables to carry along, moved as far as the variable they go with:
  `"indicators"` for the indicators of each latent variable moved, the
  names of variables (when one is moved), or a list with the names for
  each variable moved. A variable that is itself moved is not carried.

- object:

  (in
  [`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md)) a
  diagram made by
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)

- y:

  (in
  [`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md))
  distance up; `x` (in
  [`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md))
  is the distance to the right, or an
  [`ob_point()`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  for both; one for all, or one for each variable in `id`

- id:

  (in
  [`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md))
  the variables to move, chosen as in `...` for
  [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md);
  all of them if `NULL`

## Value

the diagram, with the variables moved

## See also

[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)

## Examples

``` r
model <- "
visual  =~ x1 + x2 + x3
textual =~ x4 + x5 + x6
"
fit <- lavaan::cfa(model, data = lavaan::HolzingerSwineford1939)

dg <- ob_path_diagram(fit)

# put the indicators of visual in a column to its left
dg_column <- dg |>
  place("x2", from = "visual", where = "left", sep = 2) |>
  place("x1", from = "x2", where = "above", sep = 0.1) |>
  place("x3", from = "x2", where = "below", sep = 0.1)
ggdiagram(font_size = 14) + dg_column


# move a factor with its indicators
ggdiagram(font_size = 14) +
  nudge(dg, y = -2, id = "textual", with = "indicators")


# \donttest{
# several at once: each factor above its own pair of indicators
growth <- "
i =~ 1*t1 + 1*t2 + 1*t3 + 1*t4
s =~ 0*t1 + 1*t2 + 2*t3 + 3*t4
"
# `from` as a formula of the diagram (`.x`), so that one chain can refer
# to where things are at each step
dg_growth <- ob_path_diagram(growth) |>
  place(
    c("i", "s"),
    from = ~ bind(c(
      .x@observed[c("t1", "t2")]@bounding_box,
      .x@observed[c("t3", "t4")]@bounding_box
    )),
    where = "above",
    sep = 3
  )
ggdiagram(font_size = 14) + dg_growth


# variables chosen with a selection
ggdiagram(font_size = 14) + nudge(dg, y = -0.5, id = c(x4:x6))

# }
```
