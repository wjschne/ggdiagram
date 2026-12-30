# List the indirect and other defined effects of a path diagram

lavaan can estimate effects made from the labels of paths, such as the
indirect effect `indirect := a*b`. `show_effects()` lists them under a
diagram made by
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
each with its estimate and confidence interval. The kind of estimate is
that of the diagram's paths.

## Usage

``` r
show_effects(
  x,
  effects = NULL,
  labels = NULL,
  ci = TRUE,
  where = "below",
  sep = 0.5,
  ...
)
```

## Arguments

- x:

  a diagram made by
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  from a model that defines effects with `:=`

- effects:

  names of the effects to list, in order. `NULL` (the default) lists all
  of them, and `FALSE` removes the list.

- labels:

  names to show instead: a vector with the names that effects have in
  the model (e.g., `c(ind1 = "Through sleep")`), or a function (or
  formula) that is given the text of all the names

- ci:

  if `TRUE` (the default), confidence intervals are shown

- where:

  where the list is: `"below"` (the default) or `"above"` the diagram,
  or an
  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  for the middle of its top

- sep:

  distance between the list and the diagram

- ...:

  properties of the list's
  [`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)s
  (e.g., `size = 12` or `color = "gray30"`)

## Value

the diagram, with its list. The numbers are in `@effects`: a tibble with
a row for each defined effect and columns `name`, `kind` (`"indirect"`,
`"direct"`, `"total"`, `"total indirect"`, `"conditional"`, or
`"other"`), `route` (the variables it goes through, if it has one
route), `formula`, `est`, `ci.lower`, `ci.upper`, and `estimates` (which
estimates these are, as in
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)).

## Details

An effect is named by what its formula says:

- The product of the labels of paths that follow one another is an
  indirect effect, shown as its chain of variables, joined by arrows.

- The sum of all such chains from one variable to another is a total
  effect if it includes the direct path, and a total indirect effect if
  not. A sum that leaves some out has the name it has in the model.

- An effect of paths that a moderator changes (e.g., `(a + aw)*b`) has
  its name in the model and its chain.

- Any other effect, such as a difference or a ratio, has its name in the
  model. If two effects would look the same, both have their names too.

Effects can be defined with other effects (e.g.,
`total := indirect + c`). Variables have the names shown in the diagram.

The confidence intervals are the 95% intervals that lavaan gives for the
model: for a model fit with `se = "bootstrap"`, those of the bootstrap.
There are none for a model that is not fit to data. An effect is only as
causal as the design of the study and the assumptions of the model
allow.

In a model with several groups, each group's diagram lists the effects
that use its paths, so a difference between groups is under both.

The list is placed when the diagram is added to a plot, so it stays
clear of variables that are moved later. It has two parts, in
`@effect_labels`: `"effect names"` and `"effect estimates"`.

## See also

[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
[`show_variance()`](https://wjschne.github.io/ggdiagram/reference/show_variance.md),
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)

## Examples

``` r
model <- "
sleep ~ a1*stress
mood  ~ a2*stress
work  ~ b1*sleep + b2*mood + c*stress
ind1  := a1*b1
ind2  := a2*b2
total := ind1 + ind2 + c
"
set.seed(1)
d <- data.frame(stress = rnorm(200))
d$sleep <- -.5 * d$stress + rnorm(200)
d$mood <- -.3 * d$stress + rnorm(200)
d$work <- .4 * d$sleep + .3 * d$mood + rnorm(200)
dg <- ob_path_diagram(lavaan::sem(model, d), residuals = "none")

ggdiagram(font_size = 14) + show_effects(dg)


# the numbers
dg@effects
#> # A tibble: 3 × 8
#>   name  kind     route               formula     est ci.lower ci.upper estimates
#>   <chr> <chr>    <chr>               <chr>     <dbl>    <dbl>    <dbl> <chr>    
#> 1 ind1  indirect stress -> sleep ->… a1*b1   -0.159   -0.230  -0.0878  std.all  
#> 2 ind2  indirect stress -> mood -> … a2*b2   -0.0442  -0.0835 -0.00503 std.all  
#> 3 total total    stress -> work      ind1+i… -0.151   -0.285  -0.0159  std.all  
```
