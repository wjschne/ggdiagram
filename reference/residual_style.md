# How a path diagram draws residuals

Path diagrams differ in how they show residuals, their variances, and
the numbers that go with them. `residual_style()` starts from a `style`
and changes parts of it, for the `residuals` argument of
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md):
`ob_path_diagram(fit, residuals = residual_style("lisrel", value = "variance"))`.
A style as it is can be given by its name:
`ob_path_diagram(fit, residuals = "lisrel")`.

## Usage

``` r
residual_style(
  style = c("variance", "error", "arrow", "none", "ram", "lisrel", "amos"),
  name = NULL,
  value = NULL,
  value_at = NULL,
  show_ones = NULL,
  outcomes_only = NULL,
  exogenous = NULL,
  covariances = NULL
)
```

## Arguments

- style:

  the style to start from

- name:

  the name of each residual, at the start of its arrow or in its error
  node: `"none"`, `"e"` (*e*~1~, *e*~2~, ...), `"ed"` (`E1`, `E2`, ...
  for observed variables and `D1`, `D2`, ... for latent ones, as in
  EQS), `"greek"` (as in the `"lisrel"` style), or a function (or a
  formula, as in
  [`rlang::as_function()`](https://rlang.r-lib.org/reference/as_function.html))
  that is given the names of the variables and returns those of their
  residuals (e.g., `~ paste0("u_", .x)`)

- value:

  the number for each residual: `"variance"` (standardized or not, as
  the diagram's other estimates are), `"coefficient"` (the path from an
  error with a variance of 1, which is the square root of the
  standardized residual variance, as in Wright's path analysis), `"r2"`
  (the proportion of variance explained), or `"none"`. All but the first
  and last need a model with standardized estimates.

- value_at:

  where the number goes: `"beside"` the error (or the double-headed
  arrow), `"inside"` the error node (or at the start of the short arrow)
  in place of a name, on a `"loop"` (a double-headed arrow) on the error
  node, on the error's `"path"`, or at the upper right `"corner"` of the
  variable. By default, an R-squared is at the corner, a coefficient is
  on the path, and a variance is beside the error, or at the start of a
  short arrow without a name.

- show_ones:

  if `TRUE`, the path of each error is labeled `1`, the value it is
  fixed to

- outcomes_only:

  if `TRUE`, only variables with regressions have residuals, not
  indicators

- exogenous:

  how the variances of variables without predictors are shown:
  `"variance"` (a double-headed arrow), `"corner"` (the number at the
  upper right corner), or `"none"` (or `FALSE`)

- covariances:

  whether residual covariances join the `"errors"` or their
  `"variables"`

## Value

a style, for the `residuals` of
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)

## Details

The styles are:

- `"variance"` (or `"ram"`): a double-headed arrow from each variable to
  itself, labeled with its variance or residual variance, as in the
  reticular action model (RAM).

- `"error"`: an error node with a path to its variable, and the residual
  variance just beyond it.

- `"arrow"`: a short arrow from the residual variance to the variable.

- `"lisrel"`: a short arrow from the Greek letter of the residual, with
  no number: \\\delta\\ for indicators of factors that have no
  predictors, \\\epsilon\\ for indicators of factors that do, and
  \\\zeta\\ for outcomes.

- `"amos"`: error nodes named *e*~1~, *e*~2~, and so on. With
  unstandardized estimates (`estimates = "est"`), each error path shows
  its `1`, each error has its variance, and the variances of the other
  variables are at their upper right corners. With standardized
  estimates, the R-squared of each variable that has predictors is at
  its corner, and there are no variances.

- `"none"`: no residuals or variances.

The named notations follow common practice rather than one source, and
authors differ in the details.

## See also

[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
and
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
and [`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md) to
change or leave out the residuals of some variables

## Examples

``` r
model <- "visual =~ .8*x1 + .7*x2 + .6*x3"
ob_path_diagram(model, residuals = "lisrel")@errors@label@label
#> [1] "*δ*~1~" "*δ*~2~" "*δ*~3~"

# short arrows from E1, E2, and E3, with coefficients on them
wright <- residual_style("arrow", name = "ed", value = "coefficient")
ggdiagram(font_size = 12) + ob_path_diagram(model, residuals = wright)
```
