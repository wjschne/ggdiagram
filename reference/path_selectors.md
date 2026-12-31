# Choose parts of a path diagram by how they are related in the model

These functions choose variables or connectors of a diagram made by
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
by their place in the model, for the `id` of
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md),
[`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md),
[`align_labels()`](https://wjschne.github.io/ggdiagram/reference/align_labels.md),
and (the variable selectors)
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md),
[`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md), and
[`arrange_indicators()`](https://wjschne.github.io/ggdiagram/reference/arrange_indicators.md).
They work only there, where the diagram is known, and can be combined
with names, ids, and keywords in [`c()`](https://rdrr.io/r/base/c.html)
(e.g., `c(indicators_of("visual"), "visual")`).

Variables:

- `indicators_of(x)`: the indicators of latent variables or composites
  `x`.

- `factors_of(x)`: the latent variables that indicators `x` load on, and
  the composites that they make up.

- `predictors_of(x)`: the variables with a regression path to `x`.

- `outcomes_of(x)`: the variables with a regression path from `x`.

Connectors:

- `loadings_of(x)`: the loadings of latent variables `x`, or the weights
  of composites (their own, not those of a higher-order factor onto
  them) and the loadings onto indicators `x`. `paths_to()` chooses the
  loadings onto a latent variable.

- `paths_to(x)`, `paths_from(x)`: the loadings, regressions, and paths
  from error nodes that point to or start at `x`. The arrows of a
  moderator `x` start at it, but point to a path, not to a variable.

- `covariances_of(x)`: the covariances of `x` (not their variances).

- `variances_of(x)`: the variances of `x`. `residual = TRUE` chooses
  residual variances only (of variables with predictors: indicators and
  outcomes), and `residual = FALSE` the variances of the others.

- `significant_paths()`, `nonsignificant_paths()`: the loadings,
  regressions, and arrows of moderators with a p-value below `level`, or
  not below it. See the section on significance.

Error nodes (with `residuals = "error"` in
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)):

- `errors_of(x)`: the error nodes of `x` (e.g., `"e_x1"`).

An error node stands for its variable's residual, and every selector
takes error nodes as well as variables:

- `paths_from(errors_of(x))`: the paths from the error nodes to `x`
  (`paths_to(x)` chooses them too, with the other paths to `x`).

- `variances_of(errors_of(x))`: the residual variances of `x`, which are
  drawn as labels beside the error nodes. `labels_of()` of these, and
  `labels_of(errors_of(x))`, choose the same labels. In
  [`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md),
  they are removed and the error nodes kept.

- `covariances_of(errors_of(x))`: the covariances of `x` (residual
  covariances, when `x` has predictors).

- `errors_of(errors_of(x))`: the error nodes themselves. In
  [`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md), an
  error node is removed with its path.

- `indicators_of()`, `factors_of()`, `predictors_of()`, `outcomes_of()`,
  `loadings_of()`, and `paths_to()` choose nothing for an error node.

Labels (in
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
and [`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md)):

- `labels_of(x)`: the labels of the variables, connectors, or error
  nodes `x`, as other selectors give them (e.g.,
  `labels_of(loadings_of("visual"))`). It is the same as adding
  `" label"` to each.
  [`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md)
  removes the labels of connectors and error nodes, but not those of
  variables.

Instead of names, any selector takes the keywords `"latent"`,
`"composites"`, `"observed"`, `"error nodes"`, and `"nodes"` (e.g.,
`errors_of("observed")`, or `labels_of("latent")`). `labels_of()` also
takes the other keywords of
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
for parts (e.g., `labels_of("covariances")`, the same as
`"covariance labels"`). As there, a keyword wins over a variable with
the same name.

Selectors that give variables or error nodes can be given to any
selector (e.g., `indicators_of("visual") |> paths_to()`), and any
selector can be given to `labels_of()`.

An indicator's primary loading is its largest standardized loading
(`std.all`, or `est` without standardized estimates; without estimates,
its first latent variable in the syntax), the same one that places it in
the layout. Its other loadings are cross-loadings. `primary = TRUE`
chooses primary loadings only, and `primary = FALSE` cross-loadings
only.

## Usage

``` r
indicators_of(x = NULL, primary = NULL)

factors_of(x = NULL, primary = NULL)

predictors_of(x = NULL)

outcomes_of(x = NULL)

loadings_of(x = NULL, primary = NULL)

paths_to(x = NULL)

paths_from(x = NULL)

covariances_of(x = NULL)

variances_of(x = NULL, residual = NULL)

significant_paths(level = 0.05, covariances = FALSE)

nonsignificant_paths(level = 0.05, covariances = FALSE)

errors_of(x = NULL)

labels_of(x)
```

## Arguments

- x:

  names of variables or error nodes in the diagram, the keywords
  `"latent"`, `"composites"`, `"observed"`, `"error nodes"`, and
  `"nodes"` (variables and error nodes), or `NULL` (the default) for all
  variables. For `labels_of()`, names of variables, keywords, or ids of
  parts, which it needs.

- primary:

  `NULL` (the default) for all loadings, `TRUE` for primary loadings
  only, or `FALSE` for cross-loadings only

- residual:

  `NULL` (the default) for all variances, `TRUE` for residual variances
  only, or `FALSE` for the variances of variables without predictors
  only

- level:

  a number between 0 and 1. Paths with p-values below it are
  significant.

- covariances:

  if `TRUE`, covariances are chosen too

## Value

In the `id` of the functions above, the names of variables or the ids of
connectors, in the order of the diagram. Elsewhere, an error.

## Significance

The keywords `"significant"` and `"nonsignificant"` of
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
and [`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md)
choose the same paths as `significant_paths()` and
`nonsignificant_paths()` with a `level` of .05, and
`"nonsignificant labels"` chooses their labels. The p-values are those
in the model's parameter table, which are the ones that `signif = TRUE`
marks with stars in
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md).
In a lavaan fit, they are those of the unstandardized estimates. A
parameter without one (e.g., a loading fixed at 1) is in neither set. In
a diagram with several groups, paths are chosen in each group by its own
p-values. It is an error to choose by significance if the diagram has no
p-values, as with model syntax, a model fitted with lme4, or
`groups = "combined"`.

Paths on different sides of .05 may not differ from each other (Gelman &
Stern, 2006), so the estimates and their precision say more than two
kinds of lines do. If nonsignificant paths are styled or left out, say
so in the figure's note.

Gelman, A., & Stern, H. (2006). The difference between "significant" and
"not significant" is not itself statistically significant. *The American
Statistician, 60*(4), 328–331.
[doi:10.1198/000313006X152649](https://doi.org/10.1198/000313006X152649)

## See also

[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
for the other ways to choose parts

## Examples

``` r
model <- "
visual =~ .8*x1 + .7*x2 + .3*x3
speed  =~ .6*x3 + .8*x4
"
dg <- ob_path_diagram(model)
dg <- restyle(dg, indicators_of("visual"), fill = "#DEEFEC")
# the cross-loading of x3 on whichever factor it loads on less
dg <- restyle(dg, loadings_of(primary = FALSE), linetype = "dashed")
# selectors chain: the labels of the loadings of speed
dg <- restyle(dg, loadings_of("speed") |> labels_of(), fontface = "bold")
ggdiagram(font_size = 14) + dg


# the variances of the latent variables, without the residual variances:
# restyle(dg, variances_of(residual = FALSE), color = "gray50")
```
