# Path diagrams from lavaan and lme4 models

Makes a path diagram of a lavaan model, or of a multilevel model fitted
with [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html), as
ordinary ggdiagram objects: nodes for the observed and latent variables,
paths for loadings and regressions, and variances and covariances,
labeled with the estimates. Add it to a plot with
`ggdiagram() + ob_path_diagram(fit)`. Its parts are ordinary ggdiagram
objects, so they can be read and changed with `@` (e.g.,
`dg@paths@color <- "gray40"`, or
`dg@latent["speed"]@fill <- "firebrick"`). Moving a node (e.g., with
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md), or
by setting its `@center`) redraws the paths, variances, covariances,
error node, and intercept attached to it. To change parts by their place
in the model, use
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md),
[`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md), and
[`align_labels()`](https://wjschne.github.io/ggdiagram/reference/align_labels.md).

## Usage

``` r
ob_path_diagram(
  model,
  direction = NULL,
  estimates = NULL,
  residuals = c("variance", "error", "arrow", "none", "ram", "lisrel", "amos"),
  intercepts = NULL,
  signif = diagram_option("signif"),
  labels = NULL,
  path_labels = NULL,
  align_loadings = diagram_option("align_loadings"),
  observed = ob_observed,
  latent = ob_latent,
  composite = ob_composite,
  error = ob_error,
  intercept = redefault(ob_intercept, fill = diagram_option("fill") %||% paper_color(),
    color = diagram_option("ink"), vertex_radius = grid::unit(2, units = "pt")),
  path = redefault(connect, resect = diagram_option("resect")),
  variance = ob_variance,
  covariance = redefault(ob_covariance, looseness = 0.8),
  node_sep = diagram_option("node_sep"),
  layer_sep = diagram_option("layer_sep"),
  node_spacing = NULL,
  layer_spacing = NULL,
  error_sep = 0.75,
  error_spacing = NULL,
  moderators = TRUE,
  waves = FALSE,
  columns = NULL,
  scores = NULL,
  composite_covariances = FALSE,
  groups = c("separate", "combined"),
  fit_measures = NULL,
  color_by = NULL
)
```

## Arguments

- model:

  a lavaan fit object, lavaan model syntax, a lavaan parameter table, or
  a multilevel model fitted with
  [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) (see the
  section below). Estimates are shown only when it has them: a fit, a
  table with estimate columns, or syntax with coefficients. Syntax whose
  loadings, regressions, and covariances all have coefficients from -1
  to 1 (e.g., `"F =~ .7*x1 + .8*x2"`) is taken as a standardized model
  and completed with
  [`simstandard::model_complete()`](https://rdrr.io/pkg/simstandard/man/model_complete.html),
  which adds the residual variances, unless the syntax sets variances
  itself; other coefficients in syntax are shown as given. A list of two
  or more models draws them all in one layout. See the section Several
  models.

- direction:

  direction from the first layer to the last: `"up"`, `"right"`,
  `"down"`, or `"left"`. The default is `"up"` for models with latent
  variables and `"right"` for models without them (in steps down, for a
  long chain of variables, and in columns, for some small models; see
  `columns`).

- estimates:

  which estimates label the paths, variances, and covariances:
  `"std.all"` (standardized), `"est"` (unstandardized), `"std.lv"`
  (latent variables standardized), or `"none"` (or `FALSE`). The default
  is `"std.all"` when `model` has estimates and `"none"` when it does
  not. Where no number is shown, a parameter named in the model syntax
  (e.g., `a` in `y ~ a*x`) is labeled with its name. Unstandardized
  estimates have two decimals (`0.78`), but a parameter fixed in the
  model shows the value it was fixed to, as it would be written (`1`,
  `0.5`), so that set and estimated values can be told apart (e.g., the
  loadings of a growth model, or a marker loading fixed at 1).

- residuals:

  how residual variances are drawn: `"variance"` (a double-headed arrow
  on the variable), `"error"` (an error node with a path to each
  variable that has predictors or is an indicator, labeled with the
  residual variance just beyond it), `"arrow"` (a short arrow from the
  residual variance), or `"none"` (or `FALSE`). With these, variables
  with no predictors get variance arrows unless `residuals = "none"`. Or
  a notation: `"ram"`, `"lisrel"`, or `"amos"`. The names, numbers, and
  other details of a style are set with
  [`residual_style()`](https://wjschne.github.io/ggdiagram/reference/residual_style.md).
  The option `ggdiagram.residuals` changes the default (see
  [ggdiagram_options](https://wjschne.github.io/ggdiagram/reference/ggdiagram_options.md)).

- intercepts:

  which intercepts (`~1`) are drawn: `NULL` (the default) draws those
  written in the model syntax (e.g., `i ~ 1` in a growth model), not
  those lavaan adds (e.g., with `meanstructure = TRUE`); `TRUE` draws
  all of them, and `FALSE` none.

- signif:

  if `TRUE`, stars mark estimates by their p-values (`*` below .05, `**`
  below .01, `***` below .001). To style paths by their p-values, see
  [`nonsignificant_paths()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md).

- labels:

  node labels: a named character vector (e.g.,
  `c(x1 = "Visual<br>Perception")`), in which variables not named keep
  their names, or a function (or a formula, as in
  [`rlang::as_function()`](https://rlang.r-lib.org/reference/as_function.html))
  that is given the names of all variables, observed and latent, and
  returns their labels (e.g., `\(x) gsub("_", " ", x)` or
  `~ toupper(.x)`). A function returning `NA` for a variable keeps its
  name. Labels can use markdown, as in
  [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md).
  A name or label that is too wide for its node is broken into lines, at
  spaces, after underscores, periods, hyphens, slashes, and colons, and
  before capitals (e.g., `readingSpeed`), unless it has a tag (e.g.,
  `<br>`). An underscore where a line ends is left out. Whether it is
  too wide is estimated for text of 11 points in a figure 7 inches wide.
  If a single word is too wide, use a larger figure or smaller text
  (e.g., `restyle(dg, "observed labels", size = 9)`).

- path_labels:

  `NULL`, or a function (or a formula) that is given the text of the
  labels of all paths, variances, covariances, intercepts, and error
  nodes, as they would be shown (estimates such as `".85"`, or the names
  of parameters such as `"gamma_1"`), and returns their text (e.g.,
  `path_labels = replace_greek_text`). It is applied before the layout
  makes room for the labels, and the text is kept when the diagram is
  redrawn (e.g., by
  [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)).
  A function returning `NA` for a label keeps its text.

- align_loadings:

  if `TRUE` (the default), the labels of loadings are lined up with
  [`align_labels()`](https://wjschne.github.io/ggdiagram/reference/align_labels.md),
  so that those between the same two layers sit at the same height (or
  the same `x` when the layers run side by side). Use `FALSE`, or later
  `align_labels(dg, "loadings", position = NULL)`, to leave each label
  at the middle of its path. Aligned labels that would crowd their
  neighbors (e.g., `estimates = "est"` with `signif = TRUE`) are moved
  toward the indicators, up to 70% of the way, where the paths are
  further apart. How much room labels need is estimated for text at
  about 11 points in a figure 7 inches wide; in a large model, labels
  can still crowd. Then use a wider figure, a smaller `font_size` in
  [`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md),
  or
  [`align_labels()`](https://wjschne.github.io/ggdiagram/reference/align_labels.md).

- observed, latent, composite, error:

  functions that make the nodes, called with `center`, `label`, and
  `id`. Use
  [`redefault()`](https://wjschne.github.io/ggdiagram/reference/redefault.md)
  to style them (e.g.,
  `latent = redefault(ob_latent, fill = "gray90")`).

- intercept:

  function that makes the triangles of intercepts, called with `label`
  (`"1"`) and `id`, such as
  [`ob_intercept()`](https://wjschne.github.io/ggdiagram/reference/ob_intercept.md)
  or a
  [`redefault()`](https://wjschne.github.io/ggdiagram/reference/redefault.md)
  of it (the default is white with a black border)

- path:

  function that makes loadings and regressions, called with `from`,
  `to`, `label`, and `id`, such as
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  or a
  [`redefault()`](https://wjschne.github.io/ggdiagram/reference/redefault.md)
  of it

- variance, covariance:

  functions that make variances and covariances, such as
  [`ob_variance()`](https://wjschne.github.io/ggdiagram/reference/ob_variance.md)
  and
  [`ob_covariance()`](https://wjschne.github.io/ggdiagram/reference/ob_covariance.md)
  or
  [`redefault()`](https://wjschne.github.io/ggdiagram/reference/redefault.md)s
  of them (e.g., `covariance = redefault(ob_covariance, arc_bend = 0.4)`
  for covariances drawn as circular arcs). A covariance between
  variables with others between them is made loose enough to clear their
  variances at a `looseness` of 1, and the `looseness` of `covariance`
  (e.g., `redefault(ob_covariance, looseness = 0.4)`) makes it looser or
  tighter in proportion. To set one covariance exactly, use
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md).
  A covariance between neighboring observed variables is a shallow curve
  beside their variances, with its label just beyond it. That of two
  mediators side by side is drawn between their facing sides, if no
  variance is there, and that of two mediators with others between them
  passes close to those, on the side of the outcome. To make room, the
  variance of a mediator between others is at its corner. All variances
  have the same size and shape: a `width` (see
  [`ob_variance()`](https://wjschne.github.io/ggdiagram/reference/ob_variance.md))
  that suits the typical variable.
  `variance = redefault(ob_variance, width = 1)` sets another. With a
  `theta` other than its default, or a function with no `width`
  argument, the size of each variance depends on its variable's.

- node_sep, layer_sep:

  the distance between the edges of neighboring nodes in a layer
  (`node_sep`, 0.4), and between neighboring layers at their tallest
  nodes (`layer_sep`, 2.55, or 3.4 in a model with moderators and no
  latent variables, or more above a wide row of indicators, so that
  their loadings have room for labels), as in
  [`ob_array()`](https://wjschne.github.io/ggdiagram/reference/ob_array.md).
  If `layer_sep` and `layer_spacing` are not given, a wide row of
  indicators (six or more of one latent variable, with the default
  nodes) is further from its latent variables, up to 10 between centers,
  so that the outer arrows do not meet the corners of their boxes. Each
  layer is spaced by its widest node plus `node_sep`, so larger shapes
  from `observed` or `latent` keep the same gaps. A middle layer with
  three or more variables gets more room (1.75 with variances, 2.25 with
  error nodes), so that the variances of those between its ends fit
  between them, one that two or more paths pass through on their way to
  a later layer (e.g., two mediators with direct paths from two
  predictors) has its nodes at least 2 apart, and a layer whose path
  labels would crowd (e.g., estimates with stars) gets up to half again
  as much; see `align_loadings`.

- node_spacing, layer_spacing:

  `NULL`, or distances between centers instead: of neighboring variables
  in a layer (`node_spacing`), and of neighboring layers
  (`layer_spacing`). Given, they replace `node_sep` (or `layer_sep`),
  which cannot be given with them; nodes too large for them are spread
  so that they are at least 0.2 apart. With the default nodes,
  `node_spacing = 2.4` and `layer_spacing = 5` give the default layout
  of a factor model.

- error_sep, error_spacing:

  with error nodes or short arrows, the distance between the edges of
  each error node and its variable (`error_sep`: 0.75 with
  `residuals = "error"`, and in the other styles 1.1, or 1.6 with a
  number on the error's path), or, given instead, between their centers
  (`error_spacing`). One error node's side and distance are set with
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  (e.g., `restyle(dg, "e_x1", where = "left", sep = 1)`).

- moderators:

  whether products of two variables (e.g., `x:w` in `y ~ x + w + x:w`)
  are drawn as arrows from a moderator to a path: `TRUE` (the default;
  the second variable of each product is its moderator), `FALSE` (each
  product is an observed variable), or the names of variables that are
  moderators wherever they are in a product (e.g., `"x"`). See the
  section Moderators.

- waves:

  whether a model of variables measured repeatedly (e.g., a cross-lagged
  panel model) is laid out by wave, with a column for each wave and a
  row for each variable: `FALSE` (the default), `TRUE`, or a list with
  the names of the variables in each wave. See the section Panel models.

- columns:

  whether the variables that affect others are in one column and the
  variables they affect in the next, with their indicators on the
  outside: `TRUE`, `FALSE`, or `NULL` (the default) for small models
  that this suits. See the section Columns.

- scores:

  whether a two-level lavaan model has the scores of the variables
  between its levels: `TRUE`, `FALSE`, or `NULL` (the default) for where
  there is room for them. See the section Two-level lavaan models.

- composite_covariances:

  whether the variances and covariances of the observed variables that
  make up composites are drawn: `FALSE` (the default) or `TRUE`. See the
  section Composites.

- groups:

  for a model with several groups, or a list of models: `"separate"`
  (the default) for a diagram of each, in facets, or `"combined"` for
  one diagram with the estimates of all of them. See the sections
  Several groups and Several models.

- fit_measures:

  for a list of fitted models, the names of fit measures to show below
  the name of each (e.g., `c("cfi", "rmsea")`), as in
  [`lavaan::fitMeasures()`](https://rdrr.io/pkg/lavaan/man/fitMeasures.html).
  `"chisq"` has its degrees of freedom. `NULL` (the default) shows none.

- color_by:

  what colors stand for: `"construct"`, `"role"`, `"variable"`, or
  `"none"`. `NULL` (the default) is `"none"` unless there is a
  [`color_theme()`](https://wjschne.github.io/ggdiagram/reference/color_theme.md).
  See the section Colors.

## Value

An `ob_path_diagram` object, whose parts are the properties below, each
`NULL` if the model has none.

## Details

The variables are placed in layers. In a model with latent variables,
indicators form the first layer, each latent variable is one layer
beyond its indicators, and the regressions among the latent variables
order their row, predictors before outcomes, as in most published SEM
figures. A regression or covariance between variables that are not
neighbors in their row curves over the ones in between. In a model
without latent variables, the layers run from the variables with no
predictors to the last outcome. In serial mediation with two mediators
and a path that skips one, the mediators are raised (or, in a column, to
the left), so that every path is straight. Of other paths that curve
over variables in a line, longer ones rise higher.

A chain of five or more observed variables, one in each layer, is too
wide for a page as a row. It goes down like stairs instead (right, down,
right, down), so that paths that skip a variable are straight, too. The
variables are wide enough for their names, unless `observed` is given.
Set `direction` (e.g., `"right"`) for a row. A chain in which a path
skips two or more variables, or with covariances, is a row in any case.

Each latent variable is centered over the indicators that load on it
most, and each indicator group stays together.

Observed causes of latent variables (e.g., in a MIMIC model) are one
layer beyond them, across from the indicators, and centered over their
outcomes. They share the latent variables' row instead if they also
predict an observed variable, or if a higher-order latent variable is in
the way. With `direction = "left"`, causes are on the left and
indicators on the right.

Growth factors are in order of the power of time (intercept, slope,
acceleration), whatever their order in the syntax, with the waves in
order below them. They are recognized by their fixed loadings: they load
on the same variables, and those of the intercept are all the same. With
up to six waves, the factors are as far apart as the waves are, with
circles of the same area as the waves (if their names fit), and the
labels of their loadings are evenly spaced on one line above the waves.
Giving `node_sep`, `layer_sep`, `node_spacing`, or `layer_spacing`, or
`align_loadings = FALSE`, turns this off.

The general factor of a bifactor model is across from the group factors,
on the other side of the indicators, so that their loadings do not
cross. A general factor loads on every indicator of all the other latent
variables, of which there are at least two, and has no regressions or
covariances. Covariances fixed at 0 (e.g., with `orthogonal = TRUE` in
lavaan) are not drawn in these models. With `direction = "down"`, the
general factor is on top.

In a model with feedback loops (a nonrecursive model, such as `y1 ~ y2`
with `y2 ~ y1`), the variables of a loop share a layer. Two paths
between the same two variables are drawn side by side.

The label of a regression is in the middle of its path, unless it would
cover another path, label, or node there, as where the paths of a
cross-lagged model meet. Then it slides along its path to the nearest
place that covers the least, when the diagram is made and when its parts
are moved, restyled, or omitted. In a crowded model, some labels can
still overlap; a larger `layer_sep` gives them more room. To put a label
somewhere else, use `restyle(dg, "y ~ x label", position = 0.5)`, or
line labels up with
[`align_labels()`](https://wjschne.github.io/ggdiagram/reference/align_labels.md);
labels placed by either stay there.

Intercepts (`~1`) are drawn as triangles labeled `1`, each with a path
to its variable, beside the variable's variance (see `intercepts`).

Thresholds (`|`) are not drawn. Defined effects (`:=`), such as indirect
effects, are in `@effects`, and
[`show_effects()`](https://wjschne.github.io/ggdiagram/reference/show_effects.md)
lists them.

## Composites

A composite (`C <~ x1 + x2 + x3`) is a hexagon. Its indicators make it,
so the arrows run from them to it, labeled with their weights. Except
for that, it is laid out like a latent variable. Its ids are like those
of lavaan (e.g., `"C <~ x1"`), and in
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
and [`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md),
`"composites"` chooses the hexagons, `"weights"` the arrows, and
`"weight labels"` their labels.

The variances and covariances of the observed variables that make up a
composite are not drawn, because the model does not estimate them, and
they would hide the rest. If readers might take them for 0, say in the
figure's note that they are left out. `composite_covariances = TRUE`
draws them, and so does writing them in the model syntax. The variance
of a composite is drawn if it has predictors, as what they do not
explain. Otherwise, it follows from the indicators.

## Columns

A small model in which latent variables predict others is laid out in
two columns, so that its effects are straight: the variables with no
predictors are on the left, and those they predict, directly or through
others, are on the right. The indicators of each variable are on its
outer side.

By default, this is so if `direction` is not given, each column has one
or two variables, and at least one variable has two or more predictors.
In models with moderators, covariances of indicators, or paths both ways
between two variables, the latent variables are in one row, as they are
in larger models, whose columns would be too tall for a page.

With `columns = TRUE`, a model with more variables in a column is laid
out this way, too. With `columns = FALSE`, or any `direction`, the
latent variables are in one row. Models without regressions among latent
variables, and those with moderators, higher-order latent variables, or
indicators that load on more than one, cannot have columns. `node_sep`
is the gap between indicators. `layer_sep` is the gap between a latent
variable and its indicators, and, if it is given, between the columns,
too (3.6, or more for long labels, if it is not).

## Moderators

lavaan has only the product of two variables (e.g., `y ~ x + w + x:w`),
but a diagram of moderation has an arrow from the moderator to the path
that it changes. Such a product is drawn that way: the second variable
of the product (here, `w`) points at the path from the first one (`x`)
to the outcome, and the arrow has the label the product's path would
have. To make `x` the moderator, write `w:x`, or use `moderators = "x"`.

Moderators that nothing predicts go outside the other paths, on the side
where their arrows cross the fewest. Their variances, covariances, and
intercepts, and those of the products, are left out of the diagram, but
they are still in `@data`. With `moderators = FALSE`, the products are
observed variables, and nothing is left out. (In `@layout`, these
moderators have no `rank` or `order`.)

The arrow has the id of the product's path (e.g., `"y ~ x:w"`). It
follows its path when variables are moved, and
`restyle(dg, "y ~ x:w", to_position = 0.5)` sets where along the path it
ends. Removing the moderator's own path (e.g., `omit(dg, "y ~ w")`)
makes a conceptual diagram.

A product stays an ordinary variable if it has three or more variables,
if its first variable does not predict the same outcomes, or if it does
anything else in the model than predict. So does a product computed in
the data (e.g., a column `xw`).

## Panel models

With `waves = TRUE`, a model of one or two variables measured repeatedly
is laid out by wave: each wave is a column, from left to right, and each
variable has a row. The variables can be latent or observed. The
indicators of a latent variable are on the outer side of its row, and a
latent variable that spans the waves (e.g., a random intercept) is
beyond them. This suits cross-lagged panel models, with or without
random intercepts, and autoregressive models.

The waves are found from the regressions: the variables with no
predictors are the first wave, those they predict are the next, and so
on. Variables of neighboring waves with the most similar names (e.g.,
`anx1` and `anx2`) are in the same row. If this does not suit the model,
`waves` is a list with the names of the variables in each wave, in the
order of the rows (e.g., `list(c("anx1", "dep1"), c("anx2", "dep2"))`),
with `NA` for a variable that was not measured in a wave.

Variances and covariances fixed at 0 are not drawn. Random-intercept
models have many (e.g., the residual variances of the observed
variables), so a note to the figure should say that they are 0.
Covariances of residuals join the variables, even with
`residuals = "error"`. `layer_sep` is also the gap between waves and
between the two rows (3.5, or more for long labels, if it is not given).
A model with random intercepts is about as tall as it is wide, and its
labels need a large figure (e.g., 9 by 8 inches).

Models with three or more variables in each wave, with moderators, or
with other variables (e.g., covariates) are an error.

## Several groups

A model fitted to several groups (e.g.,
`lavaan::cfa(model, data, group = "school")`) has a diagram for each
group, all with the same layout, in facets. The variable of the facets
is `.group`, so `+ ggplot2::facet_wrap(~.group, nrow = 1)` arranges them
otherwise. With `groups = "combined"`, one diagram has the estimates of
all the groups on each path (e.g., `.45 / .62`), or one number where
they are the same. A dash stands for a group without the parameter.

[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md),
[`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md),
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md), and
the other functions that change a diagram change it in every group.
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md),
[`restyle_each()`](https://wjschne.github.io/ggdiagram/reference/restyle_each.md),
and [`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md)
take the names of groups in `group` to change only those (e.g.,
`restyle(dg, "x4", fill = "gold", group = "Pasteur")`). The diagram of
one group is `dg@groups[["Pasteur"]]`. The other properties of the
diagram, such as `@paths`, show the first group, and a style set in them
with `@` is set in every group.

The keyword `"equal"` chooses the parameters held equal across the
groups, `"fixed"` those fixed to the same value in all of them, and
`"free"` the others (e.g., `restyle(dg, "free", color = "firebrick")`).
`"equal labels"`, `"fixed labels"`, and `"free labels"` choose their
labels. Parameters held equal are equal only before they are
standardized, so use `estimates = "est"` to show that they are.

## Several models

A list of models (e.g., `list(Full = fit1, Partial = fit2)`) has a
diagram for each, in facets with the names of the list. Each variable is
in the same place in all of them, so that what differs can be seen. The
models can be fits, parameter tables, or syntax, but not multilevel
models or models with several groups. Whether they are nested, or were
fitted to the same data, is not checked.

A path that is in another model but not in this one, or that this one
fixes at 0, is dashed and gray, without a number. `@model_note` has a
sentence that says so, for the figure's note. A variable that a model
does not have is not drawn, and its place is empty. Two variables joined
by a covariance in one model and a path in another have no dashed line.

The keyword `"missing"` chooses the dashed paths, and `"differing"` the
paths that are drawn but that not every model has. For example,
`omit(dg, "missing")` leaves out the dashed paths, and
`restyle(dg, "differing", color = "firebrick")` colors the others.

`fit_measures = c("chisq", "cfi", "rmsea")` puts these below the names
of fitted models. With `groups = "combined"`, one diagram has the
estimates of all the models on each path (e.g., `.45 / .62`), with a
dash for a model without the path. The functions that change the groups
of a diagram change models in the same way, with the names of models in
`group`.

## Colors

With a
[`color_theme()`](https://wjschne.github.io/ggdiagram/reference/color_theme.md)
(e.g., `options(ggdiagram.theme = "ocean")`), colors show how the
variables go together. `color_by` chooses how:

- `"construct"`: each latent variable has a color, and so do its
  indicators, their variances, and the loadings between them. An
  indicator of several latent variables is neutral, but each of its
  loadings has the color of its latent variable. A general factor, and
  latent variables whose indicators are all latent, are neutral.

- `"role"`: latent variables have a fill of their own. In models without
  them, variables that only predict have one, and so do variables that
  are only predicted. Those that do both have the main fill.

- `"variable"`: each variable has a color, and so do its variance and
  the paths from it.

- `"none"`: all variables have the main fill.

If `color_by` is not given, a model with two or more latent variables is
colored by construct, if the theme has enough colors, and other models
by role. Without a theme, giving `color_by` uses the colors of
`"ocean"`, or `"slate"` on a dark page. Colors set in the functions that
make the parts (e.g., `latent = redefault(ob_latent, fill = "gold")`)
are kept, and
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
changes the others. Multilevel models have only the main fill.

## Two-level lavaan models

A lavaan model with two levels (`level:` in its syntax) is one diagram,
with the between level (e.g., schools) above and the within level (e.g.,
students) below, each on a band with its name. A variable in the model
at both levels is split into a part for each, as lavaan does: the
circles `y_B` and `y_W`, with an arrow from each to the box `y`, the
scores. A latent variable with the same name at both levels is also
`f_B` and `f_W`, as the two are different variables. For example:

    model <- "
      level: students
        read ~ .4*effort
      level: schools
        read ~ .5*effort + .3*size
    "
    ggdiagram() + ob_path_diagram(model)

In `labels`, a name goes with both parts of its variable
(`c(read = "Reading")`), unless a part has one of its own
(`c(read_B = "School<br>Mean")`). The levels are named as they are in
the syntax, or `Within` and `Between` if they are numbers there.
`labels = c(within = "Students", between = "Schools")` names them,
whatever they are in the syntax.

The scores are left out where there is no room for them between the
levels (two variables with parts at both levels are side by side in a
layer), or with `scores = FALSE`, which makes a smaller diagram. The
keyword `"score paths"` chooses the arrows to the scores in
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
and others. The bands follow the parts that are on them. Change how they
look with `@bands` (e.g., `d@bands@fill <- c("gray95", "gray90")`, for
the between and the within level), or remove them with
`d@bands <- NULL`.

A random slope (`y ~ rv("s")*x` in the within level) is a variable of
the between level, so it is a circle there, with its variance and what
predicts it. The path that it belongs to has its name and a dot, with no
number. The average slope is the intercept of the circle, which is drawn
unless `intercepts = FALSE`. lavaan has no standardized estimates for
these models, so the diagram of a fitted one has the unstandardized
estimates, and
[`show_variance()`](https://wjschne.github.io/ggdiagram/reference/show_variance.md)
and
[`show_intervals()`](https://wjschne.github.io/ggdiagram/reference/show_intervals.md)
cannot be used with it.

`direction` and `waves` cannot be used with two-level models. Those with
several groups are not supported yet.

## Multilevel models

A model fitted with
[`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) is drawn in the
style of Curran and Bauer (2007). The level-1 predictors are on the
left, the outcome is on the right, and the level-2 predictors (those
with one value in each group) are on top. The triangles `1_1` and `1_2`
are the intercepts of the two levels. Each intercept or slope that
varies among groups, or depends on a level-2 predictor, is a circle on
its path, with its random effect as an error node. An interaction of
predictors from different levels (e.g., `x:w`) is a path from the
level-2 predictor to the slope of the other one (`"b_x ~ w"`).

For example:

    fit <- lme4::lmer(Reaction ~ Days + (Days | Subject), lme4::sleepstudy)
    ggdiagram() + ob_path_diagram(fit, estimates = "symbols")

Coefficients have ids such as `"b_x"` and `"b_intercept"`. They are the
`latent` nodes, and stay on their paths when other variables move. One
that is moved itself stays where it is put.

For these models, `estimates` is `"est"` (the default), `"symbols"`
(Greek letters, such as the \\\gamma\_{01}\\ of a path), or `"none"`,
and `residuals` is `"error"` (the default) or `"none"`. Variances and
covariances are shown, not standard deviations and correlations.
`node_sep` is the distance between the rows of level-1 predictors, and
`layer_sep` the distance from them to the outcome. The diagram always
runs to the right with its intercepts, and has no significance stars.
Models with more than one grouping variable, or more than one set of
random effects (e.g., `(x || group)`), are not supported yet.

## References

Curran, P. J., & Bauer, D. J. (2007). Building path diagrams for
multilevel models. *Psychological Methods*, *12*(3), 283–297.
[doi:10.1037/1082-989X.12.3.283](https://doi.org/10.1037/1082-989X.12.3.283)

## See also

[`residual_style()`](https://wjschne.github.io/ggdiagram/reference/residual_style.md)
for the ways to draw residuals;
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md),
[`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md),
[`align_labels()`](https://wjschne.github.io/ggdiagram/reference/align_labels.md),
[`show_variance()`](https://wjschne.github.io/ggdiagram/reference/show_variance.md),
[`show_effects()`](https://wjschne.github.io/ggdiagram/reference/show_effects.md),
[`show_intervals()`](https://wjschne.github.io/ggdiagram/reference/show_intervals.md),
[place_path_diagram](https://wjschne.github.io/ggdiagram/reference/place_path_diagram.md),
[`arrange_indicators()`](https://wjschne.github.io/ggdiagram/reference/arrange_indicators.md),
and
[path_selectors](https://wjschne.github.io/ggdiagram/reference/path_selectors.md)
to change a diagram;
[`ob_observed()`](https://wjschne.github.io/ggdiagram/reference/sem_nodes.md),
[`ob_latent()`](https://wjschne.github.io/ggdiagram/reference/sem_nodes.md),
[`ob_composite()`](https://wjschne.github.io/ggdiagram/reference/sem_nodes.md),
[`ob_error()`](https://wjschne.github.io/ggdiagram/reference/sem_nodes.md),
and
[`ob_intercept()`](https://wjschne.github.io/ggdiagram/reference/ob_intercept.md)
for the nodes; and
[`get_depth()`](https://wjschne.github.io/ggdiagram/reference/get_depth.md)

## Additional properties

- `@observed`:

  An
  [`ob_ellipse`](https://wjschne.github.io/ggdiagram/reference/ob_ellipse.md)
  of the observed variables, with their names as `id`, or `NULL`

- `@latent`:

  An
  [`ob_circle`](https://wjschne.github.io/ggdiagram/reference/ob_circle.md)
  of the latent variables, with their names as `id`, or `NULL`

- `@composites`:

  An
  [`ob_ngon`](https://wjschne.github.io/ggdiagram/reference/ob_ngon.md)
  of the composites, with their names as `id`, or `NULL`

- `@errors`:

  An
  [`ob_circle`](https://wjschne.github.io/ggdiagram/reference/ob_circle.md)
  of error nodes, with `id`s such as `"e_x1"`, or `NULL`. A short arrow
  (`residuals = "arrow"`) comes from an error node without a border,
  whose label is at the start of the arrow.

- `@error_labels`:

  An
  [`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  of the residual variances, beside the error nodes, or `NULL`

- `@corner_labels`:

  An
  [`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  of the numbers at the upper right corners of variables (see
  [`residual_style()`](https://wjschne.github.io/ggdiagram/reference/residual_style.md)),
  with the names of the variables as `id`, or `NULL`

- `@intercepts`:

  An
  [`ob_intercept`](https://wjschne.github.io/ggdiagram/reference/ob_intercept.md)
  of the triangles of intercepts, with `id`s such as `"1_x1"`, or `NULL`

- `@paths`:

  Loadings, weights, regressions, and paths from moderators, error
  nodes, and intercepts, with `id`s in lavaan syntax (e.g.,
  `"visual =~ x1"` or `"x1 ~1"`); an
  [`ob_shape_list`](https://wjschne.github.io/ggdiagram/reference/ob_shape_list.md)
  if some are arcs

- `@variances`:

  Variances and residual variances, with `id`s such as `"x1 ~~ x1"`

- `@covariances`:

  Covariances, with `id`s such as `"visual ~~ textual"`

- `@layout`:

  A tibble with the position of each variable (`id`, `type`, `rank`,
  `order`, `x`, and `y`). Moved variables have no `rank` or `order`.

- `@data`:

  The lavaan parameter table the diagram was made from. That of a
  two-level model has a column `level` (`"within"` or `"between"`)

- `@bands`:

  The
  [`ob_rectangle`](https://wjschne.github.io/ggdiagram/reference/ob_rectangle.md)s
  behind the levels of a two-level lavaan model, with `id`s `"between"`
  and `"within"`; otherwise `NULL`

- `@levels`:

  For a two-level lavaan model, a list with the variables of each level;
  otherwise an empty list

- `@groups`:

  A list of the diagrams of the groups, by name, for a model with
  several groups, or of the models in a list of models; otherwise an
  empty list

- `@models`:

  The titles of the models in a list of models, by name; otherwise empty

- `@model_note`:

  What a diagram of several models leaves unsaid (e.g., what the dashed
  paths are), for the figure's note

- `@variables`:

  A tibble with each variable's name (`id`), `type` (`"observed"`,
  `"latent"`, or `"composite"`), and `role` (`"indicator"`, `"factor"`,
  `"composite"`, `"outcome"`, `"predictor"`, or `"other"`). The scores
  of a two-level lavaan model have the role `"scores"`. A multilevel
  model also has the type and role `"intercept"` and the role
  `"coefficient"`.

- `@shares`:

  The shares of each variable's variance, set by
  [`show_variance()`](https://wjschne.github.io/ggdiagram/reference/show_variance.md);
  no rows without them

- `@effects`:

  A tibble of the effects the model defines (e.g., `indirect := a*b`),
  described in
  [`show_effects()`](https://wjschne.github.io/ggdiagram/reference/show_effects.md);
  no rows without them

- `@effect_labels`:

  An
  [`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  of the list of effects, set by
  [`show_effects()`](https://wjschne.github.io/ggdiagram/reference/show_effects.md),
  or `NULL`

- `@intervals`:

  A tibble of the confidence intervals drawn as the widths of paths, set
  by
  [`show_intervals()`](https://wjschne.github.io/ggdiagram/reference/show_intervals.md);
  no rows without them

- `@interval_note`:

  What those widths mean, for the figure's note

- `@recipes,makers,outward,direction,error_text,error_sep,error_spacing,error_where,alignments,share_fill,corner_text,residual_covariances,effect_settings,interval_settings`:

  Internal: how each connector is made, where each error node goes, and
  settings from
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md),
  [`align_labels()`](https://wjschne.github.io/ggdiagram/reference/align_labels.md),
  [`show_variance()`](https://wjschne.github.io/ggdiagram/reference/show_variance.md),
  [`show_effects()`](https://wjschne.github.io/ggdiagram/reference/show_effects.md),
  and
  [`show_intervals()`](https://wjschne.github.io/ggdiagram/reference/show_intervals.md)

## Examples

``` r
model <- "
visual  =~ x1 + x2 + x3
textual =~ x4 + x5 + x6
"
fit <- lavaan::cfa(model, data = lavaan::HolzingerSwineford1939)
dg <- ob_path_diagram(fit)
dg
#> <ob_path_diagram>
#> * observed: 6
#> * latent: 2
#> * errors: 0
#> * error labels: 0
#> * intercepts: 0
#> * paths: 6
#> * variances: 8
#> * covariances: 1
#> Add it to a plot with `ggdiagram() + x`.
dg@latent
#> ── <ob_circle> 
#> # A tibble: 2 × 4
#>       x     y     r id     
#>   <dbl> <dbl> <dbl> <chr>  
#> 1  -3.6  4.99  1.44 visual 
#> 2   3.6  4.99  1.44 textual
dg@variables
#> # A tibble: 8 × 3
#>   id      type     role     
#>   <chr>   <chr>    <chr>    
#> 1 x1      observed indicator
#> 2 x2      observed indicator
#> 3 x3      observed indicator
#> 4 x4      observed indicator
#> 5 x5      observed indicator
#> 6 x6      observed indicator
#> 7 visual  latent   factor   
#> 8 textual latent   factor   

# change a part with @
dg@paths@color <- "gray40"
dg@latent["visual"]@fill <- "gray90"
ggdiagram(font_size = 14) + dg


# a model written as standardized syntax, in which w moderates the path
# from x to y
ob_path_diagram("y ~ .4*x + .3*w + .2*x:w")
#> <ob_path_diagram>
#> * observed: 3
#> * latent: 0
#> * errors: 0
#> * error labels: 0
#> * intercepts: 0
#> * paths: 3
#> * variances: 2
#> * covariances: 0
#> Add it to a plot with `ggdiagram() + x`.
```
