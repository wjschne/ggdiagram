# Change parts of a path diagram

Changes chosen parts of a diagram made by
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
as described here, or by
[`ob_graph()`](https://wjschne.github.io/ggdiagram/reference/ob_graph.md),
whose parts are chosen as its help page describes.

## Usage

``` r
restyle(x, id, ..., group = NULL)
```

## Arguments

- x:

  a diagram made by
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  or
  [`ob_graph()`](https://wjschne.github.io/ggdiagram/reference/ob_graph.md)

- id:

  which parts to change, as one of:

  - their `id`s, in lavaan syntax (e.g., `"visual =~ x1"`, `"x4 ~ x1"`,
    `"visual ~~ visual"`, `"visual ~~ textual"`, or `"e_x1 -> x1"` for a
    path from an error node), as a character vector;

  - the names of variables (e.g., `"visual"`, `"x1"`, `"e_x1"` for an
    error node, or `"1_x1"` for an intercept triangle);

  - one or more of these keywords: `"paths"` (all loadings, regressions,
    and paths from error nodes and moderators), `"loadings"`,
    `"weights"` (the arrows from indicators to composites),
    `"regressions"`, `"moderations"` (the arrows of moderators),
    `"error paths"`, `"score paths"` (the arrows to the scores of a
    two-level lavaan model), `"intercepts"` (the paths from intercept
    triangles), `"variances"`, `"latent variances"`,
    `"composite variances"`, `"observed variances"`, `"covariances"`,
    `"significant"`, `"nonsignificant"` (loadings, regressions, and
    moderations by their p-values at the .05 level; see
    [`nonsignificant_paths()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md));
    for variables, `"latent"`, `"composites"`, `"observed"`,
    `"error nodes"`, `"intercept nodes"`, and `"nodes"` (all of them);
    and for labels, the label keywords below, or the label of one part,
    its `id` followed by `" label"` (e.g., `"visual =~ x1 label"`,
    `"visual label"`, or `"e_x1 label"` for the residual variance beside
    an error node). Keywords can be mixed with `id`s in a character
    vector. A variable named like a keyword (e.g., `"latent"`) is
    changed with `@`;

  - a
    \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
    selection of the `id`s of paths, variances, and covariances (not
    variables), such as `starts_with("speed =~")` (the loadings of
    `speed`), `ends_with("~~ x1")`,
    `contains("=~") & !starts_with("g =~")`, or `all_of(my_ids)`.
    Keywords cannot be used inside a selection;

  - parts chosen by their place in the model, with
    [`indicators_of()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md),
    [`loadings_of()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md),
    [`paths_to()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md),
    [`variances_of()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md),
    [`labels_of()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md),
    and the other relationship selectors (e.g.,
    `loadings_of("visual", primary = FALSE)`, or
    `indicators_of("visual") |> labels_of()`), alone or with names, ids,
    and keywords in [`c()`](https://rdrr.io/r/base/c.html).

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  new settings, passed to the function that makes each part, or set on
  the chosen variables. A `label` can be text (one for all, or one for
  each chosen part, where `NA` keeps the text a part has), a function or
  formula given the text of all the chosen labels (e.g.,
  `label = \(x) paste0(x, "*")`), an
  [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md),
  or `character(0)` for no label.

- group:

  in a path diagram with several groups, the names of the groups to
  change; `NULL` for all of them. There, the keywords `"equal"`,
  `"fixed"`, and `"free"` (and `"equal labels"`, and so on) choose
  parameters by how they differ across groups (see
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)).
  In a diagram of several models, the names of models. There, the
  keywords `"missing"` and `"differing"` (and their labels) choose the
  paths that a model does not have, and those that not every model has.

## Value

the diagram, with the chosen parts rebuilt

## Details

Rebuilds chosen paths, variances, or covariances of a diagram made by
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
with new settings, keeping everything else (their ends, labels, and
placement, and all other parts) as it was. Settings are passed to the
function that made each part
([`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md),
[`ob_variance()`](https://wjschne.github.io/ggdiagram/reference/ob_variance.md),
or
[`ob_covariance()`](https://wjschne.github.io/ggdiagram/reference/ob_covariance.md),
or the functions given to
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)),
so they can be any of its arguments or style properties, such as
`looseness`, `color`, `linetype`, or `label`.

Changes made by hand to the chosen parts (e.g., with `@color`) are
replaced, because the parts are rebuilt. Other parts keep them.

A setting that is a vector with one value for each chosen part gives
each part its own value, in the order the parts were chosen (e.g.,
`restyle(dg, "latent variances", color = c("red", "gold", "blue"))`).
For settings whose value for one part is itself a vector (`gradient`,
`shade`, `pattern`, `shadow`, `label.margin`, and `label.padding`), give
a list with one for each part (e.g.,
`gradient = list(c("red", "gold"), c("red", "blue"))`); a vector is one
value for all.

Variables (latent and observed variables, error nodes, and intercept
triangles) can be chosen too, by name or with keywords such as
`"latent"`. Their settings are set on them as `@` would set them (e.g.,
`fill`, `color`, `linewidth`, or `label`), so they must be properties of
the variables; a setting with one value for each chosen variable gives
each its own, in the order they were chosen. Settings that change their
size or shape (e.g., `radius`, or `a` and `b` for observed variables)
redraw the paths, variances, and covariances attached to them. Variables
are moved with
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md), not
with `restyle()`. When variables and other parts are chosen together,
every setting must be a property of the variables.

Labels are chosen with label keywords: `"latent labels"`,
`"composite labels"`, `"observed labels"`, and `"node labels"` for the
names of variables; `"path labels"`, `"loading labels"`,
`"weight labels"`, `"regression labels"`, `"intercept labels"`,
`"variance labels"`, `"covariance labels"`, `"significant labels"`, and
`"nonsignificant labels"` for estimates; and `"error labels"` for the
residual variances beside error nodes. Their settings are properties of
[`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
(e.g., `color`, `size`, `fill`, or `fontface`), and are kept when the
parts are redrawn (e.g., by
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)).
`label` sets their text: text (one for all, or one for each label
chosen), or a function (or formula) given the text of the chosen labels
that are shown and returning their new text (e.g.,
`restyle(dg, "regression labels", label = replace_greek_text)`). A
`position` (along the path, from its start) takes the labels out of an
alignment from
[`align_labels()`](https://wjschne.github.io/ggdiagram/reference/align_labels.md),
which the labels of loadings have by default. `NA` keeps a label's text.
The new text is kept when the diagram is redrawn, but the layout does
not make room for it; to have it do so, give the function as
`path_labels` in
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md).
The text of a variable's label can also be changed by choosing the
variable (e.g., `restyle(dg, "visual", label = "Visual")`).

The ends of paths and covariances can be set with `from` and `to` as
anchors of their nodes: a named point of the node, such as `"north"` or
`"northeast"`, or an angle, as a number of degrees, a
[`degree()`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md),
[`radian()`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md),
or
[`turn()`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md),
or a name such as `"left"`. Anchors are found on the node whenever the
part is rebuilt, so they follow the node when it is moved with
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md). (A
point, such as `dg@observed["x1"]@north`, can be given too, but stays
where it is.) For a covariance, `from` is the first variable of its `id`
and `to` the second.

Error nodes take `where`, the side of their variable they are on (a
number of degrees, an angle, or a name such as `"left"`; `NA` returns
them to the outer side), and `sep` (between edges) or `spacing` (between
centers), their distance from it (e.g.,
`restyle(dg, "e_x1", where = "left", sep = 1)`). The residual variance
beside each one moves with it, and both are kept when the diagram is
redrawn (e.g., by
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)).

## See also

[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)

## Examples

``` r
model <- "
visual  =~ x1 + x2 + x3
textual =~ x4 + x5 + x6
visual ~~ textual
"
dg <- ob_path_diagram(model)

# taller variance loops on the latent variables
dg <- restyle(dg, "latent variances", looseness = 2)

# the loadings of textual, with a tidyselect helper
dg <- restyle(dg, starts_with("textual =~"), color = "firebrick")

# the indicators of visual, chosen by their place in the model
dg <- restyle(dg, indicators_of("visual"), fill = "#FFF2E8")

# one loading, by its id, which ends at the north anchor of x1, and a
# covariance that leaves visual at 30 degrees
dg <- restyle(dg, "visual =~ x1", to = "north", linewidth = 1)
dg <- restyle(dg, "visual ~~ textual", from = degree(30))

# variables: a fill for each latent variable, and a new label
dg <- restyle(dg, "latent", fill = c("#DEEFEC", "#FFF2E8"))
dg <- restyle(dg, "visual", label = "Visual")

# labels: bold names
dg <- restyle(dg, "latent labels", fontface = "bold")
ggdiagram(font_size = 14) + dg
```
