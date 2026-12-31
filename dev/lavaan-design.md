# Design proposal: path diagrams from lavaan models

Status: decided, 2026-12-07, and built (see "Decisions made" at the end, which records later changes; the options below are kept as proposed). Roadmap item: `dev/priorities.md`,
section 5.

## Goal

Turn a lavaan model into a path diagram made of ordinary ggdiagram objects
(nodes, paths, variances, covariances, labels), laid out and labeled
automatically, that the user can still change object by object before
plotting. The automation article's `fig-lavaan` example shows the manual
process this replaces: about 150 lines to rank variables, place nodes,
center latents over their indicators, and connect them with labeled paths.

**What sets it apart from other packages:** semPlot, lavaanPlot, tidySEM, and
semptools already draw lavaan models. ggdiagram's version should return
editable objects rather than a finished picture. Every node and path is a
shape that can be moved, restyled, connected, or labeled with the rest of
the package, and the diagram is a starting point rather than an end
product.

## Proposed user interface

```r
fit <- lavaan::cfa(model, data = d)

dg <- ob_path_diagram(fit)        # build the objects
ggdiagram() + dg              # plot them

# change anything before plotting
dg <- place(dg, "x1", from = "Gv", where = "left")
dg@paths@color <- "gray40"
ggdiagram() + dg
```

## Decisions

Each decision lists the options and a recommendation (**R**).

### 1. Name and return value

| Option | Notes |
|---|---|
| A. `ob_path_diagram()` returns a plot | Simplest. Edits mean rebuilding with arguments, as in other packages. |
| B. `ob_path_diagram()` returns a named list of objects, with a `ggplot_add()` method so `ggdiagram() + dg` works | Every object stays editable; matches how the package works elsewhere. |
| C. A new S7 class (`ob_sem`) | Most structured, but a large new class whose parts are other classes. Could follow later. |

**R: B.** The list has class `ggdiagram_path_diagram`, with these elements:
- `observed`: one `ob_ellipse` holding every observed node, each with its `id` set to its variable name.
- `latent`: one `ob_circle` holding every latent node, also named by `id`.
- `paths`: connectors for loadings and regressions.
- `variances`.
- `covariances`.
- `errors`: only when error nodes are drawn.
- `intercepts`: only when they are drawn.
- `data`: the parameter table used.

A `print()` method summarizes the parts. Because nodes are subset by `id`, `dg$observed["x1"]` works with no new code. The name `ob_path_diagram()` avoids the `ob_` prefix, which the package keeps for single shape classes (CLASS-1).

### 2. Input

Accept a fitted model, model syntax, or a parameter table, as `get_depth()` already does. Estimates are shown only when the input has them (a fit, or a table with `est` or `std.all`); syntax alone gives a diagram without numbers.

**R:** all three, through one internal `as_partable()` helper shared with `get_depth()`.

### 3. Layout

The layout has two parts: which layer each variable goes in (rank), and its order within the layer.

**Rank.**
- `get_depth()` follows loadings only. A layout also needs regressions (`~`), so that predictors come before outcomes.
- Proposal: indicators of latents form the outer layer. Each latent sits one layer beyond its indicators, as `get_depth()` already does. Structural regressions then put each outcome one layer past its latest predictor (the longest path).
- Nonrecursive models (feedback loops) stopped with an error in the first version. Since 2026-12-24, the variables of a loop share a layer (`R/path_loops.R`).

**Direction.**
- Measurement models read best with indicators at the bottom and latents above them, as in `fig-lavaan`.
- Path models read left to right, from predictors to outcomes.
- **R:** a `direction` argument (`"up"`, `"right"`, `"down"`, `"left"`). The default is `"up"` when the model has latent variables and `"right"` when it does not.

**Order within a layer.**
- **R:** follow the order in the model syntax. Center each latent over its primary indicators (those with the largest absolute standardized loading), as `fig-lavaan` does, so that cross-loadings do not drag a factor sideways. Space nodes with `sep`, as `ob_array()` does.
- Crossing-minimization (e.g., barycenter ordering) can come later; most published SEM figures are small enough that syntax order works when the user writes the model in reading order.

### 4. What is drawn

| lavaan operator | Drawn as | Default |
|---|---|---|
| `=~` loading | path from latent to indicator | on |
| `~` regression | path from predictor to outcome | on |
| `~~` residual variance | variance arrow on the node (option: an `ob_error()` node with a path) | on, as variance arrows |
| `~~` covariance | `ob_covariance()` between the two nodes, bent away from the diagram | on |
| `~1` intercept | `ob_intercept()` triangle with paths | off |
| `|` threshold, `:=` defined, `==` constraint | not drawn in the first version | — |
| `<~` composite | hexagon, with a path from each indicator (added later) | on |

**Residuals.**
- Variance arrows are compact.
- Error nodes are conventional in many fields, especially for endogenous latents (disturbances).
- **R:** `residuals = c("variance", "error", "none")`, with `"variance"` as the default.

### 5. Estimates and labels

**Which estimate.**
- **R:** `estimates = c("std.all", "est", "std.lv", "none")`. The default is `"std.all"` when the input has estimates, and `"none"` otherwise.
- Numbers are formatted with `round_probability()`, which already drops the leading zero, so loadings read `.72`. Values fixed at 0 or 1 show without decimals (`1`), and estimates that round to them keep them (`1.00`); floating-point noise is rounded away first (decided 2026-12-08).

**Significance.**
- Stars are discouraged in many journals, so they are off by default.
- **R:** a `signif` argument (default `FALSE`) adds stars from `pvalue`. Fixed parameters (e.g., marker loadings fixed to 1) are drawn as usual, with an option to label them or not.

**Node labels.**
- Variable names by default.
- `labels` takes a named vector to rename them (e.g., `c(x1 = "Visual Perception")`). Markdown works, as in all ggdiagram labels.

**Path labels** sit at the position the package already uses for connector labels, unrotated, as in `fig-lavaan`.

### 6. Styling

Styling builds on the new presets. The node and path makers are arguments, so users style a whole role with `redefault()`:

```r
ob_path_diagram(
  fit,
  observed = ob_observed,             # node maker for observed variables
  latent   = redefault(ob_latent, fill = "dodgerblue4", color = NA),
  error    = ob_error,
  path     = redefault(connect, resect = 2)
)
```

**R:** this design. It needs no new styling vocabulary, and anything a user can do with a preset carries over. Colors by factor (as in `fig-lavaan`) are left to the user to set on the returned objects in the first version.

### 7. Scope of the first version

**In scope:**
- one group and one level;
- CFA, hierarchical CFA, path models, and full SEM;
- the operators `=~`, `~`, `~~`, and optionally `~1`.

**Out of scope, for later versions:**
- multiple groups: one diagram per group, or a `group` argument choosing one;
- multilevel models;
- thresholds;
- composites (added 2026-12-31);
- automatic crossing reduction.

Asking for a group or level the first version doesn't support gives a clear error. It doesn't silently draw group 1.

## Implementation plan

1. **Layout engine.** `path_layout()` returns a tibble with one row per variable (`id`, `type`, `rank`, `order`, `x`, `y`). It is internal at first. It's pure data and easy to test against small models with known answers.
2. **Objects.** `ob_path_diagram()` builds the `observed` and `latent` nodes from the layout, then paths, variances, covariances, and labels from the parameter table, using the presets and `connect()`.
3. **Methods.** `ggplot_add()`, `print()`, and `[`, if subsetting the diagram by variable proves useful.
4. **Tests.** Value checks (TEST-1):
   - Node positions for a one-factor model, a hierarchical model, and a path model.
   - The count and endpoints of each kind of path.
   - That every path meets the edges of its nodes.
   - That labels hold the right estimates.
5. **Documentation.**
   - A help page with a small CFA example.
   - A new section in the automation article that replaces the manual `fig-lavaan` code with `ob_path_diagram()`, followed by examples of editing the result.

## Decisions made

On 2026-12-07 the maintainer accepted every recommendation above, with one change: the function is named `ob_path_diagram()` (not `sem_diagram()`). The settled design:

1. **Return value:** `ob_path_diagram()` returns a named list of objects (class `ggdiagram_path_diagram`) that is added to a plot with `+`. Changed on 2026-12-08 to option C: it returns an S7 `ob_path_diagram` object, whose parts are properties read and changed with `@` (e.g., `dg@latent["Gv"]@fill <- "gray90"`). Moving a node (with `place()` or by setting its `@center`) redraws what is attached to it, and `restyle()` and `align_labels()` change parts by `id` (see CLASS-1 in `dev/CONVENTIONS.md`).
2. **Input:** a fit, model syntax, or a parameter table.
3. **Layout:**
   - Layers come from loadings and regressions. Changed while writing the article (2026-12-07): in models with latent variables, layers come from loadings only, and regressions order the row of factors (predictors first), because stacking each outcome a layer above its predictor made a staircase with paths through nodes. A regression or covariance that passes over nodes in its row curves around them (`arc_bend` for paths; a wider `theta`, a new `ob_covariance()` argument, and more looseness for covariances). Models without latent variables keep layers by longest path.
   - `direction` defaults to `"up"` with latents and `"right"` without.
   - Order within a layer is syntax order, with latents centered over their primary indicators.
   - Feedback loops give an error.
4. **What's drawn:** loadings, regressions, variances, and covariances by default; intercepts are off.
5. **Residuals:** `residuals = "variance"` by default. With `residuals = "error"`, each error node is labeled with its residual variance, just beyond the node, instead of getting a variance arrow (changed while building it: a loop on a node that small is too short for ggarrow to draw, so it vanished).
6. **Estimates and stars:** `estimates = "std.all"` when the input has estimates; `signif = FALSE`.
7. **Styling:** node and path makers are arguments, built on the presets.
8. **First version:** one group and one level.

---

Drafted with AI assistance (Claude Opus 5.5, Anthropic). Reviewed and edited by [user/title], CEHD, Temple University.
