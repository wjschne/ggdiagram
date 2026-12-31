# Changelog

## ggdiagram (development version)

### Breaking changes

- The font, line width, and point size given to
  [`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md)
  are for its own plot. Before, they became the defaults of the R
  session, so a second
  [`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md)
  changed diagrams already made, and ordinary ggplots changed too. A
  script that called `ggdiagram(font_size = 20)` once and then added
  objects to
  [`ggplot()`](https://ggplot2.tidyverse.org/reference/ggplot.html)
  should start those plots with `ggdiagram(font_size = 20)`, or set the
  session’s defaults with
  [`ggplot2::update_geom_defaults()`](https://ggplot2.tidyverse.org/reference/update_defaults.html).
- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  draws a product of two variables, such as `x:w` in `y ~ x + w + x:w`,
  as an arrow from the moderator `w` to the path from `x` to `y`,
  instead of as a variable named `x:w`. The variance, covariances, and
  intercept of the product and of a moderator that nothing predicts are
  not drawn. Use `moderators = FALSE` for the old drawing. Models
  without such products are drawn as before.
- A position past the last of an object’s shapes (e.g., `x[9]` when `x`
  has 2) is an error that says how many there are, as an unknown `id`
  is. Before, it gave a shape with missing values or an unhelpful error,
  depending on the class. To choose only positions that exist, use
  `x[i[i <= length(x)]]`.
- [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  and
  [`ob_covariance()`](https://wjschne.github.io/ggdiagram/reference/ob_covariance.md)
  are black, not the color of the fill, when they join shapes that are
  given a `fill` but no `color`, to match the black outline these shapes
  are drawn with. Before, a connector between two shapes made with
  `fill = "white"` was white, and could not be seen on a white page. For
  the old color, give it (e.g., `connect(a, b, color = "blue")`), or
  give the shapes `color = NA`. Polygons, regular polygons, stars, and
  intercepts have no outline when `color` is not set, so they still give
  their fill.
  [`ob_variance()`](https://wjschne.github.io/ggdiagram/reference/ob_variance.md)
  now does the same: on regular polygons, stars, and intercepts given
  only a `fill`, it has the color of the fill, not black.
- Connectors, covariances, and variances of shapes with no outline
  (e.g., `color = NA`) take a darker shade of the `fill` if it is too
  pale for a line, with a contrast of at least 4.5 to 1 with the page.
  Before, they had the color of the fill as it is, so arrows between
  pale boxes could hardly be seen. For the old color, give it (e.g.,
  `connect(a, b, color = a@fill)`).
- All the variances of an
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  have the same size and shape. Before, the size of each depended on its
  variable, so those of latent variables were larger, those of flat
  boxes were tiny, and the arrowheads of those on boxes leaned outward.
  `variance = redefault(ob_variance, width = 1)` sets another size, and
  `variance = \(...) ob_variance(...)` draws them as before.
- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  a covariance between neighboring observed variables that show
  variances or errors is a shallow curve, with its label just beyond it.
  Before, it was taller than it was wide. Covariances meet each variable
  between its variance and its corner, so that fewer arrowheads touch.
  To draw one as before, set its angle:
  `restyle(dg, "x1 ~~ x2", theta = 55)`.
- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  the loadings of an indicator that several latent variables share meet
  the middle of its side, spread apart. Before, they pointed at its
  center, and arrowheads could collide between neighboring indicators.
- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  the variables of a middle layer are further apart if two or more paths
  pass through it to a later one. Before, with two predictors and two
  mediators, the direct paths cut the corners of the mediators, and
  their labels were on the boxes. Giving `node_sep` or `node_spacing`
  turns this off.
- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  the loadings of a wide row of indicators (about 10 or more) are
  longer, so that there is room for their labels and arrowheads. Before,
  the labels of five factors with three indicators each covered their
  loadings. Giving `layer_sep` or `layer_spacing` turns this off.
- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  the factors of a growth model with up to six waves are as far apart as
  the waves, centered above them, and have the same area. Their
  loadings’ labels are evenly spaced on one line, where before many were
  on other arrows. Giving `node_sep` or `layer_sep` turns this off.
- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  the mediators of a serial mediation model with two are raised above
  the predictor and outcome, so that every path is straight. Of other
  paths that curve over variables in a line, longer ones rise higher.
  Before, their curves had about the same height and lay on one another.
- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  the general factor of a bifactor model is across from the group
  factors, on the other side of the indicators. Before, it was beside
  them, so its loadings crossed theirs. The indicators are in the order
  of their group factors, and covariances fixed at 0 are not drawn.
- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  observed causes of latent variables (e.g., in a MIMIC model, or
  predictors of growth factors) are in a layer of their own, across from
  the indicators and centered over their outcomes. Before, they were in
  the row of the latent variables, and many of their paths curved over
  it.
- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  a wide row of indicators (six or more of one latent variable, with the
  default nodes) is further from its latent variables, so that the outer
  arrows do not meet the corners of their boxes. In a figure of the same
  size, such a diagram can be drawn smaller. Give `layer_spacing = 5`
  for the distance before.
- The label of a line, which takes the line’s color, is darker (or
  lighter, on a dark label box) than the line if it would be hard to
  read, just enough for a contrast of 4.5 to 1. For example, the label
  of a `"gold"` arrow is dark gold. Before, labels of light lines, such
  as faded paths, were hard to read. Give the label a `color` to choose
  it (e.g., `label = ob_label("a", color = "gold")`). For a label with
  no box, such as text beside a segment, what counts is the filled shape
  that it is on, or the background of the plot’s theme.
- Short labels of segments and straight connectors are level and on the
  line, which they interrupt. Before, all text was beside the line and
  turned with it, which made short labels (e.g., `.45`) hard to read on
  steep lines. Text of more than 5 characters is still beside the line,
  and so is a set of labels in which any is that long. For the former
  placement, use `label_sloped = TRUE`. An
  [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md),
  and labels of arcs, paths, and curves, are placed as before.
- The box of a label on a line has the color of what is behind it: the
  filled shapes that the label is on, or the background of the plot’s
  theme. Before, it was white, which showed on dark slides and tinted
  shapes. On a white page nothing changes. A `fill` that is given to the
  label is kept, including `"white"`. To tell the two apart, the `fill`
  of a label that is not given one is now `"grey100"`, R’s other name
  for white. The box stays white if the label has a `color` of its own
  that would be hard to read otherwise.
- Polygons, regular polygons, intercepts, stars, Reuleaux polygons,
  trapezoids, cylinders, clouds, callouts, block arrows, wedges, and
  circular segments that are not given a `fill` have none, and a black
  outline, as circles, ellipses, and rectangles have. Before, they were
  black or nearly black, so that black labels on them could not be read.
  Those with a `fill` are drawn as before. For the former look, use
  `fill = "gray20"` (`fill = "black"` for wedges and circular segments).
  A label that was made white for the dark fill needs a `fill` behind
  it, or another color.
- The label of an arrow is centered on the line that can be seen, not
  counting the arrowhead, at any figure size. Before, it was halfway
  along the whole arrow, which put it too close to the arrowhead, above
  all on short arrows. This moves labels slightly toward the start of
  arrows with a head at one end; those of lines without heads, or with
  the same head at both ends, stay. Labels that are given a position,
  that are lined up (such as those of loadings), or that slide to avoid
  something also stay. For the exact middle, as before, use
  `ob_label("a", position = 0.5)`. The default `position` of an
  [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  is now `NA` instead of `0.5`.
- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  the covariance of two mediators side by side is between them, and they
  are further apart, so that its label has room. Before, it left where
  the paths to the outcome do, and its label could be on the direct
  path. Giving `node_sep` or `node_spacing` turns off the extra room.
- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  the covariance of two mediators with others between them passes close
  to those, and the variance of a mediator between others is at its
  corner, out of the way of the covariances. The layers beside such
  mediators are further apart, unless `layer_sep` or `layer_spacing` is
  given. Before, the covariance of the outer two of three mediators
  could run through the outcome.
- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  covariances are drawn again when
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  moves a variance beside them (`where`), so that they keep out of its
  way.
- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  a chain of five or more observed variables, one in each layer, goes
  down like stairs, with variables wide enough for their names. Before,
  it was one row, in which names overflowed at ordinary page widths. For
  a row, set `direction = "right"`. Chains with covariances, or with a
  path that skips two or more variables, are still rows
  ([\#11](https://github.com/wjschne/ggdiagram/issues/11)).
- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  a small model in which latent variables predict others is in two
  columns: the variables with no predictors on the left, those they
  predict on the right, and the indicators on the outside. Before, its
  latent variables were in one row, so effects that are compared could
  be a short arrow and a long arc. This applies to models with one or
  two variables in each column, if one of them has two or more
  predictors and no covariances join indicators. For the row, set
  `columns = FALSE` or a `direction`.

### New features

- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  draws lavaan models with composites (`C <~ x1 + x2 + x3`), which were
  an error before. A composite is a hexagon, with an arrow from each of
  its indicators, labeled with its weight. The variances and covariances
  of the indicators, which the model does not estimate, are left out;
  `composite_covariances = TRUE` draws them. New
  [`ob_composite()`](https://wjschne.github.io/ggdiagram/reference/sem_nodes.md)
  makes the hexagon, and the argument `composite` changes it. In
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  and [`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md),
  `"composites"`, `"weights"`, and `"weight labels"` choose the parts.
- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  has an argument `columns`: `TRUE` lays out larger structural models in
  two columns, too, and `FALSE` puts the latent variables of any model
  in one row.
- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  draws lavaan models with two levels (`level:` in the syntax), which
  were an error before. The between level is above and the within level
  below, each on a band with its name. A variable at both levels has a
  circle for each of its parts (y_(B) and y_(W)), and its scores are in
  a box between the levels. `scores = FALSE` leaves the scores out. A
  random slope (`rv("s")*x`) is a circle in the between level, and its
  path has its name and a dot. Models with several groups are not
  supported yet.
- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  draws several models in one layout, to show how they differ:
  `ob_path_diagram(list(Full = fit1, Partial = fit2))`. A path that one
  model has and another lacks (or fixes at 0) is dashed and gray where
  it is missing. The keywords `"missing"` and `"differing"` choose these
  paths in
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  and [`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md),
  the new argument `fit_measures` puts measures such as the CFI below
  the models’ names, and `groups = "combined"` puts the estimates of all
  the models in one diagram. `@model_note` says what the dashes mean,
  for the figure’s note.
- Paths of a path diagram can be chosen by their p-values:
  `restyle(dg, "nonsignificant", color = "gray65")` draws the paths that
  are not significant at the .05 level in gray, and
  `omit(dg, "nonsignificant")` leaves them out. `"significant"` chooses
  the others, and `"nonsignificant labels"` their labels. New
  [`nonsignificant_paths()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md)
  and
  [`significant_paths()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md)
  do the same at another `level`, and can include covariances. Each
  group of a model uses its own p-values.
- [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  draws one line that branches to several shapes, or several lines that
  merge into one arrowhead:
  `connect(a, b, route = "vhv", trunk = TRUE)`, where `a` or `b` is one
  shape and the other holds several. All of the lines turn at the same
  place, and what they share is drawn once. A number (e.g.,
  `trunk = 0.25`) moves the crossbar. Given the arrows of a tree, it
  draws a trunk for each parent.
- `ob_graph(route = "elbow", trunk = TRUE)` has arrows share lines, as
  `connect(trunk = TRUE)` does: the arrows from a node to several in the
  next layer are one line that branches, and arrows from several nodes
  merge into one arrowhead. A node that the trunks of several nodes
  reach has an arrowhead for each, side by side. Arrows that skip a
  layer or run backward have lines of their own.
- [`suggest_size()`](https://wjschne.github.io/ggdiagram/reference/suggest_size.md)
  finds the shape of figure that a diagram fills, and the smallest
  figure of that shape in which
  [`check_diagram()`](https://wjschne.github.io/ggdiagram/reference/check_diagram.md)
  finds the fewest problems.
  [`check_diagram()`](https://wjschne.github.io/ggdiagram/reference/check_diagram.md)
  mentions a better size when the figure is much too tall or too wide
  for the diagram.
- New options change ggdiagram’s defaults: the font, font size, line
  width, point size, and background of
  [`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md)
  plots; the color of lines and text (`ggdiagram.ink`) and the fill of
  shapes; the arrowhead, its size, and its gap from nodes; which labels
  are level on segments; the number of decimals and the leading zero of
  estimates; and the residuals, spacing, alignment of loadings, stars,
  and groups of
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  (e.g.,
  `options(ggdiagram.font_family = "serif", ggdiagram.residuals = "lisrel")`).
  [`?ggdiagram_options`](https://wjschne.github.io/ggdiagram/reference/ggdiagram_options.md)
  lists them all. What is given in the code is used instead of an
  option, and a value that cannot be used is reported by the option’s
  name.
  [`set_default_arrowhead()`](https://wjschne.github.io/ggdiagram/reference/arrowhead.md)
  and
  [`set_default_arrowhead_length()`](https://wjschne.github.io/ggdiagram/reference/arrowhead_length.md)
  now set the matching option.
- Color themes set all the colors of a diagram at once:
  `options(ggdiagram.theme = "ocean")`. The themes are `"temple"`,
  `"gray"` (for printing), `"ocean"`, `"warm"`, and `"slate"` (for dark
  slides), and the new
  [`color_theme()`](https://wjschne.github.io/ggdiagram/reference/color_theme.md)
  makes others from them. Colors that are given, in the code or with
  another option, are used instead.
  [`ob_graph()`](https://wjschne.github.io/ggdiagram/reference/ob_graph.md)
  fills exposures and outcomes with the theme’s colors.
- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  has an argument `color_by`, for what colors stand for: `"construct"`
  (each latent variable, its indicators, and its loadings have a color),
  `"role"`, `"variable"`, or `"none"`. With a color theme, models with
  two or more latent variables are colored by construct, and others by
  role. Without a theme, diagrams are not colored unless `color_by` is
  given.
- New
  [`choose_options()`](https://wjschne.github.io/ggdiagram/reference/choose_options.md)
  asks about ggdiagram’s options one at a time, shows the effect of each
  change on a sample diagram, and gives the code that sets what you
  chose. New
  [`diagram_settings()`](https://wjschne.github.io/ggdiagram/reference/diagram_settings.md)
  lists the options, their values, and which differ from the defaults.
- [`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md)
  has a `paper` argument, the color of the background, named as in
  ggplot2’s themes (e.g., `ggdiagram(paper = "#FFF2E8")`). The white box
  of a label on its own takes that color.
- [`ob_variance()`](https://wjschne.github.io/ggdiagram/reference/ob_variance.md)
  has a `width`, the distance between its two ends. Variances with the
  same `width` have the same size and shape on every object.
- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  draws moderators (see Breaking changes). The second variable of a
  product is its moderator, and `moderators = "x"` names another.
  Moderators go where their arrows cross the fewest paths. The arrows
  follow their paths when variables are moved,
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  changes them by id (`"y ~ x:w"`) or with the keywords `"moderations"`
  and `"moderation labels"`, and omitting a moderator’s own path
  (`omit(dg, "y ~ w")`) makes a conceptual diagram.
- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  draws lavaan models with several groups: a diagram for each group,
  with the same layout, in facets, or (`groups = "combined"`) one
  diagram with the estimates of every group on each path (e.g.,
  `.45 / .62`). Functions that change a diagram change every group, and
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md),
  [`restyle_each()`](https://wjschne.github.io/ggdiagram/reference/restyle_each.md),
  and [`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md)
  gain `group` to change only some. The keywords `"equal"`, `"fixed"`,
  and `"free"` choose parameters by how they differ across groups, as in
  `restyle(dg, "free", color = "firebrick")` for a figure of measurement
  invariance. The diagram of one group is in the new `@groups`.
- [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  can start or end on a line: a segment, path, Bézier curve, or arc,
  such as another connector. New `from_position` and `to_position` set
  where along it, from 0 to 1 (the middle by default). For example,
  `connect(moderator, connect(x, y), to_position = 0.6)`.
- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  lays out panel models by wave with `waves = TRUE`: a column for each
  wave and a row for each variable, with indicators and random
  intercepts outside. It takes one or two variables in each wave, latent
  or observed. `waves` can also be a list of the variables in each wave.
- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  draws models with feedback loops (nonrecursive models), such as
  `y1 ~ x1 + y2` with `y2 ~ x2 + y1`. Before, they were an error. The
  variables of a loop share a layer, two paths between the same two
  variables run side by side, and the last path of a longer loop curves
  over the variables in between.
- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  draws residuals in more ways. `residuals = "arrow"` draws a short
  arrow from each residual variance, and `"ram"`, `"lisrel"`, and
  `"amos"` follow those notations (e.g.,
  `ob_path_diagram(fit, residuals = "lisrel")` has short arrows from δ,
  ε, and ζ). New
  [`residual_style()`](https://wjschne.github.io/ggdiagram/reference/residual_style.md)
  starts from one of these styles and changes the names of the
  residuals, their numbers (variances, path coefficients, or R-squared),
  where the numbers go, and which variables have them. Numbers at the
  corners of variables are the diagram’s `@corner_labels`.
- New
  [`ob_trapezoid()`](https://wjschne.github.io/ggdiagram/reference/ob_trapezoid.md)
  draws trapezoids, the flowchart shape for a manual operation, from a
  center, the `width` of the bottom side, a `height`, and the angles
  inside its bottom corners (`left_angle` and `right_angle`, 60 degrees
  by default, as in TikZ’s `trapezium`). The center is the middle of the
  line halfway up, so labels sit in the middle. New
  [`ob_parallelogram()`](https://wjschne.github.io/ggdiagram/reference/ob_trapezoid.md),
  a trapezoid with `right_angle = 120`, draws the flowchart shape for
  input and output. Trapezoids can be labeled, rounded, placed,
  connected, rotated, rescaled, reflected, and intersected like other
  polygons.
- New
  [`ob_block_arrow()`](https://wjschne.github.io/ggdiagram/reference/ob_block_arrow.md)
  draws block arrows (TikZ’s `single arrow`), filled shapes for a flow
  or a step in a flowchart. Before it is turned by `angle`, an arrow
  points right and fills a box `width` long and `height` high, like a
  rectangle of that size; `head_length` and `shaft_height` set the head
  and shaft (both `height / 2` by default, a right angle at the tip).
  New
  [`ob_double_arrow()`](https://wjschne.github.io/ggdiagram/reference/ob_block_arrow.md),
  a block arrow with `heads = 2`, has a head at each end (TikZ’s
  `double arrow`).
- New
  [`ob_cylinder()`](https://wjschne.github.io/ggdiagram/reference/ob_cylinder.md)
  draws cylinders, the flowchart shape for a database or stored data
  (TikZ’s `cylinder`). Before it is turned by `angle`, a cylinder stands
  upright in a box `width` wide and `height` high, like a rectangle of
  that size, with elliptical ends `cap_height` deep (`width / 4` by
  default). The front rim of its top is drawn in its `color` (black when
  none is set). Its edges, normals,
  [`inside()`](https://wjschne.github.io/ggdiagram/reference/inside.md),
  and crossings with lines and segments are exact.
- New
  [`ob_cloud()`](https://wjschne.github.io/ggdiagram/reference/ob_cloud.md)
  draws clouds (TikZ’s `cloud`): `puffs` arcs of `puff_arc` degrees
  around an ellipse, fitting a `width` by `height` box.
- New
  [`ob_callout()`](https://wjschne.github.io/ggdiagram/reference/ob_callout.md)
  draws callouts, a box (`type = "rectangle"`) or an ellipse
  (`type = "ellipse"`) with a pointer whose tip is the point `pointer`
  (TikZ’s `rectangle callout` and `ellipse callout`), or a cloud
  (`type = "cloud"`) whose pointer is a trail of shrinking `bubbles`
  (TikZ’s `cloud callout`). The pointer’s base, `pointer_width` wide,
  sits where the line from the center to the tip leaves the body.
  [`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md),
  [`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md),
  [`rescale()`](https://wjschne.github.io/ggdiagram/reference/rescale.md),
  [`reflect()`](https://wjschne.github.io/ggdiagram/reference/reflect.md),
  and
  [`stretch()`](https://wjschne.github.io/ggdiagram/reference/stretch.md)
  move the tip with the body;
  [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)
  and
  [`ob_array()`](https://wjschne.github.io/ggdiagram/reference/ob_array.md)
  move only the body, so the tip stays on what it points at. Rounded
  corners (`vertex_radius`, in plot units) are drawn in the outline, so
  the pointer is kept.
- Labels can wrap to a width (TikZ’s `text width` and `align`):
  `text_width` in
  [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  and
  [`ob_style()`](https://wjschne.github.io/ggdiagram/reference/ob_style.md)
  is the width of the text in plot units, and `halign` (0, 0.5, or 1, or
  `"left"`, `"center"`, or `"right"`) aligns the lines, following
  `hjust` when it is not set. For example,
  `ob_rectangle(width = 3, height = 2, label = ob_label("Send the *revised* form to the committee", text_width = 2.6))`.
  Wrapped text can be turned to any angle,
  [`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md)
  leaves room for it, connectors end at the edge of its box, and
  [`rescale()`](https://wjschne.github.io/ggdiagram/reference/rescale.md)
  rescales its width. `text_width = Inf` takes the width from the shape
  that holds the label: the whole width of a rectangle, the square
  inside a circle, and the widest box that fits around the label in any
  other closed shape. If such text still does not fit inside its shape,
  there is a warning when the plot is drawn. Labels that use neither are
  drawn as before.
- [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  and
  [`ob_style()`](https://wjschne.github.io/ggdiagram/reference/ob_style.md)
  gain `valign` (`"top"`, `"middle"`, `"bottom"`, or a number from 0 to
  1), which puts the text of a shape’s label at the top or bottom of the
  shape, so that headings line up across a row of boxes. With
  `text_width = Inf` and `halign`, text can go in a corner. In round
  shapes, it goes as near to the edge as it fits. In boxes with the
  `same_height`, it sets where the text goes in the extra height.
- [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  gains `same_width` and `same_height`: the boxes of its labels are all
  as wide (or as tall) as the largest, so that a column of boxes lines
  up ([\#4](https://github.com/wjschne/ggdiagram/issues/4)). For
  example,
  `ob_label(c("Start", "A much longer step"), center = ob_point(0, c(1, 0)), fill = "lightblue", same_width = TRUE)`.
  The size is worked out when the plot is drawn, connectors end at the
  edges of the boxes, and a label taken from the others (e.g., `x[1]`)
  keeps the size it has among them. Labels made separately share a size
  when they are bound with
  [`bind()`](https://wjschne.github.io/ggdiagram/reference/bind.md).
- New
  [`ob_graph()`](https://wjschne.github.io/ggdiagram/reference/ob_graph.md)
  draws a causal diagram, a flowchart, or a tree from a table of its
  arrows (`from` and `to`). It places the nodes in layers, in an order
  in which few arrows cross, and joins them with straight or bent arrows
  (`route = "direct"`) or with horizontal and vertical legs
  (`route = "elbow"`) that go around the nodes in their way. Loops are
  allowed. A column `heads` makes two-headed arrows (e.g., for
  unmeasured confounding), which are curved and have names such as
  `"a <-> b"`. An arrow from a node to itself is a small loop on a free
  side of the node, or the side set with `where`. Labels of arrows slide
  along them to keep clear of other arrows, labels, and nodes. Text
  wraps to the room in its node, with a warning if it does not fit. A
  second table can give nodes labels, positions, types, and styles. As
  with
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  arrows follow when nodes are moved with
  [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md) or
  [`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md),
  and
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  and [`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md)
  change or remove parts by name (e.g.,
  `restyle(dg, "Tutoring -> Achievement", color = "red")`). See the new
  article “Diagrams from Edge Lists.”
- [`ob_graph()`](https://wjschne.github.io/ggdiagram/reference/ob_graph.md)
  also draws graphs made with the dagitty and ggdag packages:
  `ob_graph(dagitty::dagitty("dag{x -> y}"))`. Exposures and outcomes
  are filled, adjusted variables are rectangles, latent variables have a
  dashed outline, and labels set with ggdag are used. The nodes are
  placed automatically, or with `positions = "dag"` where the graph puts
  them. The default `node` now has these types (`"exposure"`,
  `"outcome"`, and `"adjusted"`) for tables of arrows, too.
- New
  [`check_diagram()`](https://wjschne.github.io/ggdiagram/reference/check_diagram.md)
  lists the problems in a drawn diagram in words, for anyone who writes
  a diagram without looking at each version of it, including AI
  assistants. For a figure of a given size, it finds shapes that overlap
  or hide others, text that does not fit its shape, text that is hard to
  read on what is behind it (a contrast under 3 to 1), cannot be seen,
  or is on another shape, text, or arrow, arrows that run through shapes
  or are too short to draw, and anything past the edge of the figure.
  `ignore` leaves out chosen checks.
- New
  [`ob_group()`](https://wjschne.github.io/ggdiagram/reference/ob_group.md)
  makes several shapes, connectors, and labels act as one (TikZ’s
  `scope` and `pic`).
  [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md),
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md),
  [`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md),
  [`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md),
  [`rescale()`](https://wjschne.github.io/ggdiagram/reference/rescale.md),
  [`reflect()`](https://wjschne.github.io/ggdiagram/reference/reflect.md),
  and
  [`stretch()`](https://wjschne.github.io/ggdiagram/reference/stretch.md)
  treat a group as a single shape, and connectors stop at the box around
  its members or at a member that fills that box (e.g., a card or a
  cloud behind the others). Members are read and replaced by `id` or
  position (e.g., `g["a"]@fill <- "red"`). Styles given to
  [`ob_group()`](https://wjschne.github.io/ggdiagram/reference/ob_group.md)
  are defaults for its members, and styles set later (e.g.,
  `g@color <- "red"`) replace those of every member.
- New
  [`ob_parts()`](https://wjschne.github.io/ggdiagram/reference/ob_parts.md)
  draws a box divided into rows or columns, each with its own text
  (TikZ’s `rectangle split`), as in class diagrams, database tables, and
  flowchart steps with a heading. For example,
  `ob_parts(c(name = "**Animal**", fields = "name<br>age"))`. A part
  given as a list is divided the other way, so rows can have columns.
  Rows are sized by their lines of text, or by `height` and `ratio`. The
  box is an
  [`ob_group()`](https://wjschne.github.io/ggdiagram/reference/ob_group.md),
  so it is moved, turned, and connected as one, and its parts are
  changed and connected by name (e.g., `connect(box["name"], other)`).
- [`ob_rectangle()`](https://wjschne.github.io/ggdiagram/reference/ob_rectangle.md)
  can have a different radius at each corner:
  `vertex_radius = c(northwest = 0.3, southeast = 0.3)`, or a side for
  both of its corners (`c(north = 0.3)`). Corners without a name are
  square.
- Objects in an `ob_shape_list` can be replaced by `id` or position
  (e.g., `l["b"]@fill <- "red"`).
- [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  gains `sloped`, so that some labels of a set of lines can slope with
  them while others are level:
  `connect(a, b, label = ob_label(c("yes", "no"), sloped = c(TRUE, FALSE)))`.
  When it is not set, the line’s `label_sloped` decides, as before.
  `label_sloped` can also have a value for each line.
- New
  [`label_room()`](https://wjschne.github.io/ggdiagram/reference/label_room.md)
  makes room for labels in ordinary ggplot2 plots, where a label near
  the edge is cut off. Added last (e.g.,
  `ggplot(mtcars, aes(wt, mpg)) + geom_point() + ob_label("The heaviest car", ob_point(5.424, 12)) + label_room()`),
  it widens the axes just enough for the labels’ boxes. Plots made with
  [`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md)
  do this without it.
- New
  [`category_at()`](https://wjschne.github.io/ggdiagram/reference/category_at.md)
  finds where a category is on a plot’s axis, so that objects can be
  placed there: `ob_point(category_at(p, "suv"), 28)`.
  [`ob_point()`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  given text says to use it.
- Lines take marks (TikZ’s `decorations.markings`): a new `mark` style
  property of segments, arcs, paths, Bezier curves, functions, and
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  draws marks made with the new
  [`mark_ticks()`](https://wjschne.github.io/ggdiagram/reference/mark_ticks.md),
  [`mark_slash()`](https://wjschne.github.io/ggdiagram/reference/mark_ticks.md),
  [`mark_cross()`](https://wjschne.github.io/ggdiagram/reference/mark_ticks.md),
  [`mark_chevron()`](https://wjschne.github.io/ggdiagram/reference/mark_ticks.md),
  and
  [`mark_dot()`](https://wjschne.github.io/ggdiagram/reference/mark_ticks.md),
  or named (`mark = "slash"`). For example,
  `ob_segment(p1, p2, mark = mark_ticks(2))` marks a side of a triangle.
  Marks are sized in mm and turned to the line as it is drawn, so they
  also look right on plots of data, and they stay with their line when
  it is moved, turned, mirrored, or bound with others. The `@hatch()`
  function of segments and arcs is superseded by `mark`, but it still
  works as before, without a warning.
- New
  [`ob_angle_mark()`](https://wjschne.github.io/ggdiagram/reference/ob_angle_mark.md)
  marks the angle between two lines (TikZ’s `angles` library) with an
  arc, or with a small square if it is a right angle. Give it three
  points, with the vertex in the middle, or two segments. `label = TRUE`
  writes the size of the angle just outside the arc, and one call can
  mark many angles (e.g., all those of a triangle). See “Marking angles”
  in the arcs and wedges article.
- Lines can be wavy, zigzag, or coiled, as a spring is (TikZ’s
  `decorations.pathmorphing`): the `distort` property of segments, arcs,
  paths, Bezier curves, functions, and
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  takes the new
  [`wave_snake()`](https://wjschne.github.io/ggdiagram/reference/wave_snake.md),
  [`wave_zigzag()`](https://wjschne.github.io/ggdiagram/reference/wave_snake.md),
  and
  [`wave_coil()`](https://wjschne.github.io/ggdiagram/reference/wave_snake.md),
  or their names (e.g., `distort = "coil"`). Their `length`, `width`,
  and `lead`, the straight part at each end, are in mm. The names of
  ggarrow’s distortions (e.g., `"sinewave"`) work as before.
- New
  [`show_variance()`](https://wjschne.github.io/ggdiagram/reference/show_variance.md)
  shows how much of each variable’s variance a path diagram’s model
  explains, as pie wedges in circles and stacked bars in other shapes:
  its R-squared, or (`by = "origin"`) the shares that began in each
  variable, in the colors of those variables. The parts follow nodes
  that are moved, resized, or restyled later, and the numbers are in the
  diagram’s `@shares`.
- New
  [`show_intervals()`](https://wjschne.github.io/ggdiagram/reference/show_intervals.md)
  draws the paths of a diagram made by
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  from a fitted lavaan model as wide as the 95% confidence intervals of
  their standardized estimates: a pale band as wide as the end farthest
  from zero, and a dark one as wide as the end nearest zero. An interval
  that includes zero has no dark band. The ends of the paths are spread
  along the outcome’s side. `limit` gives several figures one scale, and
  `@interval_note` has the text for the figure’s note.
- New
  [`show_effects()`](https://wjschne.github.io/ggdiagram/reference/show_effects.md)
  lists the effects that a lavaan model defines (e.g.,
  `indirect := a*b`) below its path diagram, with confidence intervals.
  Each is named by the variables it goes through (e.g., x → m → y), and
  total effects are recognized. The numbers are in the diagram’s
  `@effects`.
- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  also draws multilevel models fitted with
  [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html), in the style
  of Curran and Bauer (2007):
  `ob_path_diagram(lme4::lmer(Reaction ~ Days + (Days | Subject), lme4::sleepstudy))`.
  Intercepts and slopes that vary among groups are circles on their
  paths, with their random effects beside them, and level-2 predictors
  have paths to the intercepts and slopes they explain. The labels are
  estimates or, with `estimates = "symbols"`, Greek letters.
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md),
  [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md),
  and [`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md)
  work on these diagrams, and coefficients stay on their paths when
  variables move. Models with one grouping variable and one set of
  random effects are supported.
- [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  and
  [`ob_style()`](https://wjschne.github.io/ggdiagram/reference/ob_style.md)
  gain `center_letters`. With `center_letters = TRUE`, a label’s text is
  centered on the letters it has, subscripts included, rather than on
  the height of its font. It suits numbers and symbols in small shapes
  (e.g.,
  `ob_circle(label = ob_label("*u*~1~", center_letters = TRUE))`). The
  label’s box does not move.
- The label of a segment, arc, path, Bezier curve, function, or
  connector has the color of its line, unless the label has a `color` of
  its own. On a line with a gradient, it is the gradient’s color where
  the label is. Before, labels on arcs, labels made with
  [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  for paths and curves, and labels on lines with a gradient could be
  black. So was the label of a connector that takes its color from the
  shapes it joins.
- New
  [`ob_outline()`](https://wjschne.github.io/ggdiagram/reference/ob_outline.md)
  draws an outline that follows a set of objects, for a region behind
  them, such as a cluster in a graph or a factor and its indicators:
  `ob_outline(a, b, c, fill = "gray90")`. `type = "hull"` is like a
  rubber band around the objects, and `"contour"` follows the gaps
  between them. The outline is `fit_sep` from the edges of everything
  enclosed, and bends around the objects in `avoid`. After a diagram
  made by
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  or
  [`ob_graph()`](https://wjschne.github.io/ggdiagram/reference/ob_graph.md),
  names choose its parts, as in
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md):
  `ob_outline(dg, "visual", indicators_of("visual"))`. The result is an
  [`ob_polygon()`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md).
- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  labels of regressions that would cover another path, label, or node
  slide along their paths to where they cover the least, as the labels
  of
  [`ob_graph()`](https://wjschne.github.io/ggdiagram/reference/ob_graph.md)
  do. Before, the labels of two paths that crossed in the middle, as in
  cross-lagged models, were drawn on top of each other. Labels lined up
  with
  [`align_labels()`](https://wjschne.github.io/ggdiagram/reference/align_labels.md)
  or given a `position` with
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  stay where they are.
- [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)
  places polygons beside points, shapes, and other polygons, and points,
  shapes, and equations beside polygons. Before, only labels could be
  placed beside a polygon.
- Styles set with `@` on the paths, variances, and covariances of an
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  and on their labels, are kept when these are redrawn, as when a
  variable moves: `dg@paths@color <- "gray40"`, then `place(dg, ...)`.
  Before, the redrawn ones lost them. A setting given later with
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  replaces them.

### Bug fixes

- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  a path that curves around a variable no longer goes through one in a
  later layer. For example, with a covariate that predicts everything in
  a parallel mediation model, its path to the outcome goes around the
  outer mediator, and its variance. Labels of paths also stay clear of
  the arrows of covariances
  ([\#10](https://github.com/wjschne/ggdiagram/issues/10)).
- [`check_diagram()`](https://wjschne.github.io/ggdiagram/reference/check_diagram.md)
  reports text that nearly touches an arrow it does not label
  ([\#10](https://github.com/wjschne/ggdiagram/issues/10)).
- Several lines or arrows with an arrowhead of an absolute size (e.g.,
  `length_head = grid::unit(2, "mm")`) can also differ in settings such
  as `resect`. Before, adding them to a plot together was an error.
- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  the label of a curved path that is moved clear of other lines is drawn
  where it was moved. Before, it was still drawn in the middle.
- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  no longer takes a defined effect (e.g., `ind := a*b`) in model syntax
  with standardized coefficients for a variable named `ind`.
- The label of a line is no longer on a patch of color when it is under
  a curve that joins filled shapes, such as a covariance. The curve has
  the fill of the shapes, though it is not drawn, and the label’s box
  took it for what was behind it.
- In `ob_graph(route = "elbow")`, an arrow no longer runs along the edge
  of a node it joins when one node is under the edge of the other. It
  leaves by another side.
- Paths and other lines combined with
  [`bind()`](https://wjschne.github.io/ggdiagram/reference/bind.md) can
  be drawn when only some of them have a `resect_head` or `resect_fins`
  of their own. Before, this was an error.
- Arrows with corners (e.g., `connect(route = "vhv")`) are drawn well if
  their last leg is shorter than their arrowhead: the head is made small
  enough to stay on that leg. Before, the head was turned toward the leg
  before it, which thinned to nothing. Fins are fitted to the first leg
  in the same way. A rounded corner (`vertex_radius`) that leaves the
  head too little room is drawn tighter before the head is made smaller.
  `options(ggdiagram.shrink_arrowheads = FALSE)` turns this off, as for
  other short arrows.
- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  growth factors are in order of the power of time (intercept, slope,
  acceleration), and waves are in order. Before, their places depended
  on the sizes of the loadings, so the acceleration could be between the
  intercept and slope, and waves could be out of order.
- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  observed variables in the same row as latent variables (e.g., an
  observed mediator between them) have room for the path to a neighbor,
  and its label. Before, there was little.
- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  names of variables that are too wide for their nodes (e.g.,
  `parental_education`) are broken into lines as equal in width as they
  can be, at spaces, after underscores and other punctuation, and before
  capitals. An underscore where a line ends is left out. Before, they
  ran over their neighbors.
- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  variances that standardized model syntax leaves out have no label if
  the syntax gives any other variance (e.g., the variance of `x` in
  `y ~ .5*x` with `y ~~ .6*y`). Before, they were labeled 0.
- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  no longer stops with “missing value where TRUE/FALSE needed” for some
  models with a wide layer far to the side of the next, such as a growth
  model with predictors of its factors and time-varying covariates.
- [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  takes a function, a formula, or `NA` as the `label` of paths,
  variances, covariances, and variables, as it did for label keywords:
  `restyle(dg, "loadings", label = \(x) paste0(x, "*"))`. Before, a
  function was an error, and `NA` made the text missing instead of
  keeping it. The text of a label that was given as an
  [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  can be changed, too.
- Labels that markdown reads as a list, heading, quotation, rule, table,
  block of code, or link are drawn as typed: `"+"`, `"1. Consent"`,
  `"# trials"`, `"> 5"`, `"***"`, `"www.temple.edu"`. They stopped the
  plot with an error from gridtext.
- Labels can have code (`` "`lm(y ~ x)`" ``), in a monospaced font and
  as typed, and strikeout (`"~~old~~ new"`). Both stopped the plot with
  an error from gridtext. Text along a curve is drawn without its
  strikeout, with a warning.
- The space between two styled pieces of a label (`"**a** *b*"`) is as
  wide as any other. Before, it was twice as wide.
- A nonbreaking space beside italic or bold text (`"*n*&nbsp;= 62"`) is
  no longer lost. A line can still break at it.
- [`length()`](https://rdrr.io/r/base/length.html) of an
  [`ob_polygon()`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md),
  [`ob_path()`](https://wjschne.github.io/ggdiagram/reference/ob_path.md),
  [`ob_bezier()`](https://wjschne.github.io/ggdiagram/reference/ob_bezier.md),
  or
  [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  was 1 however many shapes it held, so `names(x) <- ids` failed for
  more than one shape, and
  [`unique()`](https://rdrr.io/r/base/unique.html) failed. These classes
  are now shapes like the others:
  [`length()`](https://rdrr.io/r/base/length.html) counts the shapes,
  `names<-` sets their ids, and
  [`unique()`](https://rdrr.io/r/base/unique.html) drops repeated shapes
  and keeps the text, points, and styles of the rest (the same text at
  two places is two labels, and shapes with different labels are
  different shapes).
- Choosing none of an object’s shapes (e.g., `x[x@width > 99]`) gives an
  object with no shapes, which adds nothing to a plot. Before,
  [`ob_rectangle()`](https://wjschne.github.io/ggdiagram/reference/ob_rectangle.md)
  gave one default rectangle, segments, arcs, braces, paths, and
  functions gave an error, and an empty object of most other classes
  could not be bound or drawn, or became one shape again.
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  from or to such an object gives a connector that holds none, and
  [`intersection()`](https://wjschne.github.io/ggdiagram/reference/intersection.md)
  with one gives an empty point.
  [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md) of
  or beside one gives an object with no shapes; for clouds and callouts,
  it never returned.
- [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)
  keeps every point and line it is given, with its id and style. Two
  points or lines beside one shape became one, and a line lost its style
  and took that of the circle.
- A rectangle with no border or fill (e.g., `color = NA`) that is
  combined with others by
  [`bind()`](https://wjschne.github.io/ggdiagram/reference/bind.md) and
  then selected with `[` has the color `NA` again, as other shapes do.
  Before, it was `"transparent"`.
- Assigning names to a shape (e.g., `names(x) <- c("a", "b")`) printed
  “hello”.
- Objects can be added to plots that set their own aesthetics in
  [`ggplot()`](https://ggplot2.tidyverse.org/reference/ggplot.html).
  Before, their layers looked for the plot’s columns in their own data,
  so that
  `ggplot(mtcars, aes(wt, mpg)) + geom_point() + ob_circle(ob_point(3, 20))`
  failed with “object ‘wt’ not found”, as most objects did when the plot
  also mapped `color`, `group`, or `size`. Objects are also no longer
  drawn in the keys of the plot’s legends.
- In plots whose axes differ in scale, as in most plots of data, sloped
  labels on segments and connectors follow their lines, and arrows from
  or to a label stop at the edge of its box. Before, both used the angle
  of the line in data units, so labels were tilted away from their lines
  and arrows could start inside the text. Diagrams made with
  [`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md),
  whose axes have the same scale, look the same.
- [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  with `arc_bend` bends arrows by the same amount in any plot. Before,
  in plots whose axes differ in scale, as in most plots of data, the arc
  was part of a circle in the units of the axes, which was drawn
  squashed (on `ggplot(mtcars, aes(wt, mpg))`, a nearly level arrow with
  `arc_bend = 0.5` bent about as much as 0.1 should). The axes make room
  for the arc, and its label moves with it. Arcs made with
  [`ob_arc()`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md)
  are drawn as before, unless the new `bend_on_page` is `TRUE`.
- The label of a rectangle or polygon with `color = NA` is drawn.
  Before, it had no color either. The labels of all shapes with
  `color = NA` are black, or white in the middle of a dark fill, unless
  the label has a color of its own.
- [`check_diagram()`](https://wjschne.github.io/ggdiagram/reference/check_diagram.md)
  finds problems with sloped labels on segments and straight connectors.
  Before, it took them to have no size.
- `resect` leaves the gap asked for between an arrow and the box of a
  label it starts or ends at. Before, the gap was measured along the
  arrow, or, for bent arrows, along the direction in which it left the
  label, so an arrow that ran along the box could start much closer to
  it (with `resect = 3`, 0 to 1.8 mm away). In diagrams made with
  [`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md),
  such arrows are now a little shorter.
- Labels can be drawn by
  [`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md)
  on an axis with a log, reversed, or other transformed scale. Before, a
  plot with a log axis could fail with “‘from’ must be a finite number”,
  because the room for labels was worked out from values that had not
  been transformed.
- [`bind()`](https://wjschne.github.io/ggdiagram/reference/bind.md)
  keeps labels with their objects when several unlabeled objects are
  bound with labeled ones. Before, unlabeled objects made together
  counted as one, so that a label could move to another object or be
  lost: in
  `bind(ob_segment(ob_point(0, 0:1), ob_point(4, 0:1)), ob_segment(ob_point(0, 2), ob_point(4, 2), label = "a"))`,
  the third segment had no label.
- Paths, curves, and arcs bound together with both sloped and level
  labels draw each label its own way. Before, all were level.
- Changing the `label_sloped` of a segment turns its label. Before,
  nothing changed.
- Labels with and without a fill can be made together (e.g.,
  `ob_label(c("a", "b"), fill = c(NA, "white"))`). Before, they failed
  with “Unknown colour name: fill”. As with other styles, `NA` among
  other values means the default, which is white.
- `bind(a, b)` binds both objects. Before, everything after the first
  was dropped without a message, and only a list worked
  (`bind(list(a, b))`, which still does). Named arguments still set
  properties (e.g., `bind(a, b, color = "red")`).
- The sloped label of a straight connector or segment that points left
  is no longer upside down. It is now above the line, as on one that
  points right.
- [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  and
  [`ob_segment()`](https://wjschne.github.io/ggdiagram/reference/ob_segment.md)
  with `arrow_head = list()` draw a line without an arrowhead, as arcs,
  Bezier curves, and paths did. Before, straight ones were drawn with
  ggarrow’s default arrowhead.
- The `@bounding_box` of a turned
  [`ob_ellipse()`](https://wjschne.github.io/ggdiagram/reference/ob_ellipse.md)
  now fits it. Before, its `angle` in degrees was read as radians, so
  `ob_ellipse(a = 2, b = 1, angle = 90)` had a box 2.53 wide instead of
  2.
- [`labels_of()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md)
  takes the keywords for connectors, as
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  does: `restyle(dg, labels_of("covariances"), color = "gray40")` is the
  same as `restyle(dg, "covariance labels", color = "gray40")`. Before,
  it took only the keywords for nodes, and others failed. A keyword for
  labels the diagram does not have (e.g., `"regression labels"` in a
  model without regressions) now changes nothing, as other keywords do,
  rather than failing.
- [`bind()`](https://wjschne.github.io/ggdiagram/reference/bind.md)
  joins segments, arcs, paths, and curves of which only some have a head
  at the start (`arrow_fins`) or the end (`arrow_head`). Before, it
  failed.
- Angles can be compared with numbers, which are read in the angle’s
  unit, as in arithmetic: `degree(90) == 90` and `radian(1) < 2` are
  `TRUE`. Before, `==`, `<`, `<=`, `>`, and `>=` failed, and `!=`
  compared the number with the angle in turns, so `degree(90) != 90` was
  `TRUE`. Numbers combined or compared with a plain
  [`ob_angle()`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md)
  are read as turns, as `ob_angle(0.25)` is; before, arithmetic with
  them failed.
- A `linetype` set on some of the circles or ellipses in an object
  (e.g., `x["a"]@linetype <- "dashed"`) no longer makes the plot fail.
  The others are drawn solid.
- [`intersection()`](https://wjschne.github.io/ggdiagram/reference/intersection.md)
  of a segment with a circle, an ellipse, or an arc failed (“argument is
  of length zero”) when the segment’s line missed the shape. It now
  returns no points.
- A rectangle whose `vertex_radius` is half its shorter side or more is
  now drawn with round ends (a stadium, the flowchart shape for a start
  or an end), as in
  `ob_rectangle(width = 2, height = 0.8, vertex_radius = 0.4)`. Before,
  it was not drawn at all. In every shape that takes a `vertex_radius`,
  a number or a [`grid::unit()`](https://rdrr.io/r/grid/unit.html) too
  large for the shape is now reduced to the largest that fits.
- Rounded corners (`vertex_radius`) are now smooth at any size. Before,
  their arcs were drawn with an error of up to 1/100 of the radius, so
  large corners looked like a few straight pieces.
- `label.padding` and `label.margin` keep their units. Before, they were
  read as points whatever their units, so
  `label.padding = ggplot2::margin(5, 5, 5, 5, "mm")` gave 5 points.
  Labels given these in other units now have the size asked for, which
  is larger for mm, cm, inches, and lines; for the old look, give the
  same numbers in points.
- A label set after a shape is made (e.g., `x@label <- "a"` or
  `x@label <- ob_label("a")`) goes where it would have gone if it had
  been given when the shape was made, with the same color, slope, and
  justification. Before, an
  [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  landed at (0, 0), and text was not drawn at all on polygons, stars,
  clouds, callouts, cylinders, braces, paths, Bezier curves, functions,
  and some other shapes. An
  [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  with a `center` of its own keeps it.
- The label of an arc, wedge, or circular segment can be a number, as in
  `ob_arc(end = 90, label = 1.5)`, which was an error.
- A shape with a center (e.g., a circle or rectangle) warns when its
  label is given another `center`, as in
  `ob_circle(label = ob_label("a", center = ob_point(1, 1)))`. The label
  goes at the center of the shape, as before, when nothing said so. The
  warning names the arguments that move text within a shape.
- [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  now uses its `...`: `colour`, `label.colour`, and `text.colour` work
  as other spellings, and an unknown name (e.g., a misspelled argument)
  gives a warning, as in other constructors. Before, they were ignored.
  A `label` set with `redefault(ob_label, label = )` is now used, too.
- `@normal_at()` of
  [`ob_reuleaux()`](https://wjschne.github.io/ggdiagram/reference/ob_reuleaux.md)
  now uses its `distance`. Before, the point was always 1 unit from the
  edge, so the curves of
  [`ob_covariance()`](https://wjschne.github.io/ggdiagram/reference/ob_covariance.md)
  and
  [`ob_variance()`](https://wjschne.github.io/ggdiagram/reference/ob_variance.md)
  on these shapes ignored `looseness` and the distance between the
  shapes. Their heights change.
- [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  with several points and no `label` shows each point’s own coordinates.
  Before, every label showed those of the first point. Whole numbers now
  have a true minus sign, as decimals did, and a space in thousands.
- [`equation()`](https://wjschne.github.io/ggdiagram/reference/equation.md)
  of a circle writes a negative center as `(x + 2)`, not `(x − −2)`, and
  the parametric form leaves out a radius that rounds to 1. In all
  equations, coefficients that are only floating-point noise (below
  1e-10) count as 0, and missing values show as `NA`, not `NANA`.
- [`round_probability()`](https://wjschne.github.io/ggdiagram/reference/round_probability.md)
  with `digits` works when some values are missing or beyond 1 (e.g., a
  loading of 1.05); before, it failed. It always shows the significant
  digits asked for: with `digits = 2`, 0.01 is `.010` (was `.01`),
  0.0996 is `.10` (was `.100`), and 0.9999 is `.9999` (was `.99990`),
  and with `digits = 1`, 0.1 is `.1` (was `.`). Values that round to 0
  with no decimals (e.g., `accuracy = 1`) are `0`, not empty text, also
  for angles in turns. Missing values get no `phantom_text`, and
  `digits` that are not whole numbers of at least 1 give an error.
- [`signs_centered()`](https://wjschne.github.io/ggdiagram/reference/signs_centered.md)
  gives `NA` for missing values (was `NANA`) and adds no space to
  negative numbers that round to 0, which have no minus sign.
- Unstandardized estimates in
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  have a true minus sign (`−0.50`), as standardized ones did. Before, it
  was a hyphen, so a function in `path_labels` that looks for `"-"`
  should look for `"\u2212"`.
- [`replace_greek_text()`](https://wjschne.github.io/ggdiagram/reference/replace_greek_text.md)
  leaves names of Greek letters inside words with accented letters alone
  (e.g., `"piña"`).
- [`subscript()`](https://wjschne.github.io/ggdiagram/reference/subscript.md),
  [`superscript()`](https://wjschne.github.io/ggdiagram/reference/subscript.md),
  and number labels write out large numbers (`100000`, not `1e+05`).
  [`subscript()`](https://wjschne.github.io/ggdiagram/reference/subscript.md),
  [`superscript()`](https://wjschne.github.io/ggdiagram/reference/subscript.md),
  [`latex_color()`](https://wjschne.github.io/ggdiagram/reference/latex_color.md),
  and
  [`label_object()`](https://wjschne.github.io/ggdiagram/reference/label_object.md)
  return `character(0)` for empty input. Before, they returned one piece
  of empty markup, or `"(,)"`.
- Angles in radians that round to half a turn print as `π`, not `1π`,
  and infinite angles as `NA`, not `NA°`.
- Labels on curved connectors
  ([`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  with `arc_bend`, `from_offset`, or `to_offset`) are at their
  `position` between the edges of the shapes, as on straight ones.
  Before, it was measured between the centers, so labels were off by up
  to the size of the shapes, mostly near the ends, and slightly in the
  middle for shapes of different sizes. For the old place, set the
  label’s `center` or change its `position`.
- [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  with `from_offset` or `to_offset` between shapes now uses
  `label_sloped = FALSE`. Before, the label was always sloped.
- [`midpoint()`](https://wjschne.github.io/ggdiagram/reference/midpoint.md)
  of a path uses the style properties it is given (e.g.,
  `midpoint(p, color = "blue")`), which it ignored, and finds the start
  of a path whose first points are the same, which was `NA`.
- A shade, shadow, or pattern can be set after a shape is made:
  `x@shadow <- shadow_drop()`. Before, it was lost without a message.
  The short forms that constructors take also work (e.g.,
  `x@shadow <- TRUE`).
- Labels no longer show the asterisks and tildes of some markdown:
  italic letters written as entities before a subscript or superscript
  (e.g., `*&beta;*~0~`), and subscripts and superscripts that begin with
  punctuation (e.g., `x~*i*~` or `x^-1^`). `<sub>` and `<sup>` are not
  needed for them.
- Lines with and without a `distort` can be in one object (e.g.,
  `distort = c("sinewave", NA)`, or bound with
  [`bind()`](https://wjschne.github.io/ggdiagram/reference/bind.md)).
  Before, the plot failed with “Cannot find function `distort_NA()`”.
- [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  draws one connector to a polygon that is not convex, to the edge it
  comes to first. Before, it drew one for each time it would cross the
  polygon’s edge, and failed if the polygon’s center was outside of it.
  `@point_at()` of such a polygon also failed or found an inner edge; it
  now finds the last edge in that direction.
- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  the variance, error node, or residual arrow of a variable with paths
  on every side (e.g., a latent variable between its causes and its
  outcome) is at a free side or corner. Before, it was drawn on top of
  the path to the outcome.
- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  with `residuals = "error"`, a path that curves over a variable (e.g.,
  the direct effect in a mediation model of latent variables) rises
  above that variable’s error node and its label. Before, the path’s
  label could cover the residual variance.
- [`intersection()`](https://wjschne.github.io/ggdiagram/reference/intersection.md)
  with a path or polygon that has the same vertex twice in a row (e.g.,
  a path that ends where it starts, made into a polygon) finds only real
  crossings. Before, it could also return the repeated vertex or the
  point (0, 0).
- [`ob_variance()`](https://wjschne.github.io/ggdiagram/reference/ob_variance.md)
  draws the variance of a shape without an outline (e.g.,
  `ob_circle(color = NA, fill = "blue")`), in the color of its fill, as
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  and
  [`ob_covariance()`](https://wjschne.github.io/ggdiagram/reference/ob_covariance.md)
  do, or in black if it has no fill. Before, the variance and its label
  were not drawn.
- [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  and
  [`ob_covariance()`](https://wjschne.github.io/ggdiagram/reference/ob_covariance.md)
  use a gradient given in a style (e.g.,
  `connect(a, b, style = ob_style(gradient = c("pink", "gold")))`).
  Before, if the two objects differed in color, a gradient between their
  colors replaced it.
- [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  draws one connector between regular polygons
  ([`ob_ngon()`](https://wjschne.github.io/ggdiagram/reference/ob_ngon.md))
  that it meets at a corner. Before, rounding could make it draw two on
  top of each other.

### Documentation and internal changes

- A chain of functions that change an
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  is faster ([\#12](https://github.com/wjschne/ggdiagram/issues/12)).
  [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md),
  [`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md),
  and
  [`arrange_indicators()`](https://wjschne.github.io/ggdiagram/reference/arrange_indicators.md)
  no longer redraw the connectors at each step, but once, when the
  diagram is drawn or its connectors are read. For example, building and
  arranging a model with 4 latent variables and 12 indicators takes
  about 40% less time. Diagrams with intercepts, moderators, or random
  effects are redrawn at each step, as before.
- Taking one shape out of an object (e.g., `x[2]`), and
  [`unbind()`](https://wjschne.github.io/ggdiagram/reference/unbind.md)
  and
  [`map_ob()`](https://wjschne.github.io/ggdiagram/reference/map_ob.md),
  which do so for each shape, are about 7 to 10 times faster for
  segments, arcs, circles, ellipses, rectangles, labels, and points.
  Adding points is faster, too. Much of the package depends on these:
  with these and other savings, making a path diagram with 4 latent
  variables and 12 indicators takes about 60% less time, and drawing it
  about 30% less
  ([\#12](https://github.com/wjschne/ggdiagram/issues/12)). The results
  are the same.
- Labeled curved connectors, and
  [`midpoint()`](https://wjschne.github.io/ggdiagram/reference/midpoint.md)
  of paths, are several times faster. For example,
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  with `from_offset`, `to_offset`, and a `label` took about 1.5 seconds
  and now takes less than 0.2.
- New article: [Annotating Data
  Plots](https://wjschne.github.io/ggdiagram/articles/data-plots.html),
  on adding labels, arrows, regions, brackets, and curves to ordinary
  ggplot2 plots.
- New article, [A Guide for AI
  Assistants](https://wjschne.github.io/ggdiagram/articles/ai-guide.html):
  a short page to give an AI assistant that writes ggdiagram code, with
  how the package works, mistakes that are easy to make, and complete
  examples.
- The `@point_at()` function of
  [`ob_reuleaux()`](https://wjschne.github.io/ggdiagram/reference/ob_reuleaux.md)
  works out edge points directly instead of intersecting a segment and a
  circle for each, so
  [`stretch()`](https://wjschne.github.io/ggdiagram/reference/stretch.md)
  and
  [`slant()`](https://wjschne.github.io/ggdiagram/reference/stretch.md)
  of a Reuleaux polygon, which use 360 of them, take a fraction of a
  second instead of about 25 s. The points are the same. A missing angle
  now gives a missing point, as for
  [`ob_ngon()`](https://wjschne.github.io/ggdiagram/reference/ob_ngon.md),
  rather than an error.
- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  with `residuals = "error"`, covariances of residuals join the error
  nodes. Before, they joined the variables. For the earlier drawing, use
  `residuals = residual_style("error", covariances = "variables")`.
- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  the variance or error node of a variable alone in its layer goes to
  its other side when a path between other variables passes on the usual
  one. Before, the path was drawn over it.
- [`restyle_each()`](https://wjschne.github.io/ggdiagram/reference/restyle_each.md),
  and
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  with a `style`, work on the paths of a diagram in which some are
  curved. Before, they stopped with “Property not found.”
- The first drawing in a session is faster: the first arc made by
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  takes about 0.3 s instead of 3 s, and the first plot of two circles
  about 0.4 s instead of 0.9 s. S7 methods no longer store full copies
  of the classes in their signatures, which R had to load, and the
  installed package is smaller.
- [`intersection()`](https://wjschne.github.io/ggdiagram/reference/intersection.md)
  of a line or segment with a polygon, path, or star, and
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  to a polygon, are many times faster for shapes with many vertices.

### Dependency changes

- patchwork is suggested, for tests of combined diagrams.
- ggdiagram now imports markdown, which it calls once for each label’s
  text instead of every time the label is measured or drawn. gridtext
  already required it, so nothing new is installed.
- ggdiagram now imports polyclip, which draws the rounded corners.
  ggforce already required it, so nothing new is installed.
- lme4 is now suggested. It is needed only to draw multilevel models.
- ragg is now suggested.
  [`check_diagram()`](https://wjschne.github.io/ggdiagram/reference/check_diagram.md)
  measures text with it when it is installed.

## ggdiagram 0.4.0 *2026-12-21*

CRAN release: 2026-12-21

### Breaking changes

- [`mean_color()`](https://wjschne.github.io/ggdiagram/reference/mean_color.md),
  [`mean()`](https://rdrr.io/r/base/mean.html) on a `class_color`, and
  its `@mean` property now give the same color: the average in the OKLab
  color space, in which gradients and shades are blended, so the mean of
  two colors is the middle of a gradient between them. Before, the three
  disagreed:
  [`mean_color()`](https://wjschne.github.io/ggdiagram/reference/mean_color.md)
  gave the middle of a 3-step ramp in Lab (for 3 or more colors, just
  the middle color), `@mean` averaged red, green, and blue, and
  [`mean()`](https://rdrr.io/r/base/mean.html) averaged hue, saturation,
  and brightness one at a time on white, so
  `mean(class_color(c("red", "blue")))` was red.
  [`mean_color()`](https://wjschne.github.io/ggdiagram/reference/mean_color.md)
  also takes a `class_color`.
- `class_color`’s `@lighten(amount)` now takes the share of white, as
  `@darken(amount)` takes the share of black, so a larger `amount` makes
  a color lighter: 0 is the color itself and 1 is white. Before,
  `amount` was the share of the color kept, and 0 was white. To keep a
  color made with `x@lighten(a)`, write `x@lighten(1 - a)`. The default,
  0.2, now gives a slightly lighter color, as `@darken()`’s default
  gives a slightly darker one; before, it gave a color close to white.
- Arithmetic between two angles keeps the unit of the first, as
  [`c()`](https://rdrr.io/r/base/c.html) does: `degree(30) + radian(pi)`
  is `210°`. Before, the result took the unit of the second (`1.17π`);
  the size was the same, only the printing and the class differ. The
  quotient of two angles is now the ratio of their sizes, a plain number
  (`degree(30) / degree(10)` is `3`); before, it was an angle of that
  many turns, which printed as `0°`. Multiplying two angles or raising
  one to the power of another is now an error, because the result is not
  an angle; before, it gave an angle in turns. Multiply an angle by a
  number instead (`degree(30) * 2`), or use `c(x)` for the size of `x`
  in turns.
- The default arrowhead meets curved lines without a bend. It is the
  same deltoid at the same size, but its notch, where the line enters
  it, is now where ggarrow cuts the line and points the head along it;
  before, the back of the head reached past that point and lay straight
  over a line that was still curving (most visible on small variances).
  On straight lines it looks as before. Because the line is cut farther
  back, arrows on very short paths (e.g., tight variance loops) are left
  out sooner; use a smaller `arrowhead_length` (or
  [`set_default_arrowhead_length()`](https://wjschne.github.io/ggdiagram/reference/arrowhead_length.md))
  for them, or restore the old head with
  `set_default_arrowhead(arrowheadr::arrow_head_deltoid(d = 2.3, n = 100))`.
- [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md) of
  a label (beside a point, a label, or now a shape) sets its `hjust` and
  `vjust` so that the text lies on the far side of the object: centered
  above or below, beside on the left or right, and with a corner toward
  the object on the diagonals (in the frame of the text, if it has an
  `angle`). Before, it moved the label’s center and left the text
  centered on it, so the text overlapped what it was placed beside
  unless `sep` was large. Labels placed this way keep their position but
  are drawn on the far side of it; set `hjust` and `vjust` afterwards
  for the old look.
- In
  [`ob_array()`](https://wjschne.github.io/ggdiagram/reference/ob_array.md),
  `anchor` now comes after `...`, so it must be named in full
  (`anchor = "west"`). Before, it came before `...`, and R matched a
  shape’s argument whose name starts it (the `a` of an ellipse) to
  `anchor`, so `ob_array(ob_ellipse(), k = 3, a = 1:3)` failed. `k`,
  `sep`, and `where` can still be given by position.
- In
  [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md),
  `plot_point`, `position`, and `spacing` now come right after `angle`,
  before the style arguments, as in the other constructors. A call that
  gave `alpha` or a later style argument by position (none in the
  package or its articles) must name it.
- The choices `type` and `output` in
  [`equation()`](https://wjschne.github.io/ggdiagram/reference/equation.md),
  `output` in
  [`subscript()`](https://wjschne.github.io/ggdiagram/reference/subscript.md)
  and
  [`superscript()`](https://wjschne.github.io/ggdiagram/reference/subscript.md),
  and `axis` in
  [`polar2just()`](https://wjschne.github.io/ggdiagram/reference/polar2just.md)
  are now matched with
  [`rlang::arg_match()`](https://rlang.r-lib.org/reference/arg_match.html),
  so they must be spelled in full: `equation(x, type = "gen")` worked
  before and now errors, suggesting `"general"`. The error names the
  function you called; before, it named
  [`match.arg()`](https://rdrr.io/r/base/match.arg.html).
- [`rescale()`](https://wjschne.github.io/ggdiagram/reference/rescale.md)
  with an `origin` other than (0, 0) now keeps that origin fixed, as
  scaling from a point should:
  `rescale(ob_point(3, 4), 2, origin = ob_point(1, 2))` gives (5, 6). It
  gave (4, 4), the offset from `origin` scaled but not moved back, so
  shapes rescaled from a point ended up shifted by minus that point.
  This applies to points and every shape
  [`rescale()`](https://wjschne.github.io/ggdiagram/reference/rescale.md)
  takes. Code that rescaled from a non-zero origin and then added the
  origin back should drop that step.
- Arguments now win over `style` in every object.
  [`ob_segment()`](https://wjschne.github.io/ggdiagram/reference/ob_segment.md)
  let a style override its arguments (e.g.,
  `ob_segment(color = "red", style = ob_style(color = "blue"))` was
  blue), while other objects let arguments win. And in all of them,
  defaults (e.g., `n = 360` in
  [`ob_arc()`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md),
  `arrowhead_length = 7` in
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md),
  or values set with
  [`redefault()`](https://wjschne.github.io/ggdiagram/reference/redefault.md),
  such as the `color = NA` of
  [`ob_wedge()`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md))
  counted as arguments, so a style could not change them. Now a value is
  chosen from, in order: `...`, the arguments you supply, `style`, the
  defaults, and the styles of the points an object is made from. So
  `connect(arc_bend = 0.5, style = ob_style(arrowhead_length = 12))`,
  `ob_arc(style = ob_style(n = 50))`, and
  `ob_wedge(style = ob_style(color = "red"))` now use the style. To keep
  a value whatever the style, supply it as an argument.
- [`ob_variance()`](https://wjschne.github.io/ggdiagram/reference/ob_variance.md)
  and
  [`ob_covariance()`](https://wjschne.github.io/ggdiagram/reference/ob_covariance.md)
  gain a `style` argument (a style passed in `...` was used before, but
  their defaults overrode it).
- Arrowheads on
  [`ob_path()`](https://wjschne.github.io/ggdiagram/reference/ob_path.md),
  [`ob_bezier()`](https://wjschne.github.io/ggdiagram/reference/ob_bezier.md),
  and
  [`ob_arc()`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md)
  now default to `arrowhead_length = 7`, the default of
  [`ob_segment()`](https://wjschne.github.io/ggdiagram/reference/ob_segment.md)
  and
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md).
  They used ggarrow’s default of 4, so the same arrow drawn with
  [`ob_arc()`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md)
  and with `connect(arc_bend = ...)` had different heads. Plots with
  these arrows have larger heads; set `arrowhead_length = 4` (or put it
  in a style) for the old size.
- [`ob_covariance()`](https://wjschne.github.io/ggdiagram/reference/ob_covariance.md)
  takes `arrowhead_length = 7` instead of `length_head = 7` and
  `length_fins = 7`, like
  [`ob_variance()`](https://wjschne.github.io/ggdiagram/reference/ob_variance.md)
  and
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md).
  The arrows look the same. `length_head` and `length_fins` still work
  when named, and override `arrowhead_length` for each end.
- `height` in the `@hatch()` function of
  [`ob_segment()`](https://wjschne.github.io/ggdiagram/reference/ob_segment.md)
  was half the length of each mark (marks ran `height` above and below
  the segment), while for
  [`ob_arc()`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md)
  it was the whole length. It is now the whole length for both, and the
  segment default changes from 0.05 to 0.1, so default marks look the
  same. Segment hatch marks given a `height` are half as long as before;
  double `height` for the old size.
- The
  [`midpoint()`](https://wjschne.github.io/ggdiagram/reference/midpoint.md)
  of
  [`ob_bezier()`](https://wjschne.github.io/ggdiagram/reference/ob_bezier.md)
  read `position` as the curve’s parameter `t`, so `midpoint(bz, 0.25)`
  was not a quarter of the way along the curve where the curve bends
  unevenly (e.g., (0.5, 0.75) instead of (0.389, 0.627) on the arch
  through (0, 0), (1, 2), (2, 0)). It now measures along the curve’s
  length, as
  [`midpoint()`](https://wjschne.github.io/ggdiagram/reference/midpoint.md)
  of paths, segments, and arcs and label `position` already did. Points
  placed with
  [`midpoint()`](https://wjschne.github.io/ggdiagram/reference/midpoint.md)
  or `@set_label_x(position = )` and `@set_label_y(position = )` on
  Bézier curves move, except at positions 0 and 1 (and 0.5 on symmetric
  curves).
- [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  read a number given as `polar_just` as radians, so `polar_just = 90`
  pointed the label at about 116 degrees, not straight up. It now reads
  degrees, as `ob_style(polar_just = )` and other angle arguments
  already did. Labels given `polar_just` as a number move; give
  `radian(x)` for the old placement.
- Sloped labels on
  [`ob_arc()`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md)
  and
  [`ob_bezier()`](https://wjschne.github.io/ggdiagram/reference/ob_bezier.md)
  (text set along the curve) ignored `position` and always sat at the
  middle. They now sit at `position` along the curve, as labels on paths
  already did, so plots that give such a label a `position` other than
  0.5 change.
- A label on
  [`ob_bezier()`](https://wjschne.github.io/ggdiagram/reference/ob_bezier.md)
  (including Bézier connectors made by
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md))
  now stores its real center when the curve is made, as labels on
  segments and arcs do. Before, `@label@center` was a placeholder (0,
  0), the center was worked out only when the curve was drawn, and a
  `center` given to the label was ignored unless `position` was `NA`. A
  label with no `center` is drawn where it was; one with a `center` is
  now drawn there. Changing `@label@position` after the curve is made no
  longer moves the label; give `position` to
  [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md),
  or use `@set_label_x()` or `@set_label_y()`, which now start from the
  label’s own center when given no values.
- The `point_at_x()` and `point_at_y()` functions of
  [`ob_bezier()`](https://wjschne.github.io/ggdiagram/reference/ob_bezier.md)
  now always return one `ob_point` with every crossing (curve by curve,
  then for each value, in order along each curve), as
  [`intersection()`](https://wjschne.github.io/ggdiagram/reference/intersection.md)
  does. Before, they returned `NULL` when nothing crossed, an `ob_point`
  when every curve crossed once, and otherwise a list of `ob_point`s
  with no entry for curves that did not cross, so the entries could not
  be matched to curves. Test for no crossing with `p@length == 0`
  instead of `is.null(p)`, and use `bz[i]@point_at_x(x)` for the
  crossings of one curve. The crossings are now solved exactly; before,
  they were points of the drawn curve, up to about 0.004 units off.
  Several values (e.g., `point_at_x(c(0.5, 1))`) returned `NULL` before;
  each is now used.
- [`ob_covariance()`](https://wjschne.github.io/ggdiagram/reference/ob_covariance.md)
  now takes its color the way
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  does: unless `color` is given (directly or in `style`), it runs as a
  gradient from the color of `x` to that of `y`, or takes their shared
  color. Before, it was black unless a color was given. For black, give
  `color = "black"`.

### New features

- [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  joins labels (`ob_label`) to each other and to shapes and points
  ([\#4](https://github.com/wjschne/ggdiagram/issues/4)). Before, it had
  no method for labels, so a flowchart of labels needed a rectangle
  sized by hand around each one. A connector runs to the label’s point
  and is cut back to the edge of the label’s box when the plot is drawn,
  since the box has no size until then; straight connectors, elbows
  (`route`), arcs (`arc_bend`), and curves (`from_offset`, `to_offset`)
  all are, for labels that are turned or placed beside their point (as
  [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)
  places them). Segments, paths, arcs, and Bezier curves gain
  `from_label` and `to_label`, which hold the labels and can also be set
  by hand. A label gives a connector the color of its box’s border
  (`label.color`), or black, not the color of its text.

- [`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md)
  widens the plot’s limits so that labels’ text fits inside the figure.
  Before, the limits came only from the labels’ points, so text near an
  edge was cut off unless the limits were widened by hand (e.g., with
  [`ggplot2::expand_limits()`](https://ggplot2.tidyverse.org/reference/expand_limits.html)).
  The boxes are measured on the device the plot is drawn on, so the room
  fits the figure’s size and fonts. Diagrams with labels near an edge
  (e.g., the variances above factors in
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md))
  are drawn a little smaller. Limits set with
  `coord_equal(xlim = , ylim = )` are kept.

- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  sets how far error nodes are from their variables with `error_sep`
  (between edges, 0.75 as before) or `error_spacing` (between centers).
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  sets one error node’s side and distance (e.g.,
  `restyle(dg, "e_x1", where = "left", sep = 1)`; `where = NA` returns
  it to the outer side), and the residual variance beside it moves with
  it. Both are kept when variables are moved.

- [`ob_latex()`](https://wjschne.github.io/ggdiagram/reference/ob_latex.md)
  can annotate the terms of an equation, as the LaTeX package
  annotate-equations does. A term written as
  `\eqmark[color]{name}{term}` is colored (with an optional R color or
  xcolor name), and `@marks` gives a rectangle around each marked term,
  named by its `id`, in diagram coordinates, so labels can be placed
  beside it and connected to it (e.g.,
  `connect(p, eq@marks["err"]@north)`). The rectangles follow the
  equation when it is moved, resized, or turned. Marked terms keep their
  math style (e.g., in a displayed fraction), and marks also work in
  text (`math_mode = FALSE`). `@mark_boxes` holds the terms’ boxes as
  LaTeX placed them. Marks use the LaTeX package zref, added only to
  equations that use `\eqmark`. See “Annotating terms” in the equations
  article.

- [`c()`](https://rdrr.io/r/base/c.html) combines two or more angles
  into one angle of the class of the first (e.g.,
  `c(degree(25), degree(120))`), converting other units and taking
  numbers in the first angle’s unit. Before, it dropped the class and
  gave turns.

- A style with an `id` for each of several styles is a set of named
  styles: `[` chooses some of them by id or position (e.g.,
  `ob_circle(style = roles["input"])`), and new
  [`unbind()`](https://wjschne.github.io/ggdiagram/reference/unbind.md)
  splits it into one style for each id. A property with one value for
  each id is split among them, and any other (e.g., one `linewidth`)
  goes to each. Before, `[` took rows of the style’s table, so a
  position past the end gave an empty style, and
  [`unbind()`](https://wjschne.github.io/ggdiagram/reference/unbind.md)
  failed. A style without ids is subset by rows, as before.

- New
  [`restyle_each()`](https://wjschne.github.io/ggdiagram/reference/restyle_each.md)
  restyles a path diagram once for each item of `.over`, with `.x` for
  the item and `.y` for its id or name in `id` and the settings (e.g.,
  each factor’s loadings in its color:
  `restyle_each(dg, c(visual = "red", speed = "blue"), loadings_of(.y), color = .x)`).
  `.over` can be parts of the diagram (e.g., `"latent"`, so that
  `restyle_each(dg, "latent", loadings_of(.x), color = .x@color)` gives
  each factor’s loadings the color of its node), an
  [`ob_style()`](https://wjschne.github.io/ggdiagram/reference/ob_style.md)
  with ids, whose properties are set on the parts that take them, a
  [`class_color()`](https://wjschne.github.io/ggdiagram/reference/class_color.md)
  with ids, or a named vector. When the items are connectors, `.from`
  and `.to` are the nodes each joins (e.g.,
  `restyle_each(dg, "covariances", gradient = c(.from@color, .to@color))`).
  Relationship selectors take a node as well as a name (e.g.,
  `loadings_of(.x)`).

- Relationship selectors choose parts of a path diagram by their place
  in the model, in the `id` of
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md),
  [`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md),
  [`align_labels()`](https://wjschne.github.io/ggdiagram/reference/align_labels.md),
  [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md),
  [`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md),
  and
  [`arrange_indicators()`](https://wjschne.github.io/ggdiagram/reference/arrange_indicators.md):
  [`indicators_of()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md),
  [`factors_of()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md),
  [`predictors_of()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md),
  and
  [`outcomes_of()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md)
  choose variables,
  [`loadings_of()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md),
  [`paths_to()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md),
  [`paths_from()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md),
  [`covariances_of()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md),
  and
  [`variances_of()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md)
  choose connectors,
  [`errors_of()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md)
  chooses error nodes, and
  [`labels_of()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md)
  chooses the labels of the parts other selectors give (in
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  and
  [`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md)).
  `primary = TRUE` or `FALSE` separates primary loadings from
  cross-loadings (e.g.,
  `restyle(dg, loadings_of(primary = FALSE), linetype = "dashed")`), and
  `residual = TRUE` or `FALSE` residual variances from the variances of
  variables without predictors. Instead of names, they take the keywords
  `"latent"`, `"observed"`, `"error nodes"`, and `"nodes"` (e.g.,
  `errors_of("observed")`, or `labels_of("latent")`). They can be
  combined with names, ids, and keywords in
  [`c()`](https://rdrr.io/r/base/c.html), and they chain: a selector
  that gives variables or error nodes can be given to another (e.g.,
  `restyle(dg, indicators_of("Gc") |> labels_of(), fontface = "italic")`).
  An error node stands for its variable’s residual:
  `variances_of(errors_of("x1"))` chooses the residual variance drawn
  beside it,
  [`paths_from()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md)
  its path, and
  [`covariances_of()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md)
  the covariances of `x1`.
  [`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md)
  removes such residual variances (also chosen with `"e_x1 label"` or
  `"error labels"`) and keeps the error nodes, and removes an error node
  chosen with
  [`errors_of()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md)
  together with its path.

- [`class_color()`](https://wjschne.github.io/ggdiagram/reference/class_color.md)
  takes its `id` from the names of `color` when `id` is not given, so
  `class_color(c(Gv = "red", Gs = "blue"))["Gs"]` is blue. Before, names
  were dropped. Colors made with `@transparentize()`, `@lighten()`, and
  `@darken()` keep their ids (they were dropped), and `[` subsets the
  ids with the colors (it kept all of them). The colors themselves are
  unnamed, as before.

- In
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md),
  [`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md),
  [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md),
  [`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md),
  and
  [`arrange_indicators()`](https://wjschne.github.io/ggdiagram/reference/arrange_indicators.md),
  `id` can be a call that gives names or ids, such as `names(cols)`,
  `paste0("x", 1:3)`, or `all_of(v)`. These were taken as a tidyselect
  selection of ids, so variable names in them failed. Selection helpers
  such as
  [`starts_with()`](https://tidyselect.r-lib.org/reference/starts_with.html)
  work as before.

- Arrows too short for their arrowheads are drawn with smaller
  arrowheads (and fins), instead of being left out without a word by
  ggarrow, which made a missing variance or error path easy to miss.
  Only those arrows change: the heads shrink until the shaft is at least
  as long as the part they cut back. Arrows that still cannot be drawn
  (e.g., because `resect` leaves no room) give a warning (e.g., “2
  arrows are too short for their arrowheads and are not drawn”), shown
  at most once every 8 hours. Whether an arrow fits depends on the size
  of the figure, because arrowheads are sized in mm, so this happens
  when the figure is drawn. To leave short arrows out instead, set
  `options(ggdiagram.shrink_arrowheads = FALSE)`; they then give the
  warning.

- [`set_default_arrowhead_length()`](https://wjschne.github.io/ggdiagram/reference/arrowhead_length.md)
  changes the default size of arrowheads for the session (e.g.,
  `set_default_arrowhead_length(5)`), as
  [`set_default_arrowhead()`](https://wjschne.github.io/ggdiagram/reference/arrowhead.md)
  changes their shape, and
  [`arrowhead_length()`](https://wjschne.github.io/ggdiagram/reference/arrowhead_length.md)
  returns it. Before, the size was fixed at 7 unless given to each
  object. Smaller arrowheads fit tight curves, such as the loops of
  small variances, better.

- [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)
  for path diagrams takes a function (or formula) of the diagram as
  `from` (e.g., `from = ~ midpoint(.x@latent["F1"], .x@latent["F2"])`),
  so that a chain of steps can refer to where earlier steps put things
  without naming the diagram in between.

- [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)
  for path diagrams has `with`, variables carried along as far as the
  moved variable goes, so that a group keeps its shape (e.g.,
  `with = "indicators"` moves a latent variable with its indicators).
  [`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md)
  moves variables of a diagram by a distance
  (`nudge(dg, 2, 0, id = "eta_1", with = "indicators")`), or the whole
  diagram.

- [`arrange_indicators()`](https://wjschne.github.io/ggdiagram/reference/arrange_indicators.md)
  puts the indicators of latent variables in a row or column on one side
  of each (e.g.,
  `arrange_indicators(dg, c("xi", "eta"), where = c("below", "above"))`),
  spaced by their sizes, with one redraw. Without `id`, it arranges the
  indicators of every latent variable.

- [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)
  and
  [`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md)
  for path diagrams, and
  [`arrange_indicators()`](https://wjschne.github.io/ggdiagram/reference/arrange_indicators.md),
  choose variables with the keywords `"latent"` and `"observed"` or a
  tidyselect selection of their names (e.g.,
  `place(dg, starts_with("x"), ...)`,
  `arrange_indicators(dg, c(eta, xi))`), as
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  does. Before,
  [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)
  took only names.

- [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  chooses the label of one part with its id followed by `" label"`
  (e.g., `restyle(dg, "eta_3 ~ xi_3 label", position = 0.65)`), for
  paths, variances, covariances, intercepts, variables, and the residual
  variances beside error nodes (`"e_x1 label"`).

- [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  sets the text of labels chosen with label keywords with `label`, as
  text or a function of their text (e.g.,
  `restyle(dg, "regression labels", label = replace_greek_text)`). The
  text is kept when the diagram is redrawn.

- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  has `path_labels`, a function (or formula) given the text of the
  labels of paths, variances, covariances, intercepts, and error nodes,
  which returns their text (e.g., `path_labels = replace_greek_text`).
  The layout makes room for the new text, and it is kept when the
  diagram is redrawn.

- [`replace_subscript_text()`](https://wjschne.github.io/ggdiagram/reference/replace_subscript_text.md)
  turns subscripts written after a separator into subscripts (e.g.,
  `"x_12"` becomes `"x<sub>12</sub>"`), where the subscript is digits or
  one or two letters, so names such as `"reading_speed"` are left alone.
  With
  [`replace_greek_text()`](https://wjschne.github.io/ggdiagram/reference/replace_greek_text.md),
  it can make the `labels` of
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md).

- [`replace_greek_text()`](https://wjschne.github.io/ggdiagram/reference/replace_greek_text.md)
  replaces names of Greek letters in text with the letters (e.g.,
  `"eta_1"` becomes `"η_1"`), only where a name is not part of a longer
  word. It can be the `labels` of
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  (e.g., `ob_path_diagram(m, labels = replace_greek_text)`).

- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  takes a function (or a formula) in `labels`, given the names of all
  variables and returning their labels (e.g.,
  `labels = \(x) gsub("([a-z])([A-Z])", "\\1<br>\\2", x)`).

- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  has `node_sep` and `layer_sep`, the distances between the edges of
  neighboring nodes in a layer and between layers, as in
  [`ob_array()`](https://wjschne.github.io/ggdiagram/reference/ob_array.md).
  Given, they replace `node_spacing` and `layer_spacing` (distances
  between centers), so that larger shapes from `observed` or `latent`
  never overlap (e.g.,
  `ob_path_diagram(fit, observed = redefault(ob_rectangle, width = 2.5), sep = 0.5)`).

- [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  styles the labels of a path diagram with label keywords:
  `"latent labels"`, `"observed labels"`, and `"node labels"` for the
  names of variables; `"path labels"`, `"loading labels"`,
  `"regression labels"`, `"intercept labels"`, `"variance labels"`, and
  `"covariance labels"` for estimates; and `"error labels"` (e.g.,
  `restyle(dg, "latent labels", color = "white")`). Settings are
  [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  properties, with one value for all or one for each label, and are kept
  when the diagram is redrawn (e.g., by
  [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)).
  Error labels now also keep changes made with `@` when their error node
  moves.

- [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)
  moves several variables of a path diagram at once, each beside its own
  `from` (e.g.,
  `place(dg, c("i", "s", "a"), from = bind(c(box1, box2, box3)), where = "above")`),
  with one `where` and `sep` for all or one for each. What is attached
  to them is drawn once, from where they all end up, so this is faster
  than moving them one at a time (about 40% for three factors with 18
  loadings). Setting the centers of several nodes at once (e.g.,
  `dg@latent@center <- ...`) is also drawn once.

- [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  changes variables of a path diagram as well as its paths, variances,
  and covariances: choose them by name (e.g., `"visual"`) or with the
  keywords `"latent"`, `"observed"`, `"error nodes"`,
  `"intercept nodes"`, and `"nodes"`, and give properties to set (e.g.,
  `restyle(dg, "latent", fill = c("red", "gold", "blue"), color = NA)`
  or `restyle(dg, "visual", label = "Visual")`). A setting with one
  value per variable gives each its own. Changing a size (e.g.,
  `radius`, or `b` for an observed variable) redraws what is attached.
  Variables are still moved with
  [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md).
  [`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md) and
  [`align_labels()`](https://wjschne.github.io/ggdiagram/reference/align_labels.md)
  say when they are given a variable.

- [`stretch()`](https://wjschne.github.io/ggdiagram/reference/stretch.md)
  scales an object by different amounts in x and y,
  [`slant()`](https://wjschne.github.io/ggdiagram/reference/stretch.md)
  shears it, and
  [`transform_shape()`](https://wjschne.github.io/ggdiagram/reference/stretch.md)
  applies any 2 by 2 matrix, as TikZ’s `xscale`, `yscale`, `xslant`,
  `yslant`, and `cm` do, keeping `origin` fixed. A shape keeps its class
  while its stretched form is still a shape of that kind (a circle
  stretched evenly, an upright rectangle); otherwise it becomes the
  class that can draw it (a circle becomes an
  [`ob_ellipse()`](https://wjschne.github.io/ggdiagram/reference/ob_ellipse.md),
  a slanted rectangle or a stretched regular polygon an
  [`ob_polygon()`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md),
  a stretched arc an
  [`ob_path()`](https://wjschne.github.io/ggdiagram/reference/ob_path.md)).
  Patterns and linear shades turn with their shapes; shadows do not. A
  new “Transformations” article shows them, together with moving (`+`,
  [`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md),
  [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md),
  [`ob_array()`](https://wjschne.github.io/ggdiagram/reference/ob_array.md)),
  turning
  ([`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md)),
  resizing
  ([`rescale()`](https://wjschne.github.io/ggdiagram/reference/rescale.md)),
  and mirroring
  ([`reflect()`](https://wjschne.github.io/ggdiagram/reference/reflect.md),
  moved there from the lines article).

- [`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md)
  and
  [`rescale()`](https://wjschne.github.io/ggdiagram/reference/rescale.md)
  take style properties of the result in `...` (e.g.,
  `nudge(x, 1, fill = "red")`), as the other transformations do.
  [`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md)
  documented this before, but failed with “unused argument”.

- Shadows: the shapes that take a `shade` also gain a `shadow` style
  property that draws a drop shadow under the shape, as in TikZ’s
  `shadows` library. `shadow = TRUE` makes one with the defaults, and
  [`shadow_drop()`](https://wjschne.github.io/ggdiagram/reference/shadow_drop.md)
  sets its offsets (in mm), `color`, `alpha`, and `blur` (in mm, drawn
  as many faint copies, so any graphics device can draw it). Shadows do
  not turn with
  [`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md)
  or
  [`reflect()`](https://wjschne.github.io/ggdiagram/reference/reflect.md),
  since the light that casts them does not move. A new “Shadows” section
  in the colors article shows them.

- Patterns: the shapes that take a `shade` also gain a `pattern` style
  property that draws lines or dots over the shape’s fill (or shade),
  cut to its edge and under its border, as in TikZ’s `patterns` library.
  [`pattern_lines()`](https://wjschne.github.io/ggdiagram/reference/pattern_lines.md)
  draws evenly spaced lines at an `angle`,
  [`pattern_crosshatch()`](https://wjschne.github.io/ggdiagram/reference/pattern_lines.md)
  crossed lines, and
  [`pattern_dots()`](https://wjschne.github.io/ggdiagram/reference/pattern_lines.md)
  a grid of dots; the name of a pattern (`"lines"`, `"crosshatch"`, or
  `"dots"`) makes it with its defaults. Spacing and line widths keep
  their size however large the shape is, and
  [`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md)
  and
  [`reflect()`](https://wjschne.github.io/ggdiagram/reference/reflect.md)
  turn patterns with their shapes. Patterns need a graphics device that
  supports clipping paths (e.g., ragg, svg, or pdf); other devices draw
  the shapes without them, with a warning once per session. A new
  “Patterns” section in the colors article shows them.

- Shading: circles, ellipses, rectangles, polygons, regular polygons,
  stars, Reuleaux polygons, intercepts, wedges, and circular segments
  gain a `shade` style property that fills the shape with a color
  gradient in place of `fill`.
  [`shade_linear()`](https://wjschne.github.io/ggdiagram/reference/shade_linear.md)
  makes a gradient that runs across the shape at an `angle`,
  [`shade_radial()`](https://wjschne.github.io/ggdiagram/reference/shade_linear.md)
  one that runs out from a `center`, and
  [`shade_ball()`](https://wjschne.github.io/ggdiagram/reference/shade_linear.md)
  a radial one with a highlight and a darker edge, like TikZ’s
  `ball color`; a character vector of colors is the same as
  `shade_linear(colors)`. Each shape is shaded on its own, and
  [`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md)
  and
  [`reflect()`](https://wjschne.github.io/ggdiagram/reference/reflect.md)
  turn or mirror its shade with it. Colors are blended in OKLab, as in
  arrow gradients. Shades need a graphics device that supports gradients
  (e.g., ragg, svg, or pdf); a device that does not report that it can
  (e.g., the default [`png()`](https://rdrr.io/r/grDevices/png.html)
  device on Windows) fills each shape with the middle color of its
  shade, with a warning once per session. A new “Shading” section in the
  colors article shows them.

- [`reflect()`](https://wjschne.github.io/ggdiagram/reference/reflect.md)
  mirrors an object across a line (an `ob_line`, or the line through an
  `ob_segment`) or through a point; the default mirror is the y-axis.
  Every shape keeps its class: angles of ellipses, rectangles, regular
  polygons, stars, and Reuleaux polygons are mirrored, arcs keep their
  arrows at the same ends, braces point to the other side, and functions
  are flipped (`y_scale` changes sign). Intercepts and labels move but
  keep their angle, and sloped segment labels stay upright.

- [`align_labels()`](https://wjschne.github.io/ggdiagram/reference/align_labels.md)
  (and so the aligned loadings of
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md))
  gives each factor’s labels a height of their own when labels from
  different factors would overlap at one, as where the loadings of the
  intercept and slope of a growth model cross. The heights are a label
  apart, centered where the labels would have been, and the first factor
  (leftmost, or topmost) is nearest the factors.

- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  draws intercepts (`~1`) as triangles labeled `1`, each with a path to
  its variable labeled with the estimate. By default it draws those
  written in the model syntax (e.g., `i ~ 1` and `s ~ 1` in a growth
  model), not those lavaan adds with `meanstructure = TRUE`;
  `intercepts = TRUE` draws all of them and `FALSE` none. A triangle
  goes on the variable’s outer side, or diagonally beside its variance
  or error node, and layers whose variables have both are spaced wider
  to fit them. The triangles are in `dg@intercepts` (made by the new
  `intercept` argument, white by default), and their paths (e.g.,
  `"y ~1"`) work with
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  (also with the keyword `"intercepts"`),
  [`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md), and
  [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)
  like other paths.

- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  takes `FALSE` for `"none"` in `residuals` and `estimates` (e.g.,
  `residuals = FALSE`). `TRUE` is an error, since it names no choice.

- [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  sets the ends of paths and covariances of an
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  at anchors of their nodes, with `from` and `to`: a named point (e.g.,
  `restyle(dg, "visual =~ x1", to = "north")`) or an angle (degrees,
  [`degree()`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md),
  [`radian()`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md),
  [`turn()`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md),
  or a name such as `"left"`). Anchors follow their nodes when they are
  moved with
  [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md).

- [`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md)
  removes chosen paths, variances, or covariances from a diagram made by
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  (e.g., `omit(dg, c("visual ~~ textual", "x1 ~~ x1"))`), chosen as in
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md).
  Other parts keep their changes, removed parts stay removed when nodes
  are moved, and covariances can use sides freed by removed variances.
  The label of a part can be removed without the part (e.g.,
  `omit(dg, labels_of("loadings"))`, `omit(dg, "loading labels")`, or
  `omit(dg, "visual =~ x1 label")`).

- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  labels a parameter with its name from the model syntax (e.g., `a` in
  `V3 ~ a*V1`) where there is no number to show, as in syntax without
  coefficients, or with coefficients for only some parameters.

- Styles can set the `label.margin` and `label.padding` of
  [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  and the `color` of
  [`ob_reuleaux()`](https://wjschne.github.io/ggdiagram/reference/ob_reuleaux.md)
  (e.g., `ob_reuleaux(style = ob_style(color = "red"))`). Their defaults
  (margins of 1 and 2 points, a black outline) now lie beneath `style`
  rather than being argument defaults that a style could not override.

- [`ob_polar()`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  takes `...`, so it accepts any style property, as
  [`ob_point()`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  does.

- [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)
  puts a label beside a shape (any shape with a center, and polygons),
  as TikZ’s `label=` option does:
  `place(ob_label("Stage 1"), box, where = "north", sep = 0.1)` puts it
  `sep` beyond the shape’s edge in the direction `where`. Before, it
  failed with an error, though labels could be placed beside points and
  other labels.

- New
  [`ob_star()`](https://wjschne.github.io/ggdiagram/reference/ob_star.md)
  draws stars with `n` points, a `radius` to the tips, and an
  `inner_radius` to the notches between them (by default the classic
  star, whose edges line up across the notches: about `0.382 * radius`
  for five points). Stars point up by default (`angle = 90`) and take
  `vertex_radius` for rounded corners. Like other shapes with a center,
  they work with
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  (straight, `arc_bend`, and `route`),
  [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md),
  [`ob_array()`](https://wjschne.github.io/ggdiagram/reference/ob_array.md),
  [`intersection()`](https://wjschne.github.io/ggdiagram/reference/intersection.md),
  [`inside()`](https://wjschne.github.io/ggdiagram/reference/inside.md),
  [`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md),
  [`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md),
  and
  [`rescale()`](https://wjschne.github.io/ggdiagram/reference/rescale.md),
  and have `@point_at()`, `@normal_at()`, `@tangent_at()`, `@tips`,
  `@vertices`, `@area`, and `@perimeter`.

- [`ob_array()`](https://wjschne.github.io/ggdiagram/reference/ob_array.md)
  makes grids (as TikZ’s `matrix` does): with `k = c(rows, columns)`,
  the shapes are laid out in rows and columns, spaced as in other
  arrays, with `sep = c(between rows, between columns)` (or one value
  for both). Each row runs in the direction `where`, and each new row
  starts 90 degrees clockwise from it, so the default `"east"` gives a
  matrix layout. Cells get ids `"r{row}c{column}"` and labels numbered
  by row and column (e.g., X_(1,2)), and can be picked out with
  `g[2, 3]`, a row with `g[2, ]`, or a column with `g[, 3]` (e.g.,
  `connect_elbow(g[1, 1], g[2, 3])`). It works with every class
  [`ob_array()`](https://wjschne.github.io/ggdiagram/reference/ob_array.md)
  takes.

- [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  gains `route`, for elbow connectors made of horizontal and vertical
  legs, as with TikZ’s `-|` and `|-`: `"hv"` (horizontal, then
  vertical), `"vh"`, `"hvh"` (with the vertical leg halfway between the
  objects), and `"vhv"`. The route runs between the objects’ centers and
  is cut where it leaves and enters them, so it meets their sides; it
  works with every shape
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  takes, and returns an `ob_path`. Labels on elbow connectors are
  upright unless `label_sloped` is given. New
  [`connect_elbow()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  is
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  with `route = "hv"`.

- Elbow connectors can have rounded corners:
  `connect(route = , vertex_radius = )`, in plot units, with the name
  polygons use for their corners. A radius too large for a leg is made
  smaller.

- [`ob_rectangle()`](https://wjschne.github.io/ggdiagram/reference/ob_rectangle.md),
  [`ob_ellipse()`](https://wjschne.github.io/ggdiagram/reference/ob_ellipse.md),
  and
  [`ob_circle()`](https://wjschne.github.io/ggdiagram/reference/ob_circle.md)
  gain `fit`, which draws the shape around other objects (one object, a
  list of objects, or an
  [`ob_shape_list()`](https://wjschne.github.io/ggdiagram/reference/ob_shape_list.md)),
  as TikZ’s `fit` library does, e.g.,
  `ob_rectangle(fit = indicators, vertex_radius = 0.2)` to box the
  indicators of a factor. The shape is centered on the objects’ bounding
  box grown by `fit_sep` (default 0.25) on each side: a rectangle is
  that box, and a circle or an ellipse passes through its corners, an
  ellipse in the box’s proportions. Superellipses (`m1` and `m2`) also
  pass through the corners, so the squarer they are, the closer they hug
  the objects. The SEM presets take `fit` too (e.g.,
  `ob_latent(fit = x)`).

- [`ob_covariance()`](https://wjschne.github.io/ggdiagram/reference/ob_covariance.md)
  gains `arc_bend`, as in
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md).
  When it is given, the covariance is a circular arc (an `ob_arc`)
  instead of a Bézier curve: the arc
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  draws between the two objects, cut at their edges, with fins that
  match the head. Positive values bulge to the same side as the default
  Bézier curve (the opposite of the sign in
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)),
  1 makes a semicircle, and about 0.41 matches the roundness of the
  default `theta` of 45 degrees. `where`, `theta`, `bend`, and
  `looseness` shape only Bézier curves, and are ignored with a warning.
  In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  use `covariance = redefault(ob_covariance, arc_bend = 0.4)`, and
  `restyle(dg, "covariances", arc_bend = 0.6)` changes the bulge.

- [`bind()`](https://wjschne.github.io/ggdiagram/reference/bind.md),
  `[`, and
  [`data2shape()`](https://wjschne.github.io/ggdiagram/reference/data2shape.md)
  work with
  [`ob_intercept()`](https://wjschne.github.io/ggdiagram/reference/ob_intercept.md),
  and
  [`ob_array()`](https://wjschne.github.io/ggdiagram/reference/ob_array.md)
  takes intercepts.
  [`bind()`](https://wjschne.github.io/ggdiagram/reference/bind.md) and
  [`ob_array()`](https://wjschne.github.io/ggdiagram/reference/ob_array.md)
  said they did not support the class, and `[` returned an `ob_ngon`. An
  intercept’s `@tibble` now holds its own arguments (`width`, not the
  `radius`, `n`, and `angle` of `ob_ngon`), so it can be rebuilt from
  it.

- [`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md)
  moves polygons, paths, and Bézier curves (it had no method for them),
  and takes an `ob_point` for the distance (e.g.,
  `nudge(ob_circle(), ob_point(1, 2))`) for every shape, as it already
  did for segments and braces.
  [`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md)
  and
  [`rescale()`](https://wjschne.github.io/ggdiagram/reference/rescale.md)
  take labels: a label’s center moves, and its angle and font size stay
  as they were.

- [`rescale()`](https://wjschne.github.io/ggdiagram/reference/rescale.md)
  takes arcs, including wedges and circular segments (it had no method
  for them). The center and radius are scaled, the angles are kept, and
  a label moves with the arc.

- `[` subsets an
  [`ob_shape_list()`](https://wjschne.github.io/ggdiagram/reference/ob_shape_list.md)
  by position or by `id`, as it does other objects. An `id` can name one
  shape inside an object that holds several (e.g.,
  `dg@paths["dem65 ~ ind60"]` for one path of an
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  whose paths are an `ob_shape_list` because some are arcs). The result
  is one object when every piece has the same class (e.g., an
  `ob_segment` of the chosen segments), and an `ob_shape_list`
  otherwise. Before, `[` on a shape list was the base list method: an
  `id` returned `list(NULL)`, and positions returned a plain list.

- [`ob_covariance()`](https://wjschne.github.io/ggdiagram/reference/ob_covariance.md)
  gains `theta`, the angle between the line joining the two objects and
  the direction in which the curve leaves them (default 45 degrees, as
  before). Larger angles give rounder curves that meet the objects
  farther from the line, so several covariances on one object need not
  share an endpoint.

- New
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  makes a path diagram of a lavaan model (a fit, model syntax, or a
  parameter table) as ordinary ggdiagram objects: observed and latent
  nodes (from
  [`ob_observed()`](https://wjschne.github.io/ggdiagram/reference/sem_nodes.md)
  and
  [`ob_latent()`](https://wjschne.github.io/ggdiagram/reference/sem_nodes.md)),
  paths for loadings and regressions, and variances and covariances,
  labeled with standardized estimates by default. Variables are laid out
  in layers, with each latent variable over the indicators that load on
  it most, and regressions among latent variables ordering their row
  (predictors first), with arcs over variables in between. It returns an
  `ob_path_diagram`, an S7 object whose parts are ordinary ggdiagram
  objects, so anything can be read and changed with `@` (e.g.,
  `dg@latent["speed"]@fill <- "gray90"`) before it is added to a plot
  with `ggdiagram() + ob_path_diagram(fit)`; moving a node redraws what
  is attached to it. Options set the direction of the layers, which
  estimates to show, significance stars, residuals as error nodes, node
  labels, and the functions that make each part. Model syntax can be
  drawn without fitting: without coefficients, the paths have no labels,
  and with coefficients from -1 to 1 on every loading, regression, and
  covariance, the model is taken as standardized and completed with
  [`simstandard::model_complete()`](https://rdrr.io/pkg/simstandard/man/model_complete.html),
  which adds the residual variances. Models with several groups or
  levels, composites, or feedback loops are not supported yet. A new
  article, “Path Diagrams from lavaan Models”, shows how to use it.

- [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)
  moves a variable in an
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  beside another variable or any shape (e.g.,
  `place(dg, "x2", from = "visual", where = "left", sep = 2)`), and
  redraws its paths, variance, covariances, and error node; its variance
  turns away from the variables it is connected to.

- New
  [`align_labels()`](https://wjschne.github.io/ggdiagram/reference/align_labels.md)
  lines up the labels of chosen paths in an
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  (e.g., `align_labels(dg, "loadings")`), sliding each along its own
  path, straight or curved, so that paths between the same two layers
  have their labels at the same height (or the same `x` when the layers
  run side by side). `position` sets where along the paths they go, and
  `value` sets the coordinate. The alignment is kept when
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  or [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)
  redraws a path, and `position = NULL` removes it.
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  aligns the labels of loadings by default (`align_loadings = TRUE`).
  Before, `@set_label_y()` could do this only for diagrams whose paths
  were all segments, used one height for all of them, and was undone by
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  and
  [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md).

- New
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  rebuilds chosen parts of an
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  with new settings (e.g.,
  `restyle(dg, "latent variances", looseness = 2)`), keeping their
  labels and placement and leaving other parts as they are. Parts are
  chosen by their `id`s in lavaan syntax, by keywords such as
  `"loadings"`, `"latent variances"`, or `"covariances"`, or with
  tidyselect helpers such as `starts_with("speed =~")`.

- Constructors (and
  [`ob_style()`](https://wjschne.github.io/ggdiagram/reference/ob_style.md),
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md),
  and other functions that pass `...` to a style) now warn about
  argument names they do not know, instead of ignoring them silently.
  For example, `ob_rectangle(radius = unit(5, "mm"))` warns that
  `radius` was ignored (the argument is `vertex_radius`). This found
  mistakes in the articles: the rounded corners in the rectangles and
  polygons articles, and an
  [`ob_intercept()`](https://wjschne.github.io/ggdiagram/reference/ob_intercept.md)
  and an
  [`ob_covariance()`](https://wjschne.github.io/ggdiagram/reference/ob_covariance.md)
  in the causal paths article, had been given arguments that were
  ignored. Extra columns in data given to
  [`data2shape()`](https://wjschne.github.io/ggdiagram/reference/data2shape.md)
  are still dropped without a warning, and
  [`as.geom()`](https://wjschne.github.io/ggdiagram/reference/as.geom.md)
  still takes ggplot2 geom parameters.

- New SEM node presets for path diagrams:
  [`ob_observed()`](https://wjschne.github.io/ggdiagram/reference/sem_nodes.md)
  (a superellipse with `m1 = 15`, a 2-by-2 rounded square),
  [`ob_latent()`](https://wjschne.github.io/ggdiagram/reference/sem_nodes.md)
  (a circle with `radius = sqrt(.5 + sqrt(5) / 2) * sqrt(4 / pi)`, about
  1.44, whose area is about the golden ratio times the observed node’s),
  and
  [`ob_error()`](https://wjschne.github.io/ggdiagram/reference/sem_nodes.md)
  (a circle with `radius = 0.5`). They are
  [`ob_ellipse()`](https://wjschne.github.io/ggdiagram/reference/ob_ellipse.md)
  and
  [`ob_circle()`](https://wjschne.github.io/ggdiagram/reference/ob_circle.md)
  with other defaults, so every argument can still be changed, and
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md),
  [`ob_variance()`](https://wjschne.github.io/ggdiagram/reference/ob_variance.md),
  and
  [`ob_covariance()`](https://wjschne.github.io/ggdiagram/reference/ob_covariance.md)
  work with them as with any ellipse or circle. They set only the
  shapes, not label styles.

- New
  [`ob_function()`](https://wjschne.github.io/ggdiagram/reference/ob_function.md)
  draws the curve of a function, y = f(x), over a domain (`xlim`), as an
  object rather than a
  [`stat_function()`](https://ggplot2.tidyverse.org/reference/geom_function.html)
  layer. `origin` says where the function’s point (0, 0) goes in the
  plot, `x_scale` and `y_scale` stretch the curve, and `angle` turns it,
  so a normal density can be drawn at any size and place in a plot with
  equal axes, without changing the plot’s scales or aspect ratio. It is
  vectorized (a list of functions, with their own domains), is drawn as
  an `ob_path` (`@path`), so it takes the same styles, arrowheads, and
  labels set along the curve, and is drawn in pieces where the function
  is not finite (e.g., 1/x at 0). `height` sets `y_scale` so that the
  curve’s farthest point from its axis is that many units away (e.g.,
  `height = 4` for a density 4 units high, whatever its standard
  deviation). `@point_at(x)` gives the point of the curve at the
  function’s `x` (e.g., the peak of a density at its mean),
  `@point_at_x()` and `@point_at_y()` find where the curve crosses
  vertical and horizontal lines in the plot (solved exactly, returning
  one `ob_point` as
  [`intersection()`](https://wjschne.github.io/ggdiagram/reference/intersection.md)
  does), and `@tangent_at()` and `@normal_at()` give the tangent line
  and a point perpendicular to the curve.
  `@area(from, to, baseline = 0)` makes an `ob_polygon` of the region
  between the curve and its baseline, for shading under a curve (e.g.,
  the tail of a density).
  [`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md),
  [`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md),
  and
  [`rescale()`](https://wjschne.github.io/ggdiagram/reference/rescale.md)
  move, turn, and stretch the curve,
  [`midpoint()`](https://wjschne.github.io/ggdiagram/reference/midpoint.md)
  measures along its length,
  [`intersection()`](https://wjschne.github.io/ggdiagram/reference/intersection.md)
  solves where it crosses lines, segments, circles, ellipses,
  rectangles, and polygons (along the function, not between drawn
  points), and
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  joins it at its point nearest the other object. Functions that do not
  take a vector of values are wrapped with
  [`Vectorize()`](https://rdrr.io/r/base/Vectorize.html), with a
  message.
  [`bind()`](https://wjschne.github.io/ggdiagram/reference/bind.md) and
  `[` work as for other shapes.

- New
  [`ob_brace()`](https://wjschne.github.io/ggdiagram/reference/ob_brace.md)
  draws curly braces between two points, for grouping objects (e.g., the
  indicators of a latent variable) or marking a span. `depth` sets how
  far the tip sticks out (negative values point it the other way),
  `position` slides the tip along the brace (default 0.5, the middle),
  `curvature` sets the proportion of the shorter side of the tip that is
  curved rather than straight (from 1, all curls, to 0, a square brace),
  `radius` fixes the width of the curls instead (half of `depth` makes
  quarter circles), `pointed = FALSE` removes the tip (making a
  bracket), `offset` moves the brace perpendicular to the line between
  its end points (toward the tip if positive, away if negative), and a
  label goes beyond the tip. The brace points to the left of the
  direction from `p1` to `p2`.
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  starts or ends at the tip, and
  [`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md),
  [`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md),
  [`rescale()`](https://wjschne.github.io/ggdiagram/reference/rescale.md),
  [`bind()`](https://wjschne.github.io/ggdiagram/reference/bind.md), and
  `[` work as for other shapes.

- [`ob_array()`](https://wjschne.github.io/ggdiagram/reference/ob_array.md)
  works with
  [`ob_ngon()`](https://wjschne.github.io/ggdiagram/reference/ob_ngon.md),
  [`ob_reuleaux()`](https://wjschne.github.io/ggdiagram/reference/ob_reuleaux.md),
  [`ob_polygon()`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md),
  and
  [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md).
  Polygons are spaced by their bounding boxes and moved with their
  labels; labels are spaced by `sep` between their centers, and take new
  text with `label`.

- [`ob_reuleaux()`](https://wjschne.github.io/ggdiagram/reference/ob_reuleaux.md)
  gains `x` and `y`, which override the coordinates of `center`, as in
  the other shapes.

- [`ob_path()`](https://wjschne.github.io/ggdiagram/reference/ob_path.md),
  [`ob_bezier()`](https://wjschne.github.io/ggdiagram/reference/ob_bezier.md),
  and
  [`ob_arc()`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md)
  gain `distort` (a ggarrow distortion, e.g., `"sinewave"`), and
  [`ob_bezier()`](https://wjschne.github.io/ggdiagram/reference/ob_bezier.md)
  and
  [`ob_arc()`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md)
  gain `force_arrow`, which
  [`ob_segment()`](https://wjschne.github.io/ggdiagram/reference/ob_segment.md)
  already had. They were silently ignored before. Because
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md),
  [`ob_variance()`](https://wjschne.github.io/ggdiagram/reference/ob_variance.md),
  and
  [`ob_covariance()`](https://wjschne.github.io/ggdiagram/reference/ob_covariance.md)
  pass their dots on, `connect(arc_bend = ..., distort = "sinewave")`
  and connectors with `from_offset` or `to_offset` now draw the
  distortion too.

### Bug fixes

- Plots and shapes are no longer hundreds of MB when serialized (e.g.,
  in a knitr or Quarto cache, or with
  [`saveRDS()`](https://rdrr.io/r/base/readRDS.html)) if ggdiagram is
  installed with source kept (`R_KEEP_PKG_SOURCE=yes` or
  `R CMD INSTALL --with-keep.source`). A plot of one labeled rectangle
  was 388 MB; it is now about 2.5 MB, 1 MB more than without source
  kept. CRAN and r-universe binaries were not affected.

- Subsetting a rectangle with `[` (and so
  [`unbind()`](https://wjschne.github.io/ggdiagram/reference/unbind.md))
  no longer drops its `vertex_radius`.

- A `class_color` set with `@` as a shape’s `color` or `fill` (e.g.,
  `x@fill <- class_color(c("red", "blue"))`) is now stored as text, as
  the constructors store it. Before, it stayed a `class_color`, and
  shapes with several colors set this way failed to draw. The same holds
  for the other colors of a style and for the colors of patterns and
  shadows.

- [`ob_latex()`](https://wjschne.github.io/ggdiagram/reference/ob_latex.md)
  images now count toward a plot’s limits. They were drawn with
  [`ggplot2::annotation_raster()`](https://ggplot2.tidyverse.org/reference/annotation_raster.html),
  which leaves the scales alone, so a plot whose other objects were
  narrower than an equation cut off the equation’s ends (e.g., an
  equation with short annotation arrows in a wide figure). Each equation
  now also adds an invisible
  [`geom_blank()`](https://ggplot2.tidyverse.org/reference/geom_blank.html)
  layer at its corners, so it adds two layers to a plot instead of one.

- [`ob_path()`](https://wjschne.github.io/ggdiagram/reference/ob_path.md)
  ignored `label_sloped = FALSE`: its labels were always set along the
  path, bending at its corners. They are now drawn level, at their
  `position` along the path (or at their `center`, if given), as on
  Bézier curves and arcs. This also makes labels on elbow connectors
  (`connect(route = )`) upright, as documented.

- [`ob_latex()`](https://wjschne.github.io/ggdiagram/reference/ob_latex.md)
  without a `family` works where Arial is not installed (e.g., on
  Linux): it uses Arial where it is installed and LaTeX’s default font
  elsewhere. Before, LaTeX stopped on the missing font. And when LaTeX
  makes no PDF (e.g., for a `family` that is not installed),
  [`ob_latex()`](https://wjschne.github.io/ggdiagram/reference/ob_latex.md)
  stops with LaTeX’s own reason (such as `The font "X" cannot be found`)
  and points to the log, instead of a missing-file error from
  `pdftools`.

- A text label set on a shape after it is made (e.g.,
  `set_props(x, label = "A")` or `x@label <- "A"`) is placed as the
  constructor would place it: at the center of a shape (turned with it),
  along an arc, or at the middle of a segment. Before, it was not drawn.

- `@point_at()` of rectangles and polygons takes styles (e.g.,
  `color = "red"`), as it does for other shapes.

- A segment’s text label takes the segment’s style, not the style of its
  start point. Before,
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  from a shape with `color = NA` drew no label, even with
  `color = "black"` given.

- A label made without a `size` takes the font size in effect when it is
  drawn (e.g., from `ggdiagram(font_size = 16)`), not the one in effect
  when its shape was made. Before, a shape made before the first
  `ggdiagram(font_size)` call kept a smaller label.

- `@normal_at()` of a rotated ellipse or superellipse used a point of
  the rotated shape as if it were unrotated, so its normals pointed the
  wrong way, and some were `NaN` (a negative number raised to a
  fractional power). Variances of rotated nodes (from
  [`ob_variance()`](https://wjschne.github.io/ggdiagram/reference/ob_variance.md),
  which uses the normals) were misshapen or failed to draw, e.g., when a
  rotated observed variable of a path diagram was moved.

- A number set as the `@angle` of an ellipse, rectangle, or Reuleaux
  polygon is read as degrees and stored as an `ob_angle`, as
  constructors read it (ARG-4). Before, the plain number was kept, and
  `[<-` read it as turns, so a rotated shape put back into a larger one
  lost its angle, and `restyle(dg, "observed", angle = 45)` had no
  effect on a path diagram.

- A label style set on some labels of bound Bézier curves, paths, or
  sloped arc labels, and left unset on the others, left the others with
  no value, so with a color set on some, the rest had no color and
  vanished (e.g.,
  `restyle(dg, labels_of(variances_of("Visual")), color = "red")` hid
  the other variance labels of a path diagram). Unset labels now get the
  label’s default (ARG-2b), as labels of segments and other shapes
  already did.

- A fill set on some circles, ellipses, rectangles, or points of an
  object, and left unset on the others, no longer fills the others
  black; they are unfilled, as when no fill is set (ARG-2b). For
  example, `restyle(dg, c("x4", "x5", "x6"), fill = "gray90")` on a path
  diagram turned the other observed variables black.

- Replacing part of an object (`[<-`) with a part whose color is none
  (`NA`) no longer turns the colors of the other parts to none. For
  example, `dg@observed[c("a", "b")]@label@label <- "..."` after setting
  `dg@observed["a"]@color` and `dg@observed["b"]@color` to
  `"transparent"` made every observed variable borderless, because the
  slice gave the transparent colors back as `NA`.

- [`ob_covariance()`](https://wjschne.github.io/ggdiagram/reference/ob_covariance.md)
  gives each pair of objects its own `where` and `looseness` (e.g.,
  `looseness = c(1, 0.8, 1)` for three covariances). Before, only `bend`
  was matched to each pair, and every curve was given all of the values.
  Lengths other than 1 that do not match now give an error.

- Replacing part of a shape (`x[i] <- value`) no longer fails with
  “Cannot create zero-length unit vector” when its `vertex_radius` is a
  [`grid::unit()`](https://rdrr.io/r/grid/unit.html) (e.g., rounded
  rectangles or intercept triangles).

- [`bind()`](https://wjschne.github.io/ggdiagram/reference/bind.md) and
  `[` keep colors set to none (`NA`) apart from colors left unset.
  `bind(c(ob_circle(color = NA), ob_circle(x = 3, color = "red")))` drew
  the first circle with a black border, a slice of a bound object whose
  color was unset was drawn with none, and an unfilled rectangle bound
  with a filled one was filled black. In a bound object, a color set to
  none is now `"transparent"`, and a slice gives it back as `NA`.

- [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  with `arc_bend` drew an empty arc between shapes at some distances
  (e.g., two
  [`ob_latent()`](https://wjschne.github.io/ggdiagram/reference/sem_nodes.md)
  circles 29.1 apart), because
  [`intersection()`](https://wjschne.github.io/ggdiagram/reference/intersection.md)
  of a circle and a point used a fixed tolerance that rounding exceeds
  on large circles. The tolerance is now relative to the radius.

- [`inside()`](https://wjschne.github.io/ggdiagram/reference/inside.md)
  of a superellipse with an odd exponent, such as
  [`ob_observed()`](https://wjschne.github.io/ggdiagram/reference/sem_nodes.md)
  (`m1 = 15`), counted points left of or below its center as inside,
  because an odd power of a negative number is negative. Elbow
  connectors (`connect(route = )`) from or to observed variables that
  left them downward or leftward (routes `"vh"`, `"hvh"`, and `"vhv"`)
  started or ended inside or at the wrong end, and `arc_bend` connectors
  and
  [`intersection()`](https://wjschne.github.io/ggdiagram/reference/intersection.md)
  with arcs and Bézier curves could miss such edges. Only `"hv"` routes
  that left upward or rightward were right.

- [`bind()`](https://wjschne.github.io/ggdiagram/reference/bind.md) and
  [`ob_array()`](https://wjschne.github.io/ggdiagram/reference/ob_array.md)
  of polygons, rectangles,
  [`ob_ngon()`](https://wjschne.github.io/ggdiagram/reference/ob_ngon.md),
  [`ob_reuleaux()`](https://wjschne.github.io/ggdiagram/reference/ob_reuleaux.md),
  and
  [`ob_star()`](https://wjschne.github.io/ggdiagram/reference/ob_star.md)
  failed (“Cannot create zero-length unit vector”) when `vertex_radius`
  was a [`grid::unit()`](https://rdrr.io/r/grid/unit.html), because
  units cannot be combined by
  [`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html).
  They now keep the unit.

- [`ob_reuleaux()`](https://wjschne.github.io/ggdiagram/reference/ob_reuleaux.md)
  refused integer radii (e.g., `radius = 1:3`), which every other shape
  takes.

- [`ob_array()`](https://wjschne.github.io/ggdiagram/reference/ob_array.md)
  of circles, ellipses, rectangles,
  [`ob_ngon()`](https://wjschne.github.io/ggdiagram/reference/ob_ngon.md),
  [`ob_reuleaux()`](https://wjschne.github.io/ggdiagram/reference/ob_reuleaux.md),
  and
  [`ob_intercept()`](https://wjschne.github.io/ggdiagram/reference/ob_intercept.md)
  failed (“formal argument matched by multiple actual arguments”) when
  given one of the shape’s own arguments, such as `radius`, `n`,
  `angle`, `width`, or `m1`; only styles could be set. An argument in
  `...` now replaces the copied shape’s value, e.g.,
  `ob_array(ob_ngon(), k = 3, n = 3:5)`.

- Points lost their `id` when another point was added to or subtracted
  from them (e.g., `p + ob_point(1, 1)`, and so
  [`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md)),
  and when they were rotated or rescaled. They keep it now; when both
  sides have ids, the left-hand side’s are kept.

- A label with no text (e.g., the label of a covariance drawn as an arc
  in an
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  of syntax without estimates) failed to draw with an error about
  subsetting rows. It is now skipped, as labels that are `NA` already
  were.

- [`bind()`](https://wjschne.github.io/ggdiagram/reference/bind.md) and
  `[` of several polygons,
  [`ob_ngon()`](https://wjschne.github.io/ggdiagram/reference/ob_ngon.md)s,
  or
  [`ob_reuleaux()`](https://wjschne.github.io/ggdiagram/reference/ob_reuleaux.md)s
  with a `vertex_radius` (e.g.,
  `ob_ngon(x = 1:2, vertex_radius = 0.1)[1:2]`) failed, because their
  tibble repeats the one `vertex_radius` on every row. They now keep the
  one value.

- Adding or subtracting a point from a polygon, path, Bézier curve, or
  label (e.g., `ob_polygon(p) + ob_point(1, 1)`) called itself until R
  stopped with “evaluation nested too deeply”. It now moves the shape,
  as it does for shapes with a center and for segments.

- Labels now move with their shapes. After
  [`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md),
  [`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md),
  or
  [`rescale()`](https://wjschne.github.io/ggdiagram/reference/rescale.md),
  labels on circles, ellipses, rectangles,
  [`ob_ngon()`](https://wjschne.github.io/ggdiagram/reference/ob_ngon.md),
  [`ob_reuleaux()`](https://wjschne.github.io/ggdiagram/reference/ob_reuleaux.md),
  arcs, and segments, and after
  [`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md)
  or
  [`rescale()`](https://wjschne.github.io/ggdiagram/reference/rescale.md)
  labels on polygons, were drawn where they had been, because these
  shapes store their label’s position when they are made. A sloped
  segment label also turns with its segment.
  [`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md) of
  a segment (and adding or subtracting a point) dropped its label, `id`,
  and other properties; it keeps them now.

- [`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md)
  of an arc (or wedge or circular segment) about a point other than its
  center moved the center but did not turn the start and end angles, so
  the arc pointed the wrong way. It now turns as a whole.

- [`intersection()`](https://wjschne.github.io/ggdiagram/reference/intersection.md)
  of an arc or Bézier curve with a circle, ellipse, rectangle, regular
  polygon, or Reuleaux polygon returned the first of the curve’s drawn
  points past the edge, up to one point spacing (about 0.01 units for an
  arc of radius 1) off it, so connectors made with `arc_bend` started
  and ended off the edges. The crossing is now solved along the curve
  and lies on the edge (to within 1e-10, or about 1e-8 for polygons and
  regular polygons, whose
  [`inside()`](https://wjschne.github.io/ggdiagram/reference/inside.md)
  allows that much). Bézier curves failed with any of these shapes
  (“Property not found”); they now work, either way round, and arcs and
  Bézier curves now also intersect
  [`ob_polygon()`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md).
  Connectors made with `from_offset` or `to_offset` now end on the edges
  of the shapes they join, instead of at the first drawn point outside
  them. For a wedge, only its arc is intersected, not its sides.

- [`ob_path()`](https://wjschne.github.io/ggdiagram/reference/ob_path.md)
  with an empty label (`""`) for some paths failed to draw (“undefined
  columns selected”), and an `NA` label (e.g., from
  [`bind()`](https://wjschne.github.io/ggdiagram/reference/bind.md) of
  labeled and unlabeled paths) drew with a warning about missing values.
  Paths without label text are now drawn without a label.

- A label set along an arc, Bézier curve, or path
  (`label_sloped = TRUE`) drew a second copy of the whole curve under
  it, without resection or arrowheads, because geomtextpath 0.2.1 draws
  the path even when asked for text only. It showed as a doubled line,
  most plainly where an
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  regression arcs over a variable, past the gap `resect` leaves at each
  end. The label layer now hides its path.

- Arcs lost their `id` when subset with `[` or combined with
  [`bind()`](https://wjschne.github.io/ggdiagram/reference/bind.md)
  (e.g., `ob_arc(id = c("a", "b"))["b"]@id` was empty), because the
  `@tibble` of an arc had no `id` column. Wedges and circular segments
  kept it. It now has one, as other shapes do.

- [`unbind()`](https://wjschne.github.io/ggdiagram/reference/unbind.md)
  of an `ob_shape_list` returns a plain list of its objects, as
  documented. It returned the `ob_shape_list` itself.

- Replacing part of a segment, path, Bézier curve, or arc with `[<-`
  (e.g., `s["q"] <- new_segment`) failed, because it assumed a shape
  with a `@center`. Connectors are now replaced one by one, keeping
  their labels.

- When some objects had a named linetype (e.g., `"dashed"`) and others
  none, drawing them failed, because the default linetype (the number 1)
  could not go in a column of names. The default is now given by name
  (`"solid"`).

- [`bind()`](https://wjschne.github.io/ggdiagram/reference/bind.md) and
  `[` reset `label_sloped` on segments, paths, Bézier curves, and arcs
  to the constructor’s default, because it was not stored with the rest
  of each object’s data. So the labels of bound variances (made with
  `label_sloped = FALSE`) followed the curve, upside down below a node.
  They now keep each object’s value.

- Binding labeled and unlabeled segments (or other shapes) and plotting
  them gave a ggplot2 warning about removed rows, because the unlabeled
  ones had `NA` labels. Those are no longer drawn. An `ob_label` that
  holds only such placeholders also no longer warns about missing
  `label.margin` and `label.padding` columns.

- When the package was loaded with source references (e.g., with
  `devtools::load_all()` or installed with `--with-keep.source`),
  objects reported a preset made with
  [`redefault()`](https://wjschne.github.io/ggdiagram/reference/redefault.md)
  as their class: `S7::S7_class(ob_circle())` was the
  [`ob_latent()`](https://wjschne.github.io/ggdiagram/reference/sem_nodes.md)
  function, `S7::S7_class(ob_ellipse())` was
  [`ob_observed()`](https://wjschne.github.io/ggdiagram/reference/sem_nodes.md),
  and arcs were
  [`ob_wedge()`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md).
  Values were right, but rebuilding an object from its class used the
  preset’s defaults. Objects now report their own class. Normal installs
  were not affected.

- A label centered on an arc (e.g.,
  `ob_label(center = ob_arc(end = 90))`, which labels the angle) was
  meant to be justified toward the arc’s center, but the justification
  was passed to the style under a misspelled name (`polar2just`) and
  ignored. It is now applied, so such labels sit inside the arc instead
  of centered on it. Found by the new warning for unknown arguments.

- A
  [`ggplot2::margin()`](https://ggplot2.tidyverse.org/reference/element.html)
  set as a default with
  [`redefault()`](https://wjschne.github.io/ggdiagram/reference/redefault.md)
  (e.g., `redefault(ob_label, label.padding = margin(3, 2, 0, 2))`) made
  every label from the new function fail with “`@label.padding` must be
  , not ”, although the same margin passed to
  [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  worked. Under ggplot2 4.0, a margin is a unit rather than a list, and
  the empty value left in its place was a number. Defaults of
  `label.padding`, `label.margin`, and the other list styles
  (`gradient`, `arrow_head`, `arrow_fins`, `arrow_mid`) now work, so the
  `fig-path` and `fig-wedge` figures in the causal paths article build
  again.

- A label with `position = NA` and no `center` now goes at the middle of
  every shape, as it already did on paths. Before, it was not drawn on
  segments and unsloped arcs (its center was `NA`), and it was drawn at
  (0, 0) on unsloped Bézier curves.

- [`ob_array()`](https://wjschne.github.io/ggdiagram/reference/ob_array.md)
  of an
  [`ob_point()`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  dropped the point’s style (e.g.,
  `ob_array(ob_point(0, 0, color = "red"), k = 3)` made points with no
  color), because the style was passed where `y` goes. The copies now
  keep the style, and an argument such as `color = "blue"` overrides it.

- A plain number given as `vertex_radius` made polygons, regular
  polygons, Reuleaux polygons, and rectangles disappear, because ggforce
  reads a number as a fraction of the panel width (e.g.,
  `vertex_radius = 0.1` rounded off 10% of the plot, which erased any
  smaller shape). Only
  [`grid::unit()`](https://rdrr.io/r/grid/unit.html) values worked. A
  number is now in plot units, like the radius of a circle, so
  `ob_polygon(tri, vertex_radius = 0.15)` rounds corners by 0.15 units;
  this is exact when the axes have the same scale (e.g.,
  [`coord_equal()`](https://ggplot2.tidyverse.org/reference/coord_fixed.html),
  the default of
  [`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md)).
  Units such as `grid::unit(3, "mm")` work as before. A radius larger
  than the shape still erases it.

- [`str()`](https://rdrr.io/r/utils/str.html) of a
  [`degree()`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md)
  angle showed its value in turns (e.g., `0.125` for 45 degrees),
  including inside shapes (an arc’s `@end` of 90 degrees showed as
  `0.25`). It now shows `"45°"`, as
  [`radian()`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md)
  and
  [`turn()`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md)
  angles already showed their own units.

- Labels drawn along a curve (on paths, and on Bézier curves and arcs
  with `label_sloped = TRUE`) ignored `label.color`, `text.color`, and
  `label.size`, because geomtextpath names them `boxcolour`,
  `textcolour`, and `boxlinewidth`. They are now used, as they are for
  other labels. Unset, they draw as before.

- [`ob_line()`](https://wjschne.github.io/ggdiagram/reference/ob_line.md)
  ignored some arguments and silently made the line y = 0: `slope`
  without `intercept` (e.g., `ob_line(slope = 1)`), more than one
  `xintercept` (e.g., `ob_line(xintercept = c(1, 2))`), and a partial
  set of `a`, `b`, and `c`. Now `slope` alone makes a line through the
  origin, `slope` with `xintercept` makes a line through
  (`xintercept`, 0) (vertical if the slope is infinite), every
  `xintercept` is used, and a partial set of `a`, `b`, and `c` is an
  error.

- [`circle_from_3_points()`](https://wjschne.github.io/ggdiagram/reference/circle_from_3_points.md)
  made three identical circles, instead of one, when the three points
  were given as one `ob_point` (e.g.,
  `circle_from_3_points(ob_point(c(0, 1, 1), c(3, 1, 7)))`).

- [`str()`](https://rdrr.io/r/utils/str.html) failed on any list that
  held a ggdiagram object (e.g., `str(list(ob_circle()))`, or the
  arrowheads of a connector), because the
  [`str()`](https://rdrr.io/r/utils/str.html) methods did not take the
  extra arguments [`str()`](https://rdrr.io/r/utils/str.html) passes on.
  They now do.

- [`str()`](https://rdrr.io/r/utils/str.html) of a ggdiagram object puts
  one space after each property’s colon on every R version (e.g.,
  `@ x: num 1`). R-devel’s [`str()`](https://rdrr.io/r/utils/str.html)
  no longer starts its output with a space, so properties showed as
  `@ x:num 1`; angles inside shapes always did (`@ end :[1] "90°"`).

- [`equation()`](https://wjschne.github.io/ggdiagram/reference/equation.md)
  of lines and segments wrote coefficients of 1 and terms of 0, and
  could write zero as “-0”: the line y = x was “y = 1x - 0” (general
  form “-1x + 1y - 0 = 0”), and y = 4 in general form was “-0x + 1y - 4
  = 0”. They are now “y = x”, “-x + y = 0”, and “y - 4 = 0”, in all
  three forms and in both markdown and LaTeX. Code that compares
  equation text may need updating.

- [`inside()`](https://wjschne.github.io/ggdiagram/reference/inside.md)
  could call a point on a polygon’s edge “inside” (1) instead of “on the
  edge” (0), because its edge test needed two products of floating-point
  numbers to be exactly equal. It now allows for rounding.

- The `point_at()` of a regular polygon
  ([`ob_ngon()`](https://wjschne.github.io/ggdiagram/reference/ob_ngon.md))
  returned the center for an `NA` angle. It now returns an `NA` point,
  as circles, ellipses, and rectangles do.

- Hatch marks on arcs (`@hatch()` with `k > 1`) were spaced 2 \* pi
  times farther apart than `sep`, because `sep / radius` (radians) was
  read as turns. They are now `sep` apart along the arc.

- [`ob_rectangle()`](https://wjschne.github.io/ggdiagram/reference/ob_rectangle.md)
  ignored an edge anchor (`north`, `south`, `east`, or `west`) unless
  both `width` and `height` were given, making a rectangle at the origin
  instead. An anchor alone, or with only one of `width` and `height`,
  now places the rectangle there (sizes default to 1). Also, `west` and
  `east` with a `height` put the rectangle `height / 2` too low (e.g.,
  `ob_rectangle(east = ob_point(4, 0), width = 4, height = 2)` was
  centered at y = -2, not 0).

- The `point_at()` of a rectangle dropped points for `NA` angles, so
  fewer points came back than angles went in. It now returns an `NA`
  point, as circles and ellipses do.

- `==` for circles compared each circle’s radius with itself, so circles
  with the same center and different radii were equal. It now compares
  the radii of both circles.

- [`bind()`](https://wjschne.github.io/ggdiagram/reference/bind.md) put
  every Reuleaux polygon at the origin, because
  [`ob_reuleaux()`](https://wjschne.github.io/ggdiagram/reference/ob_reuleaux.md)
  did not take `x` and `y`.

- When shapes with and without a style were bound into one object (e.g.,
  `bind(c(ob_path(p1, color = "red"), ob_path(p2)))`), the shapes
  without a style got no color or linewidth from
  [`ob_path()`](https://wjschne.github.io/ggdiagram/reference/ob_path.md),
  [`ob_polygon()`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md),
  [`ob_ngon()`](https://wjschne.github.io/ggdiagram/reference/ob_ngon.md),
  [`ob_reuleaux()`](https://wjschne.github.io/ggdiagram/reference/ob_reuleaux.md),
  and
  [`ob_intercept()`](https://wjschne.github.io/ggdiagram/reference/ob_intercept.md),
  so outlines were not drawn and paths disappeared. They now get the
  geom’s defaults, as circles, rectangles, and the other shapes already
  did.

- [`bind()`](https://wjschne.github.io/ggdiagram/reference/bind.md) on a
  class it does not support gave the error “could not find function
  `.fn`”. It now names the class (e.g., `ob_intercept`, whose binding is
  not yet supported).

- `force_arrow` in
  [`ob_path()`](https://wjschne.github.io/ggdiagram/reference/ob_path.md)
  was stored but never reached the geom, and a value set in a `style`
  was ignored. Both work now.

- [`ob_line()`](https://wjschne.github.io/ggdiagram/reference/ob_line.md)
  checked a `slope` or `intercept` given with `a`, `b`, and `c` against
  `-b / a` and `-c / a` instead of `-a / b` and `-c / b`, so consistent
  values were rejected (e.g.,
  `ob_line(a = 1, b = 2, c = -4, slope = -0.5)`) and inconsistent ones
  were accepted. It also raised an error only when every value was
  inconsistent. It now checks each line, with a small tolerance for
  rounding.

- [`get_depth()`](https://wjschne.github.io/ggdiagram/reference/get_depth.md)
  ignored `max_depth` and always stopped at a depth of 20. It now uses
  the value given.

- The error for a path group with fewer than 2 points gave the wrong
  number of points (always 1).

- Errors from
  [`ob_bezier()`](https://wjschne.github.io/ggdiagram/reference/ob_bezier.md)
  label functions said “ob_segment”, and errors from
  [`inside()`](https://wjschne.github.io/ggdiagram/reference/inside.md)
  with an `ob_reuleaux` said “ob_ngon”.

### Documentation and internal changes

- ggdiagram objects and plots serialize much faster and smaller (e.g.,
  in knitr/Quarto chunks with `cache: true`). When the package is
  installed with source references kept, S7 classes no longer embed the
  whole package source, and plot layers no longer capture the internal
  calling frames. A labeled shape plot dropped from about 250 MB to
  about 2 MB.
- [`inside()`](https://wjschne.github.io/ggdiagram/reference/inside.md)
  is faster for rectangles and polygons, and so is everything that calls
  it, such as cutting connectors where they meet a shape. The results
  are the same.
- A rectangle’s `@point_at()` and `@normal_at()` are about three times
  faster. The points are the same.
- Making objects is faster: an
  [`ob_style()`](https://wjschne.github.io/ggdiagram/reference/ob_style.md)
  with colors about ten times,
  [`ob_point()`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  about three times, and
  [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  about three times, which makes subsetting (`[`) and
  [`unbind()`](https://wjschne.github.io/ggdiagram/reference/unbind.md)
  of shapes with labels about 30% faster. Colors given as text no longer
  go through their setter, the styles of points are combined directly in
  point arithmetic (e.g., `p2 - p1` and
  [`midpoint()`](https://wjschne.github.io/ggdiagram/reference/midpoint.md)),
  constructors find their own defaults without searching the call stack,
  and the style every label starts from is made once. The objects are
  the same.
- Curved connectors (arcs and Bezier curves) are cut where they meet a
  shape with fewer calls to
  [`inside()`](https://wjschne.github.io/ggdiagram/reference/inside.md),
  which makes drawing them a little faster.
- Error messages now use cli. They name the function you called (e.g.,
  [`inside()`](https://wjschne.github.io/ggdiagram/reference/inside.md)
  or
  [`ob_array()`](https://wjschne.github.io/ggdiagram/reference/ob_array.md))
  rather than an internal helper or method, and they show the values
  that were wrong (e.g., the unknown position name, the `id` that
  matched no object, or the lengths that differ). Code that matches
  error text with `expect_error()` or
  [`grepl()`](https://rdrr.io/r/base/grep.html) may need updating,
  because the wording changed.
- The lavaan diagrams article has a new “Growth models” section: a
  latent growth model with the means of its intercept and slope. Its
  “Current limits” section no longer says that intercepts are not drawn.
- Every class help page has a section on getting and setting properties:
  the arguments can be read and set with `@`, and the additional
  (computed) properties can only be read. The exceptions are marked:
  arguments that cannot be changed after the object is made (e.g., the
  compass points of
  [`ob_rectangle()`](https://wjschne.github.io/ggdiagram/reference/ob_rectangle.md),
  or the `slope` of
  [`ob_line()`](https://wjschne.github.io/ggdiagram/reference/ob_line.md))
  and computed properties that can be set (e.g., `@radius` of
  [`ob_intercept()`](https://wjschne.github.io/ggdiagram/reference/ob_intercept.md)).
- [`ob_segment()`](https://wjschne.github.io/ggdiagram/reference/ob_segment.md)
  and
  [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  default `x` and `y` to `numeric(0)`, as the other shapes do, and
  `label_sloped` follows `label` in
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md).
  Results do not change.
- Every exported help page now has examples, including
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md),
  [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md),
  [`ob_array()`](https://wjschne.github.io/ggdiagram/reference/ob_array.md),
  [`ob_segment()`](https://wjschne.github.io/ggdiagram/reference/ob_segment.md),
  [`ob_line()`](https://wjschne.github.io/ggdiagram/reference/ob_line.md),
  [`ob_polygon()`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md),
  [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md),
  [`ob_style()`](https://wjschne.github.io/ggdiagram/reference/ob_style.md),
  [`intersection()`](https://wjschne.github.io/ggdiagram/reference/intersection.md),
  [`projection()`](https://wjschne.github.io/ggdiagram/reference/projection.md),
  [`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md),
  and
  [`rescale()`](https://wjschne.github.io/ggdiagram/reference/rescale.md)
  (25 pages in all).
- The help page of
  [`circle_from_3_points()`](https://wjschne.github.io/ggdiagram/reference/circle_from_3_points.md)
  says it returns an `ob_circle` (it said `ob_point`), explains how
  `p1`, `p2`, and `p3` work together, and has an example with the 3
  points in one `ob_point`.
- The
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  methods are now in `R/connect.R`, and each is written with only the
  work it does (finding where the connector starts and ends), so that
  they no longer repeat all of the generic’s arguments. Connectors are
  unchanged.
- The `centerpoint` class (the parent of shapes with a center) and its
  methods moved from `R/labels.R` and `R/ellipses.R` to
  `R/centerpoint.R`.
- The help pages of
  [`ob_path()`](https://wjschne.github.io/ggdiagram/reference/ob_path.md)
  and
  [`ob_bezier()`](https://wjschne.github.io/ggdiagram/reference/ob_bezier.md)
  say that `fill` is stored but not drawn (ggarrow arrows have no fill);
  in
  [`ob_arc()`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md),
  `fill` colors wedges and circular segments.

### Dependency changes

- Now requires cli \>= 3.6.0 and S7 \>= 1.0.1. With older versions of
  S7, some styles and shapes fail to build.
- Now imports compiler, gridtext, and tidyselect. gridtext and
  tidyselect were already installed with ggtext and dplyr, and compiler
  comes with R.
- Now suggests svglite and vdiffr, for the visual tests.

## ggdiagram 0.3.0 *2026-11-16*

CRAN release: 2026-11-15

- Updates for compatibility with S7 \> 0.2.2
  ([@t-kalinowski](https://github.com/t-kalinowski),
  [\#9](https://github.com/wjschne/ggdiagram/issues/9)).

### Breaking changes

- `ob_segment` now defaults to black when no color is specified (or
  inherited) unless `color = NA` is set explicitly. Objects derived from
  segments, such as `@midpoint()`, therefore carry `color = "black"`.
- The `connect` color now comes from the `from` object. Previously the
  `to` object’s color overrode it.
- `ob_path@segment` no longer carries arrowheads or fins, and each
  segment keeps the style of its own path.

### New features

- Color gradients for arrows. `ob_segment`, `ob_path`, `ob_bezier`, and
  `ob_arc` gain a `gradient` property: a vector of 2 or more colors (or
  a list of such vectors, one per object) that makes a smooth gradient
  from the arrow’s fins to its head. Gradients are drawn as grid
  gradient fills, so they require a graphics device that supports them
  (e.g., ragg, svg, or pdf). For paths, beziers, and arcs, the gradient
  follows a straight line from start to end, not the curve.
- New functions
  [`geom_arrow_segment_gradient()`](https://wjschne.github.io/ggdiagram/reference/geom_arrow_segment_gradient.md)
  and
  [`geom_arrow_gradient()`](https://wjschne.github.io/ggdiagram/reference/geom_arrow_gradient.md)
  apply the gradients in ordinary ggplot2 code (ggarrow does not accept
  gradient colors). The approach was inspired by
  [`ggforce::geom_link()`](https://ggforce.data-imaginist.com/reference/geom_link.html)
  and its color gradients along segments, by Thomas Lin Pedersen, the
  author of ggforce.
- Gradients are interpolated in the OKLab color space by default, which
  avoids the dull midpoints of RGB interpolation (e.g., blue to yellow
  no longer passes through gray). The gradient is sampled at many
  closely spaced stops, following the approach in Matt DesLauriers’ post
  [Perceptually Smooth Multi-Color Linear
  Gradients](https://observablehq.com/@mattdesl/perceptually-smooth-multi-color-linear-gradients).
  Use the `space` argument of the gradient geoms, or
  `options(ggdiagram.gradient_space = ...)`, to choose `"oklab"`,
  `"oklch"`, `"lab"`, `"lch"`, or `"rgb"`.
- `connect` now uses a color gradient by default when the `from` and
  `to` objects have different colors. An object’s color is its `color`,
  or its `fill` if `color` is `NA`, or black if both are `NA`. If the
  two colors are identical, no gradient is used and the connector has
  that color. Specifying `color`, `gradient`, or a style with a color
  overrides this behavior.
- `ob_style` and `ob_segment` gain `distort` (a ggarrow distortion,
  e.g., `"sinewave"`) and `force_arrow` (draw the arrowhead even if the
  segment is too short). `ob_path` gains `force_arrow`.

### Bug fixes

- [`ob_latex()`](https://wjschne.github.io/ggdiagram/reference/ob_latex.md)
  now calls `xelatex` correctly when TinyTeX is not installed (the old
  [`system2()`](https://rdrr.io/r/base/system2.html) call was
  malformed). It also runs in non-stop mode so a LaTeX error can’t hang
  the R session.
- Fixed bug in `round_probability` so that `NA` does not throw an error
  when digits are specified.

### Documentation and internal changes

- New “Color gradients” sections in the segments, paths, Bézier, and
  arc/wedge articles.
- Reorganized source files: generics moved to `R/generics.R` and helper
  functions to `R/helpers.R`.
- Added copyright holder (`cph`) role to the maintainer in
  `DESCRIPTION`.
- Code linted with jarl (e.g., `||` instead of `|` in scalar conditions,
  leading zeros on decimals).

### Dependency changes

- Now requires ggarrow \>= 0.2.0 and farver \>= 2.1.0 (needed for
  gradients).
- Minimum R version is now 4.4.0 (ggdiagram now uses base R’s `%||%`).
- stats is now declared in Imports. Removed unused Suggests (marquee,
  rmarkdown, svglite); added snakecase (used in articles).

## ggdiagram 0.2.0 *2026-05-04*

CRAN release: 2026-05-23

- Better documentation of objects (used Posit Assistant to identify
  undocumented properties).
- More complete set of tests (used Posit Assistant to generate many of
  them)
- `ob_angle` objects (i.e., `degree`, `radian`, and `turn`) gain an
  `@upright` slot useful for preventing angled text from being upside
  down.
- `ob_reuleaux` and `ob_ngon` gain additional function slots similar to
  those of `ob_circle`.
- `ob_segment`, `ob_bezier`, and `connect` can set label positions with
  equal x and y coordinates via the `@set_label_x` and `@set_label_y`
  property functions.
- Added `map2_ob` function to map over 2 ggdiagram objects
- Added `rescale` function to resize ggdiagram objects
- Made `ob_intercept` a special case of `ob_ngon`.
- Breaking change: Renamed all instances of `@segments` to `@segment`
  for the sake of consistency.

## ggdiagram 0.1.3 *2025-10-15*

- [6](https://github.com/wjschne/ggdiagram/issues/6) ggforce 0.5.0 or
  higher is now required

## ggdiagram 0.1.2 *2025-09-15*

- Fix print method for `class_color`
- Fix bug in polygon slot for `ob_ellipse`

## ggdiagram 0.1.1 *2025-09-14*

CRAN release: 2025-09-14

- ggplot2 4.0.0 broke ggdiagram 0.1.0. New version requires ggplot2
  4.0.0 or higher.
- Fix print method for `class_color`
- Fix `@tangent_at` for ellipses when given a point

## ggdiagram 0.1.0 *2025-08-18*

CRAN release: 2025-08-19

- Initial CRAN submission.
