# Changelog

## ggdiagram (development version)

- ggdiagram objects and plots serialize much faster and smaller (e.g.,
  in knitr/Quarto chunks with `cache: true`). When the package is
  installed with source references kept, S7 classes no longer embed the
  whole package source, and plot layers no longer capture the internal
  calling frames. A labeled shape plot dropped from about 250 MB to
  about 2 MB.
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

### Breaking changes

- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  spaces variables by the distance between the edges of their nodes by
  default (`node_sep = 0.4` in a layer, `layer_sep = 2.55` between
  layers), as
  [`ob_array()`](https://wjschne.github.io/ggdiagram/reference/ob_array.md),
  [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md),
  and
  [`arrange_indicators()`](https://wjschne.github.io/ggdiagram/reference/arrange_indicators.md)
  do, so that larger shapes from `observed` or `latent` keep the same
  gaps. Before, the defaults were distances between centers
  (`spacing = 2.4`, `layer_spacing = 5`). Factor models, structural
  models, and growth models look the same (layers are 0.015 closer); a
  higher-order factor is 0.4 farther from its factors, layers of latent
  variables drawn as wide ellipses are closer, and path models without
  latent variables are narrower (layers 4.55 apart instead of 5).
  `spacing` and `layer_spacing` now default to `NULL`; given, they space
  by centers as before (e.g.,
  `ob_path_diagram(fit, spacing = 2.4, layer_spacing = 5)` for the old
  layout), and cannot be given with `sep` or `layer_sep`.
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
- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  with `residuals = "none"`, covariances between latent variables leave
  them as they do beside variances (at 45 degrees, wider over variables
  in between), and no longer straight out of their outer sides with
  their ends spread along them. Covariances between observed variables
  still use the free sides.
- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  a covariance drawn as an arc (e.g.,
  `covariance = redefault(ob_covariance, arc_bend = 0.5)`) is the arc
  `ob_covariance(x, y, arc_bend = )` draws between the same nodes: on
  the circle through their centers, cut at their edges, bulging away
  from the diagram’s center. Before, it was bent between the points
  where a Bézier covariance would leave the nodes (45 degrees from the
  line between their centers), so the same `arc_bend` drew a smaller
  circle that missed the centers. Arcs between free sides (observed
  variables without variances, with `residuals = "none"`) are unchanged.
  For ends like the old ones, set them as anchors with
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)’s
  `from` and `to` (e.g.,
  `restyle(dg, "visual ~~ textual", from = 45, to = 135)` when `visual`
  is left of `textual` and the arc bulges up).
- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  draws covariances a little tighter by default
  (`covariance = redefault(ob_covariance, looseness = 0.8)`, before
  `ob_covariance` with a looseness of 1), including those between
  variables with others between them. For the old curves, give
  `covariance = ob_covariance`.
- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  draws intercept triangles with slightly rounded corners
  (`vertex_radius = grid::unit(2, "pt")`). For sharp corners, give
  `intercept = redefault(ob_intercept, fill = "white", color = "black")`.
- With `estimates = "est"`,
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  labels a parameter fixed in the model with the value it was fixed to,
  as it would be written (`1`, `0.5`, `3`), and keeps two decimals for
  estimates (`0.78`). Before, fixed values had two decimals too
  (`1.00`), so the fixed loadings of a growth model read `0.00`, `1.00`,
  `2.00`, `3.00`, and a marker loading fixed at 1 looked like an
  estimate. Coefficients written in syntax that is not standardized
  (e.g., `y ~ 2*x`) also show as written (`2`, before `2.00`).
  Standardized labels are unchanged. To get the old labels, set them on
  the paths (e.g., `dg@paths["F =~ x1"]@label@label <- "1.00"`).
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

### New features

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
  only). `primary = TRUE` or `FALSE` separates primary loadings from
  cross-loadings (e.g.,
  `restyle(dg, loadings_of(primary = FALSE), linetype = "dashed")`), and
  `residual = TRUE` or `FALSE` residual variances from the variances of
  variables without predictors. They can be combined with names, ids,
  and keywords in [`c()`](https://rdrr.io/r/base/c.html), and they
  chain: a selector that gives variables or error nodes can be given to
  another (e.g.,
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

- Subsetting a rectangle with `[` (and so
  [`unbind()`](https://wjschne.github.io/ggdiagram/reference/unbind.md))
  no longer drops its `vertex_radius`.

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

- [`ob_latex()`](https://wjschne.github.io/ggdiagram/reference/ob_latex.md)
  without a `family` works where Arial is not installed (e.g., on
  Linux): it uses Arial where it is installed and LaTeX’s default font
  elsewhere. Before, LaTeX stopped on the missing font. And when LaTeX
  makes no PDF (e.g., for a `family` that is not installed),
  [`ob_latex()`](https://wjschne.github.io/ggdiagram/reference/ob_latex.md)
  stops with LaTeX’s own reason (such as `The font "X" cannot be found`)
  and points to the log, instead of a missing-file error from
  `pdftools`.

- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md),
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md),
  and other steps that redraw paths no longer warn that aligned labels
  do not reach their shared coordinate. These steps line up the labels
  again, often while the layout is half rearranged (e.g., factors moved
  before their indicators with
  [`arrange_indicators()`](https://wjschne.github.io/ggdiagram/reference/arrange_indicators.md)),
  and the warning named a coordinate the user had not given. Such a
  label now goes to the alignment’s `position` along its path.
  [`align_labels()`](https://wjschne.github.io/ggdiagram/reference/align_labels.md)
  still warns about the paths it is given.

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

- [`arrange_indicators()`](https://wjschne.github.io/ggdiagram/reference/arrange_indicators.md)
  measures `between` and `sep` on the outlines of the nodes, not on
  their bounding boxes, so rotated indicators, and rows at angles other
  than above, below, left, or right, are spaced by their true edges.
  Before, their gaps were too wide or too narrow.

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

- [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  gives each chosen part its own color when given colors made with
  [`class_color()`](https://wjschne.github.io/ggdiagram/reference/class_color.md)
  (e.g., `color = class_color(cols)@darken(0.6)`), as it does with a
  character vector. Before, every label got the first color, with
  warnings, and each chosen variance was drawn once in every color.

- [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  with a label keyword moves the labels of paths with `position` (e.g.,
  `restyle(dg, "path labels", position = 0.25)`). Before, the position
  was stored but the labels stayed where they were, and the labels of
  loadings were held in place by their alignment.

- Replacing part of an object (`[<-`) with a part whose color is none
  (`NA`) no longer turns the colors of the other parts to none. For
  example, `dg@observed[c("a", "b")]@label@label <- "..."` after setting
  `dg@observed["a"]@color` and `dg@observed["b"]@color` to
  `"transparent"` made every observed variable borderless, because the
  slice gave the transparent colors back as `NA`.

- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  no longer lets nodes overlap when they are too large for
  `node_spacing` or `layer_spacing`: such layers are spread so that
  their nodes are at least 0.2 apart. This happened with larger shapes
  from `observed` or `latent`, and with latent variables that share
  indicators, which the default circles (2.87 wide) are too large for at
  the default `spacing` (2.4).

- [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  gives each chosen path, variance, or covariance its own value when a
  setting has one value for each (e.g.,
  `restyle(dg, "latent variances", color = c("red", "gold", "blue"))`).
  Before, each was given the whole vector, and the colors did not change
  as asked. For settings whose value for one part is itself a vector
  (`gradient`, `shade`, `pattern`, `shadow`, `label.margin`, and
  `label.padding`), a list gives one for each (e.g.,
  `gradient = list(c("red", "gold"), c("red", "blue"))`), and a vector
  is one for all.

- [`ob_covariance()`](https://wjschne.github.io/ggdiagram/reference/ob_covariance.md)
  gives each pair of objects its own `theta`, `where`, and `looseness`
  (e.g., `theta = c(45, 60, 45)` for three covariances). Before, only
  `bend` was matched to each pair, and every curve was given all of the
  values. Lengths other than 1 that do not match now give an error.

- Curved connectors (arcs and Bezier curves) are cut where they meet a
  shape with fewer calls to
  [`inside()`](https://wjschne.github.io/ggdiagram/reference/inside.md),
  which makes drawing them, and
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  with paths that bend, a little faster.

- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  is faster again (about 40% for a model with 18 loadings). Checking
  whether each path would pass through a node rebuilt every node for
  every path; the sizes of the nodes are now measured once.

- In a diagram made by
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  moving a node (e.g., with
  [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md))
  now also redraws loadings and regressions elsewhere that bent around
  it, or that would now pass through it. Before, only the paths attached
  to the moved node were redrawn, so moving several nodes one after
  another could leave a path curved around where a node used to be.

- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  the `looseness` of the `covariance` maker (e.g.,
  `covariance = redefault(ob_covariance, looseness = 0.4)`) now also
  changes covariances between variables with others between them. Their
  looseness, computed to clear the variances in between, was used as is;
  it is now multiplied by the given looseness.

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

- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  wide labels of paths (e.g., `estimates = "est"` with `signif = TRUE`)
  no longer crowd their neighbors as much. Their widths are estimated,
  aligned labels of loadings that would overlap move toward the
  indicators (up to 70% of the way), and the layer is widened (up to 1.5
  times `spacing`) for what is left. Diagrams whose labels fit, such as
  standardized estimates without stars, are unchanged. In large models
  at small figure sizes labels can still crowd; a wider figure or a
  smaller `font_size` helps.

- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  middle layers are laid out with room for variances:

  - The variables at the ends of a middle layer point their variances
    (or error nodes) away from it (e.g., the top one north and the
    bottom one south in a diagram that runs right), rather than all to
    one side, where the top one’s pointed into its neighbor.
  - A middle layer with three or more variables is spaced wider (by 1.75
    with variances, 2.25 with error nodes), so that the variances of
    those between its ends fit between them.
  - A path whose straight line would cross a variable (e.g., `x7 ~ x1`
    with `x4 ~ x1` and `x7 ~ x4`) bends around it, away from that
    variable’s variance. A path that passes between variables on both
    sides stays straight.
  - A covariance can use a side of its variables that has no variance on
    it; before, any variance on the variables kept it to their corners.

- [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  with `color = NA` (or another color set to `NA`) hid every variance,
  covariance, or path of the diagram rather than the chosen ones,
  because the others’ colors were also `NA` when the parts were bound
  together. A color set to `NA` is now drawn as `"transparent"`.

- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  of model syntax with a covariance that has no coefficient (e.g.,
  `V2 ~~ V3`) failed when drawn (“Can’t subset rows with
  `!is.na(d_label$label)`”).
  [`ob_covariance()`](https://wjschne.github.io/ggdiagram/reference/ob_covariance.md)
  took an empty `label` (`character(0)`) as a label with no text rather
  than as no label, and a Bezier with such a label could not be drawn.
  An empty label is now no label, and a Bezier with a label that has no
  text is drawn without it.

- A variance moved to another side with
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  (e.g., `restyle(dg, "dem60 ~~ dem60", where = "west")`) has its label
  beside the loop on that side. Before, the loop moved, but its label
  stayed justified for the old side, so it sat beside the loop’s end.

- The label of an arc covariance
  ([`ob_covariance()`](https://wjschne.github.io/ggdiagram/reference/ob_covariance.md)
  with `arc_bend`) is centered on the arc, as the label of a Bezier
  covariance is on its curve. Before, it was set beside the arc, on its
  outer side. Set `hjust` or `vjust` for another placement.

- In
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  covariances between variables of the same rank with no variances or
  error nodes (e.g., with `residuals = "none"`) leave from the
  variables’ outer sides, and covariances that share a side are spread
  along it, nested so they do not cross, rather than meeting at one
  point. Before, they kept to the corners, as if making room for
  variances that were not drawn, so covariances between neighbors were
  squeezed into the gap between them. Arc covariances (e.g.,
  `covariance = redefault(ob_covariance, arc_bend = 0.6)`) now end where
  Bezier covariances do; before, they were aimed at the centers of the
  variables, so arcs between neighbors were hidden inside them and
  longer arcs ran along the variables in between.

- [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  with arc covariances (e.g.,
  `covariance = redefault(ob_covariance, arc_bend = 0.6)`) warned that
  `theta` does not apply when `arc_bend` is given, for covariances that
  pass over other nodes. The wider `theta` and `looseness` it sets for
  those are for Bézier curves, and are now left out for arcs.

- [`ob_covariance()`](https://wjschne.github.io/ggdiagram/reference/ob_covariance.md)
  drawn as a Bézier curve (without `arc_bend`) now takes its color the
  way arc covariances and
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  do: unless `color` is given (directly or in `style`), it runs as a
  gradient from the color of `x` to that of `y`, or takes their shared
  color. Before, it was black unless a color was given.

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

- Now requires cli \>= 3.6.0.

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
