# ggdiagram Development Priorities

Working checklist for ggdiagram development. Check items off (`- [x]`) as they are finished, and add new items under the right section. Keep finished items in place until the next release, then move them to the **Done** section (and to NEWS.md).

Last reviewed: 2026-12-03

## Before the next CRAN release

- [ ] Review `dev/CONVENTIONS.md` against the code, and decide or fix its open inconsistencies (every release). Reviewed 2026-12-08 for the functions added since 0.3.0: inconsistencies 15 to 17 found and resolved. Review again if more functions are added before the release.
- [x] (Done 2026-12-03, with tests.) Fix `==` for `ob_circle`, which compares `e1@radius` with itself (`R/circles.R`), so circles with the same center and different radii are reported as equal. Add a test.
- [x] (Done 2026-12-03, with tests.) Fix the consistency checks in `ob_line()` (`R/lines.R`): they compare `slope` with `-b / a` and `intercept` with `-c / a`, but `@slope` is `-a / b` and `@intercept` is `-c / b`, so consistent values are rejected (e.g., `ob_line(a = 1, b = 2, c = 0, slope = -0.5)`) and inconsistent ones can pass. They also use `all()`, so they flag only when every value is inconsistent. Add tests.
- [x] (Done 2026-12-03, with clearer arguments and an example.) Fix the `@returns` of `circle_from_3_points()`, which says "ob_point object" but returns an `ob_circle`.
- [x] Add examples to the exported help pages that have none (DOC-3). Done 2026-12-03: 25 pages; `R CMD check --as-cran` runs all examples, including the `\donttest{}` LaTeX one, in about 15 s, none over 3 s.
- [x] (Done 2026-12-05, with tests.) `vertex_radius` given as a plain number makes polygons and rectangles disappear, because ggforce reads a number as a fraction of the panel. A number is now in plot units (scaled to the panel's x range by `GeomShapeDiagram` in `R/helpers.R`, so exact with equal axes); units work as before. Documented in the `vertex_radius` help text.
- [ ] Run `R CMD check --as-cran` and the reverse-dependency checks in `revdep/`. `R CMD check --as-cran` passed with 0 errors, warnings, and notes on 2026-12-08 (without the online CRAN-incoming checks); the reverse-dependency checks are not yet run.

## 1. SEM node presets

The articles rebuild the same structural equation model shapes with `redefault()` in nearly every example (`gallery.qmd`, `causalpaths.qmd`, `automation.qmd`), with different settings each time (observed variables use `m1` values from 8 to 15). Built-in presets would give one default and shorten every SEM example. Build them as `redefault()` wrappers (CLASS-7), the way `ob_wedge` and `ob_circular_segment` are built from `ob_arc`.

- [x] `ob_observed()`: a superellipse (`ob_ellipse` with a large `m1`) for observed variables. Done 2026-12-06: `m1 = 15` (6 of 9 uses in the articles), `a = b = 1`.
- [x] `ob_latent()`: a circle for latent variables. Done 2026-12-06: `radius = sqrt(4 / pi)`, about the area of the observed node; changed 2026-12-08 to `sqrt(.5 + sqrt(5) / 2) * sqrt(4 / pi)` (about 1.44), the golden ratio times that area.
- [x] `ob_error()`: a small circle (e.g., `radius = 0.5`) for error and disturbance terms. Done 2026-12-06: `radius = 0.5`. All three are in `R/sem.R`, on one help page (`sem_nodes`).
- [x] Check that `ob_variance()`, `ob_covariance()`, `ob_intercept()`, and `connect()` work with each preset (they dispatch on `centerpoint`, so they should). Done 2026-12-06, with tests in `test-sem.R`.
- [x] Rewrite the SEM examples in the published articles to use the presets. Done 2026-12-06: `causalpaths.qmd`, `gallery.qmd`, and `automation.qmd`. Where a figure used other sizes (e.g., latent circles of radius 1), the preset is given them, so the figures are unchanged.
- [x] Decide whether a default label style (e.g., italic latent names) belongs in the presets or stays in the user's `redefault()` calls. Decided 2026-12-06: shapes only; label styles stay with the user.

## 2. New shapes

- [x] `ob_brace()`: a curly brace between two points, with a `bend` (depth) and an optional label at its tip, for grouping indicators or marking a span. Done 2026-12-05: a class of its own (`depth`, `position` for the tip, `curvature` as the curved share of the shorter section, from all curls to square, `radius` for curls of a fixed size, `pointed = FALSE` for a bracket, `offset` to move it toward or away from its tip, label beyond the tip), drawn as a path; `connect()` uses the tip.
  - [x] Show `ob_brace()` in an article (New-object checklist, DOC-5). Done 2026-12-06: "Braces" and "Grouping objects with a brace" sections in `vignettes/articles/paths.qmd`.
- [x] `ob_function()` (or `ob_curve()`): a path traced from a function `f(x)` over a range, so that curves such as normal densities (now drawn with `stat_function()` and a hand-computed rescaling ratio in `gallery.qmd`) can be placed, rotated, rescaled, connected, and labeled like other objects. Decide whether it is a class of its own or a constructor that returns an `ob_path`.
  - Decided 2026-12-08: a class of its own, `ob_function()` (in `R/function.R`), which keeps `f`, `xlim`, `origin`, `x_scale`, `y_scale`, and `angle`, and draws through `@path` (an `ob_path`). `@area()` returns an `ob_polygon` for shading rather than a `fill` on the curve.
  - Order (decided 2026-12-08): phases 2, 3, then 5 (the article rewrite, to test the design on a real figure), then 4.
  - [x] Phase 1 (done 2026-12-08, with tests in `test-function.R`): class, constructor, `@path`, drawing (in pieces where `f` is not finite), `str`, `[`, `bind`.
  - [x] Phase 2 (done 2026-12-08, with tests): `@point_at(x)` (function's x), `@point_at_x()` and `@point_at_y()` (plot coordinates, as for Béziers), `@tangent_at()`, `@normal_at()`, and `height` (sets `y_scale` from the farthest point from the axis, the largest |f(x)|). The derivative is a central difference; crossings are solved with `uniroot()`, skipping poles.
  - [x] Phase 3 (done 2026-12-08, with tests): `@area(from, to, baseline = 0, ...)`, an `ob_polygon` under the curve. `baseline` is in the function's y, so the region turns with the curve; no outline and a `"gray80"` fill unless styles are given.
  - [x] Phase 4 (done 2026-12-08, with tests): `nudge()`, `rotate()`, `rescale()`, `midpoint()`, `intersection()`, and `connect()`. Intersections are solved along `f` (`fn_solve()`): with `uniroot()` for lines and segments, by bisection on `inside()` for circles, ellipses, rectangles, polygons, `ob_ngon`, and `ob_reuleaux`; not yet with arcs, Béziers, paths, or other functions. `connect()` joins at the curve's point nearest the other object's center (or a brace's tip). `place()` was left out, as for paths and braces: a curve has no edge to place from.
  - [x] `rescale()` with an `origin` other than (0, 0) returns points measured from that origin, without moving them back (e.g., (3, 4) scaled by 2 from (1, 2) gives (4, 4), not (5, 6)), for points and every shape; `test-rescale.R` expects this. Decide whether it is a bug (found 2026-12-08). Decided 2026-12-08: a bug. `rescale()` now keeps the origin fixed ((5, 6) in the example), and `test-rescale.R` checks a non-zero origin for every class it takes. `ob_arc` had no `rescale()` method; added the same day, moving its label too.
  - [x] Phase 5 (done 2026-12-08): `fig-normal` in `equations.qmd` is kept, because its section teaches `ob_latex(aspect_ratio = )` in a plot that is not 1:1; a new `fig-normalfunction` after it draws the same figure with `ob_function()` in a 1:1 plot. A "Functions" section in `paths.qmd` (DOC-5) shows a labeled curve, a shaded density tail, and densities turned along a regression line.
- [x] `ob_star()`: an n-pointed star with outer and inner radius, built on the `ob_ngon` design (`centerpoint` parent, `n`, `radius`, `angle`, `vertex_radius`). Done 2026-12-09 in `R/star.R`: `inner_radius` (default the classic star, `radius * cos(360 / n) / cos(180 / n)`, or `radius / 3` for `n` of 4 or fewer), `angle = 90` so stars point up, `@tips` and `@vertices`, edges found exactly from the vertices (`point_at`, `normal_at`, `tangent_at`, `inside()`, `intersection()`), and `connect()`, `place()`, `ob_array()`, `nudge()`, `rotate()`, and `rescale()`; shown in `polygons.qmd`.
- [ ] `ob_grid()`: evenly spaced lines (or points) over a region, for coordinate backgrounds and geometric constructions. Lowest priority; wait for a use case.

## 3. Consistency of existing objects

- [x] Give `ob_array()` methods for `ob_ngon`, `ob_reuleaux`, `ob_polygon`, and `ob_label` (it has methods only for points, circles, ellipses, and rectangles). Done 2026-12-03; also gave `ob_reuleaux()` `x` and `y`, so that `bind()` keeps positions.
- [x] Give `ob_ngon`, `ob_reuleaux`, `ob_polygon`, and `ob_path` their own `get_tibble_defaults()` methods (they fall back to the `class_any` method). Done 2026-12-03: bound shapes without a style now get the geom's defaults instead of `NA`.
- [x] Labels stored at a position do not follow every transformation (found 2026-12-08): after `rescale()`, labels on circles, ellipses, and segments are drawn where they were (e.g., a circle labeled at (3, 4) and rescaled by 2 from (1, 2) has its center at (5, 6) and its label at (3, 4)); a labeled segment loses its label after `nudge()` and keeps it in place after `rotate()`. Check every shape under `nudge()`, `rotate()`, and `rescale()`, and move labels with their shapes. Done 2026-12-08: `move_label()` (`R/generics.R`) moves a stored label with its shape in every `nudge()`, `rotate()`, and `rescale()` method that lacked it; sloped segment labels turn too; segment `+` and `-` keep the label and `id`. Also fixed: `rotate()` did not turn an arc's start and end. Tests in `test-rotate.R`, `test-rescale.R`, and `test-addition.R`, with shapes from `helper-labels.R`.
- [x] Missing transformation methods (found 2026-12-08): `nudge()` has no method for polygons, paths, or Bezier curves, nor for a shape with a center nudged by an `ob_point` (`nudge(ob_circle(), ob_point(1, 1))`), though segments and braces take one. `rotate()` and `rescale()` have no method for `ob_label`; decide whether rotating a label turns its text and whether rescaling changes its size. Done 2026-12-09: `nudge()` methods for polygons, paths, and Bézier curves (by `x` and `y` or an `ob_point`, one distance or one per shape), and `nudge(<shape>, <ob_point>)` for shapes with a center, labels, and points. Decided 2026-12-09: `rotate()` and `rescale()` of an `ob_label` move its center and keep its angle and font size. Also fixed: `+` and `-` of a polygon, path, Bézier curve, or label with a point recursed without end.
- [x] Make `bind()` work for `ob_intercept`: rebuilding an intercept from its `@tibble` fails (the tibble has no `angle` column), so `bind()` now says it does not support the class. Check `data2shape()` and `[` for intercepts too. Then let `ob_array()` take intercepts (it now says it does not support them). Done 2026-12-09: the tibble had an `angle` column, but also the `radius` and `n` of `ob_ngon`, which `ob_intercept()` does not take, so `width` was lost. The intercept now has its own `@tibble` (with `width`) and `get_tibble()`, `[` keeps the class, and `ob_array()` takes intercepts. Also fixed: `bind()` and `[` of several polygons, `ob_ngon`s, or `ob_reuleaux`s with a `vertex_radius` failed, because the tibble repeats it on every row.
- [x] `bind()` of polygons, `ob_ngon`s, or `ob_reuleaux`s whose `vertex_radius` is a `grid::unit()` fails in `dplyr::bind_rows()`, which cannot combine units (found 2026-12-09). `[` works. Done 2026-12-09: `bind_rows_units()` (`R/helpers.R`) joins unit columns with `grid::unit.c()`; it also failed for rectangles, stars, and `ob_array()` of them.
- [x] (Done 2026-12-05, with tests.) `ob_array()` for `ob_point` passed the point's style to `ob_point()` positionally, as `y` (`R/points.R`); it now passes `style =`, and arrays of points keep their style.
- [x] Decide which arrow properties every arrow-like object takes (`distort`, `force_arrow`, `fill`) and one arrowhead default (CONVENTIONS open inconsistencies 3 and 4). Done 2026-12-03: `distort` and `force_arrow` everywhere, `fill` kept and documented, `arrowhead_length = 7` everywhere (ARG-3a).
- [x] Decide one order for combining arguments and `style` in constructors (CONVENTIONS open inconsistency 11). Done 2026-12-03: supplied arguments win over `style`, and `style` wins over defaults, in every constructor and in `connect()`, `ob_variance()`, and `ob_covariance()` (ARG-2a).
- [x] Move error messages to cli (CODE-2, open inconsistency 1). Done 2026-12-03: all 58 `stop()` calls converted; property validators return strings; errors name the function the user called.
- [x] (Done 2026-12-03 for `connect()`: all 16 methods are in `R/connect.R`, written with `connect_method()` (CODE-4a), and 150 connectors were checked to be unchanged. The `centerpoint` class and its methods (`place()`, `nudge()`, `projection()`, `midpoint()`, `ob_variance()`, `ob_covariance()`, and arithmetic) moved from `R/ellipses.R` and `R/labels.R` to `R/centerpoint.R` the same day.) Reduce the repetition in `connect()` methods (e.g., `centerpoint`, `ob_polygon`, and `ob_ngon` each repeat the same body against `ob_point`), and move the `centerpoint` methods out of `R/ellipses.R` into a file named for what they do (CODE-4).

- [x] `ob_array()` argument problems left after its `...` fix (found 2026-12-09): `ob_array(ob_ellipse(), k = 3, a = 1:3)` fails because `a` partially matches the generic's `anchor`, which comes before `...`; `ob_reuleaux(radius = 1:3)` fails because integer radii are refused (`@radius must be <double>`), as in arrays. Spacing (`sep`) is measured between the edges in the direction of placement, so for stars the tips of neighbors can come closer than `sep`. Done 2026-12-09: `anchor` moved after `...` in the generic and every method (breaking for a positional `anchor`); `ob_reuleaux`'s `radius` is `class_numeric`, as in other shapes. Left as is: spacing comes from the copied shape, so copies made larger through `...` (e.g., `a = 1:3`) can overlap, and for stars `sep` is measured between edges in the direction of placement, not between tips.

## 4. Testing

- [x] Add `tests/testthat/test-conventions.R` to check the rules that can be checked (constructor argument order, `package = "ggdiagram"`, `id` and `style` arguments, examples on exported help pages, no `stop()`). Mark those rules *Checked* in `dev/CONVENTIONS.md`. Done 2026-12-10: checks of CLASS-1, ARG-1, ARG-2, ARG-3 (`id`), ARG-5, DOC-3, DOC-5, CODE-1, and CODE-2; they found open inconsistencies 18 to 22.
- [x] Replace `expect_no_error()` checks with value checks (CONVENTIONS open inconsistency 10, TEST-1). Done 2026-12-05: every test file, one at a time; the bugs found are listed in NEWS and under the resolved inconsistencies in CONVENTIONS.
- [x] Decide what Bézier `point_at_x()` and `point_at_y()` return. Done 2026-12-05: one `ob_point` with every crossing, empty when none, as `intersection()` returns (CLASS-4).
- [x] Decide whether a labeled Bézier should store its label's real center rather than a (0, 0) placeholder. Done 2026-12-05: it stores the center when the curve is made, as segments and arcs do (CLASS-5).
- [x] Decide where a label with `position = NA` goes. Done 2026-12-05: at the middle of every shape when it has no center, as on paths; with a center, at its center (CLASS-5).
- [x] Decide how `ob_label()` reads a number given as `polar_just` (CONVENTIONS open inconsistency 13). Done 2026-12-05: as degrees, as `ob_style()` and other angles do (ARG-4).
- [x] Decide what `height` means in `@hatch()` (CONVENTIONS open inconsistency 12). Done 2026-12-05: the length of each mark, as for arcs (ARG-3).
- [x] Decide what `position` means in a Bézier curve's `midpoint()` (CONVENTIONS open inconsistency 14). Done 2026-12-05: a fraction of its length, as for labels, paths, segments, and arcs (CLASS-5).
- [x] `intersection()` of an arc or Bezier curve with a shape returns the first of the curve's drawn points past the edge, so connectors made with `arc_bend` start and end up to one point spacing (about 0.01 units) off the edge. Consider solving for the crossing exactly (e.g., with `uniroot()` between the two points). Done 2026-12-08: bisection on `inside()` along each curve's own parameter (`curve_crossings()` in `R/intersections.R`), exact to 1e-10 (about 1e-8 for polygons, the tolerance of `point_in_polygon()`). On the way: Bézier curves failed with every shape (they have no `@polygon`), arcs and Béziers gained `ob_polygon` methods, and Bézier connectors (`from_offset`, `to_offset`) now end on the edges. Not done: a wedge's sides; arcs and Béziers with paths, other Béziers, or `ob_function()`.
- [x] Objects report a `redefault()` preset as their class: `S7::S7_class(ob_ellipse())` is `ob_observed`, `S7::S7_class(ob_arc())` is `ob_wedge`, and `S7::S7_class(ob_circle())` is `ob_latent` (found 2026-12-06). The values are right, because code that rebuilds an object with `S7::S7_class(x)` (`[`, `[<-`, `ob_array()`) passes every property, but a property left to its default would get the preset's (e.g., `m1 = 15`). Find why (S7 may look up the class from the constructor, which `redefault()` copies with its attributes) and make presets keep their parent's class identity. Done 2026-12-06: `strip_class_srcrefs()` (`R/zzz.R`), which runs at load when the package has source references (e.g., under `devtools::load_all()`), pointed each class's constructor at every class object in the namespace in turn, presets included, so the last alphabetically won. It now skips presets, and updates S7's class reference in place; tests in `test-sem.R`.
- [ ] Add visual regression tests (vdiffr) for one plot of each shape, so that changes to geoms are caught.

## 5. Path diagrams from lavaan models

- [x] Create path diagrams from lavaan objects: from a fitted model (or model syntax or a parameter table), make the nodes (`ob_observed()`, `ob_latent()`, `ob_error()`), paths, variances, and covariances, laid out and labeled with the estimates, as objects that can still be changed before plotting. Build on `get_depth()` (`R/helpers.R`) and the hand-built lavaan example in `vignettes/articles/automation.qmd` (`fig-lavaan`). Design decided 2026-12-07 in `dev/lavaan-design.md`: `path_diagram()` returns a list of editable objects, laid out in layers, with standardized estimates; first version is single-group, single-level.
  - [x] Layout engine (`path_layout()`, internal, in `R/path_diagram.R`), with tests in `test-path-diagram.R`. Done 2026-12-07; `get_depth()` now shares its input handling (`as_partable()`).
  - [x] `path_diagram()` objects, `ggplot_add()` and `print()` methods, with tests. Done 2026-12-07 (plotting is an `update_ggplot()` method). Changed from the design: error nodes are labeled with their residual variances rather than given variance loops, which ggarrow cannot draw on nodes that small. Fixed on the way: `bind()` and `[` lost `label_sloped`; `NA` placeholder labels drew with warnings.
  - [x] `path_diagram()` returns an S7 object, `ob_path_diagram` (Done 2026-12-08): parts are properties read and changed with `@`, moving a node redraws its connectors, and `@variables` gives each variable's role. Recorded as an exception under CLASS-1.
  - [ ] Known limits to improve: in path models (no latent variables), a path that skips a layer can cross a node between (e.g., `x7 ~ x1 + x4` with `x4 ~ x1`); wide labels (e.g., unstandardized estimates with stars) crowd unless `spacing` is raised; intercepts (`~1`) are not drawn.
  - [x] Help page, and replace the manual `fig-lavaan` code in `automation.qmd`. Done 2026-12-07, with a new article, `vignettes/articles/lavaan-diagrams.qmd`. Writing it led to layout changes: factors in one row ordered by their regressions, arcs over skipped nodes, wider and looser covariances that skip nodes (`theta` in `ob_covariance()`), names (`id`s) in lavaan syntax for every part, and connectors made from style-free nodes so node styles (e.g., `color = NA`) do not hide arrows.
  - [x] `align_labels()`: line up path labels, layer by layer, and keep the alignment through `restyle()` and `place()`. Done 2026-12-07. On 2026-12-08: loadings aligned by default (`path_diagram(align_loadings = TRUE)`), and `position = NULL` removes an alignment. Not yet: aligning variance or covariance labels.
  - [ ] Long-term (added 2026-12-09; not started): an option to show proportions of variance, as `fig-wedge` in `causalpaths.qmd` does by hand: nodes sized by their variance, and pie wedges (or stacked bars) in each node showing the shares of its variance explained by each source, colored to match the source. Decide which proportions are shown (R-squared, or the share from each predictor, which needs a decomposition when predictors correlate), how sources get colors, and whether node sizes follow variances.

## 6. Major TikZ features (long-term)

Compared on 2026-12-09: TikZ's main features against ggdiagram 0.3.0.9000. TikZ's domain libraries (circuits, mindmaps, calendars, 3-D, animations, pgfplots) are left out: ggplot2 already covers plotting, and the others are outside what ggdiagram is for.

**What ggdiagram already has**

| TikZ feature | ggdiagram |
|---|---|
| Nodes with shapes | circles, ellipses and superellipses, rectangles (rounded), regular polygons, Reuleaux polygons, polygons, wedges, circular segments, intercepts, SEM presets |
| Anchors | compass points (`@north`, ...), `@point_at()`, `@normal_at()`, bounding boxes |
| Relative placement (positioning) | `place()` with `where` and `sep`, `ob_array()` |
| Paths | segments, polylines (`ob_path()`), Bézier curves, arcs, lines, function curves (`ob_function()`), rounded corners (`vertex_radius`) |
| Edges between nodes (`to`, `bend`, `loop`) | `connect()` (with `arc_bend`, offsets, resect), `ob_covariance()`, `ob_variance()` |
| Arrow tips | ggarrow heads, fins, and mid arrows; gradients along arrows; `set_default_arrowhead()` |
| Labels on paths (`pos`, `sloped`) | `position`, `label_sloped`, text set along curves |
| Coordinate calculations (calc) | point arithmetic, polar coordinates, `midpoint()`, `projection()`, `perpendicular_point()`, the `%\|-%` and `%-\|%` operators (TikZ's `\|-` and `-\|`), `distance()` |
| Intersections | `intersection()` for most pairs of shapes |
| Decorations | braces (`ob_brace()`), hatch marks (`@hatch()`), ggarrow distortions (e.g., sine waves) |
| Styles | `ob_style()`, `redefault()` presets, `restyle()` for path diagrams |
| Transformations | `nudge()`, `rotate()`, `rescale()` |
| Text | markdown labels (ggtext), LaTeX (`ob_latex()`) |
| Loops (`foreach`) | vectorized objects, `map_ob()`, `bind()` |
| Layered layouts | `path_diagram()` (lavaan models only) |

**Gaps, as roadmap items**

Ordered by value for the diagrams ggdiagram is used for (path diagrams, flowcharts, teaching figures) and by fit with its design.

*Tier 1: common in diagrams, and fit the existing design*

- [x] **Fit** (TikZ `fit` library): a rectangle, rounded rectangle, or ellipse drawn around a set of objects, with padding (e.g., to group the indicators of a factor, or the steps of a stage in a flowchart). Bounding boxes already exist, so this is mostly a constructor. Done 2026-12-09: a `fit` argument (and `fit_sep` padding, default 0.25) on `ob_rectangle()`, `ob_ellipse()` (superellipses too), and `ob_circle()`. A label outside the fitted shape is placed with `place()`; labels beside nodes in general are a separate item below.
- [x] **Two-dimensional arrays** (TikZ `matrix`): `ob_array(k = c(rows, columns))`, with ids `"r{i}c{j}"` and `x[i, j]` (2026-12-09). Not done: rows and columns sized to their largest node (cells are copies of one shape, so all are the same size), and a choice of the direction in which rows advance (they always start 90 degrees clockwise from `where`).
- [x] **`+` on points drops `id`**: `ob_point(1:3, 1, id = c("a", "b", "c")) + ob_point(1, 1)` has no ids, so `nudge()` of points loses them (found 2026-12-09). Other shapes keep their ids. Done 2026-12-09: `point_ids()` (`R/points.R`) keeps the left-hand ids, else the right-hand ones; `rotate()` and `rescale()` of points, which also lost them, keep them too.
- [ ] **More node shapes** (TikZ `shapes` libraries), for flowcharts: cylinders (databases), arrow shapes (single and double), trapezoids, clouds, callouts, and stars (`ob_star()`, section 2; done 2026-12-09). Diamonds are already `ob_ngon(n = 4)`.
- [ ] **Multipart nodes** (TikZ `rectangle split`): a rectangle divided into parts, each with its own text, as in class diagrams and record-style boxes.
- [ ] **Labels with a set width** (TikZ `text width` and `align`): text that wraps to a width, aligned left, center, or right. ggtext's `geom_textbox()` or marquee could provide it; decide together with the marquee item in the backlog.
- [x] **Labels beside nodes** (TikZ `label=` and `pin=`): a label placed at an angle outside a node, optionally with a line to it, without making a separate label by hand. `polar_just` covers part of this. Done 2026-12-10 as `place()` methods for labels beside shapes with a center and polygons; `place()` of a label now also justifies its text away from the object. A new interface (a function, or an argument on constructors) was judged not worth it, and pins are a `connect()` to the label. The label is not attached: moving the node does not move it (see grouped objects, tier 2).
- [ ] **Labels centered on their ink** (TikZ centers on the text's own height and depth; added 2026-12-09): center a label vertically on the glyphs it actually has, so "ajar" (descender), "make" (ascender), and "move" (neither) each sit centered in a node. Now `ggtext::geom_richtext()` centers every string on the same box, from the font's ascent and descent, so text without ascenders or descenders looks low or high. Likely route: measure each label's ink extents (e.g., with `textshaping::shape_text()` or `systemfonts`) for its font, size, and family, and shift it by half the difference between the ink's center and the line box's center, in a custom geom or as a `nudge` at draw time (sizes in points are only known then). To decide: whether it is the default or an option (e.g., `vjust = "ink"`), how rich text with several lines, sub- and superscripts, or math is handled, how it interacts with `polar_just` and labels on paths, and that the box (`fill`, `label.padding`) should stay put or move with the text.
- [x] **Orthogonal connectors** (TikZ `|-` and `-|` paths): `connect(route = )` with `"hv"`, `"vh"`, `"hvh"`, and `"vhv"`, and the `connect_elbow()` preset (2026-12-09).
- [x] **Rounded corners on elbow connectors**: a corner radius for `connect(route = )`, as `vertex_radius` rounds polygons. Done 2026-12-09: `vertex_radius` in plot units (quarter circles, shrunk to fit short legs); a `grid::unit()` is refused, since the route's points are made in plot units.
- [x] **Bézier covariances take a color from the shapes**: `ob_covariance()` without `arc_bend` gets the color of `y` (its control points carry the shapes' styles into `ob_bezier()`), while arcs get `connect()`'s default gradient. Decide which is intended and make them agree. Done 2026-12-09: they now take `connect()`'s default gradient (or the shared color), as arcs do.
- [ ] **Reflection and stretching** (TikZ `xscale`, `yscale`, `xslant`, `yslant`, and `scale=-1`): mirror an object about a line or point, and scale it differently in x and y. `rotate()` and `rescale()` exist; reflection is the most useful missing one. Decide which shapes stay in their class when stretched (a circle stretched is an ellipse).

*Tier 2: valuable, but larger or less common*

- [ ] **Shading** (TikZ `shade`, `left color`, `ball color`): linear and radial gradient fills for shapes. Grid gradients (R 4.1 or later) are already used for arrow gradients.
- [ ] **Patterns** (TikZ `patterns` library): hatched, dotted, and crosshatched fills for shapes, through `grid::pattern()` or ggpattern.
- [ ] **General graph layouts** (TikZ `trees` and `graphdrawing`): lay out any graph (from an edge list, a data frame, or an igraph object) as trees, layers, circles, or by force-directed placement, generalizing the layout engine of `path_diagram()`.
- [ ] **Grouped objects** (TikZ `pic` and `scope`): an object made of several shapes that is moved, rotated, rescaled, and styled as one, with anchors of its own. `ob_shape_list` holds several shapes, but has no anchors or shared style.
- [ ] **Decorations along paths** (TikZ `decorations`): zigzags, coils, and snakes on any path, and markings that place shapes or text at positions along a path, turned with it. ggarrow distortions and `arrow_mid` cover part of this.
- [ ] **Double lines and shadows** (TikZ `double` and `shadows` library): lines drawn as two parallel strokes, and drop shadows under shapes.
- [ ] **Holes in polygons** (TikZ `even odd rule`): polygons with holes, such as rings or frames.

*Tier 3: niche, or better left to other tools*

- [ ] **Clipping and layers** (TikZ `clip` and `pgfonlayer`): clip objects to a shape, and draw objects on background or foreground layers regardless of the order they are added. ggplot2 layer order covers most uses.
- [ ] **Magnified insets** (TikZ `spy` library).
- Not planned: 3-D drawing, animations, and TikZ's domain libraries (circuits, mindmaps, calendars, chains), unless a use case appears.

## Ideas / backlog

- [ ] Long-term goal (added 2026-12-09): give ggdiagram most of the major features of TikZ. The survey of TikZ's features against ggdiagram's was done on 2026-12-09; the gaps are roadmap items in section 6.
- [ ] Let `ob_label()` draw with marquee (`marquee::geom_marquee()`) instead of ggtext (`ggtext::geom_richtext()`), as an option (added 2026-12-09; not started). Decide how it is chosen (an argument, a style property, or a package option), which label properties map to marquee's (e.g., `label.padding`, `label.r`, `fill`, `angle`, and text along curves), and whether markdown that works in ggtext renders the same.
- Rounded corners (`vertex_radius`) for `ob_ellipse`-like shapes is not needed: superellipses (`m1`) already cover it.
- More polygon variants and separate arrow-shape objects are not needed: `ob_ngon`, `ob_reuleaux`, `ob_polygon`, and `connect()` with ggarrow arrowheads cover them.

## Done

### 0.3.0 (2026-11-16)

See NEWS.md.
