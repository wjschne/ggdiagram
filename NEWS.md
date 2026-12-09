# ggdiagram (development version)

* ggdiagram objects and plots serialize much faster and smaller (e.g., in knitr/Quarto chunks with `cache: true`). When the package is installed with source references kept, S7 classes no longer embed the whole package source, and plot layers no longer capture the internal calling frames. A labeled shape plot dropped from about 250 MB to about 2 MB.
* Error messages now use cli. They name the function you called (e.g., `inside()` or `ob_array()`) rather than an internal helper or method, and they show the values that were wrong (e.g., the unknown position name, the `id` that matched no object, or the lengths that differ). Code that matches error text with `expect_error()` or `grepl()` may need updating, because the wording changed.

## Breaking changes

* `rescale()` with an `origin` other than (0, 0) now keeps that origin fixed, as scaling from a point should: `rescale(ob_point(3, 4), 2, origin = ob_point(1, 2))` gives (5, 6). It gave (4, 4), the offset from `origin` scaled but not moved back, so shapes rescaled from a point ended up shifted by minus that point. This applies to points and every shape `rescale()` takes. Code that rescaled from a non-zero origin and then added the origin back should drop that step.
* Arguments now win over `style` in every object. `ob_segment()` let a style override its arguments (e.g., `ob_segment(color = "red", style = ob_style(color = "blue"))` was blue), while other objects let arguments win. And in all of them, defaults (e.g., `n = 360` in `ob_arc()`, `arrowhead_length = 7` in `connect()`, or values set with `redefault()`, such as the `color = NA` of `ob_wedge()`) counted as arguments, so a style could not change them. Now a value is chosen from, in order: `...`, the arguments you supply, `style`, the defaults, and the styles of the points an object is made from. So `connect(arc_bend = 0.5, style = ob_style(arrowhead_length = 12))`, `ob_arc(style = ob_style(n = 50))`, and `ob_wedge(style = ob_style(color = "red"))` now use the style. To keep a value whatever the style, supply it as an argument.
* `ob_variance()` and `ob_covariance()` gain a `style` argument (a style passed in `...` was used before, but their defaults overrode it).
* Arrowheads on `ob_path()`, `ob_bezier()`, and `ob_arc()` now default to `arrowhead_length = 7`, the default of `ob_segment()` and `connect()`. They used ggarrow's default of 4, so the same arrow drawn with `ob_arc()` and with `connect(arc_bend = ...)` had different heads. Plots with these arrows have larger heads; set `arrowhead_length = 4` (or put it in a style) for the old size.
* `ob_covariance()` takes `arrowhead_length = 7` instead of `length_head = 7` and `length_fins = 7`, like `ob_variance()` and `connect()`. The arrows look the same. `length_head` and `length_fins` still work when named, and override `arrowhead_length` for each end.
* `height` in the `@hatch()` function of `ob_segment()` was half the length of each mark (marks ran `height` above and below the segment), while for `ob_arc()` it was the whole length. It is now the whole length for both, and the segment default changes from 0.05 to 0.1, so default marks look the same. Segment hatch marks given a `height` are half as long as before; double `height` for the old size.
* The `midpoint()` of `ob_bezier()` read `position` as the curve's parameter `t`, so `midpoint(bz, 0.25)` was not a quarter of the way along the curve where the curve bends unevenly (e.g., (0.5, 0.75) instead of (0.389, 0.627) on the arch through (0, 0), (1, 2), (2, 0)). It now measures along the curve's length, as `midpoint()` of paths, segments, and arcs and label `position` already did. Points placed with `midpoint()` or `@set_label_x(position = )` and `@set_label_y(position = )` on Bézier curves move, except at positions 0 and 1 (and 0.5 on symmetric curves).
* `ob_label()` read a number given as `polar_just` as radians, so `polar_just = 90` pointed the label at about 116 degrees, not straight up. It now reads degrees, as `ob_style(polar_just = )` and other angle arguments already did. Labels given `polar_just` as a number move; give `radian(x)` for the old placement.
* Sloped labels on `ob_arc()` and `ob_bezier()` (text set along the curve) ignored `position` and always sat at the middle. They now sit at `position` along the curve, as labels on paths already did, so plots that give such a label a `position` other than 0.5 change.
* A label on `ob_bezier()` (including Bézier connectors made by `connect()`) now stores its real center when the curve is made, as labels on segments and arcs do. Before, `@label@center` was a placeholder (0, 0), the center was worked out only when the curve was drawn, and a `center` given to the label was ignored unless `position` was `NA`. A label with no `center` is drawn where it was; one with a `center` is now drawn there. Changing `@label@position` after the curve is made no longer moves the label; give `position` to `ob_label()`, or use `@set_label_x()` or `@set_label_y()`, which now start from the label's own center when given no values.
* The `point_at_x()` and `point_at_y()` functions of `ob_bezier()` now always return one `ob_point` with every crossing (curve by curve, then for each value, in order along each curve), as `intersection()` does. Before, they returned `NULL` when nothing crossed, an `ob_point` when every curve crossed once, and otherwise a list of `ob_point`s with no entry for curves that did not cross, so the entries could not be matched to curves. Test for no crossing with `p@length == 0` instead of `is.null(p)`, and use `bz[i]@point_at_x(x)` for the crossings of one curve. The crossings are now solved exactly; before, they were points of the drawn curve, up to about 0.004 units off. Several values (e.g., `point_at_x(c(0.5, 1))`) returned `NULL` before; each is now used.

## New features

* `rescale()` takes arcs, including wedges and circular segments (it had no method for them). The center and radius are scaled, the angles are kept, and a label moves with the arc.
* `[` subsets an `ob_shape_list()` by position or by `id`, as it does other objects. An `id` can name one shape inside an object that holds several (e.g., `dg@paths["dem65 ~ ind60"]` for one path of a `path_diagram()` whose paths are an `ob_shape_list` because some are arcs). The result is one object when every piece has the same class (e.g., an `ob_segment` of the chosen segments), and an `ob_shape_list` otherwise. Before, `[` on a shape list was the base list method: an `id` returned `list(NULL)`, and positions returned a plain list.
* `ob_covariance()` gains `theta`, the angle between the line joining the two objects and the direction in which the curve leaves them (default 45 degrees, as before). Larger angles give rounder curves that meet the objects farther from the line, so several covariances on one object need not share an endpoint.
* New `path_diagram()` makes a path diagram of a lavaan model (a fit, model syntax, or a parameter table) as ordinary ggdiagram objects: observed and latent nodes (from `ob_observed()` and `ob_latent()`), paths for loadings and regressions, and variances and covariances, labeled with standardized estimates by default. Variables are laid out in layers, with each latent variable over the indicators that load on it most, and regressions among latent variables ordering their row (predictors first), with arcs over variables in between. It returns an `ob_path_diagram`, an S7 object whose parts are ordinary ggdiagram objects, so anything can be read and changed with `@` (e.g., `dg@latent["speed"]@fill <- "gray90"`) before it is added to a plot with `ggdiagram() + path_diagram(fit)`; moving a node redraws what is attached to it. Options set the direction of the layers, which estimates to show, significance stars, residuals as error nodes, node labels, and the functions that make each part. Model syntax can be drawn without fitting: without coefficients, the paths have no labels, and with coefficients from -1 to 1 on every loading, regression, and covariance, the model is taken as standardized and completed with `simstandard::model_complete()`, which adds the residual variances. Models with several groups or levels, composites, or feedback loops are not supported yet. A new article, "Path Diagrams from lavaan Models", shows how to use it.
* `place()` moves a variable in a `path_diagram()` beside another variable or any shape (e.g., `place(dg, "x2", from = "visual", where = "left", sep = 2)`), and redraws its paths, variance, covariances, and error node; its variance turns away from the variables it is connected to.
* New `align_labels()` lines up the labels of chosen paths in a `path_diagram()` (e.g., `align_labels(dg, "loadings")`), sliding each along its own path, straight or curved, so that paths between the same two layers have their labels at the same height (or the same `x` when the layers run side by side). `position` sets where along the paths they go, and `value` sets the coordinate. The alignment is kept when `restyle()` or `place()` redraws a path, and `position = NULL` removes it. `path_diagram()` aligns the labels of loadings by default (`align_loadings = TRUE`). Before, `@set_label_y()` could do this only for diagrams whose paths were all segments, used one height for all of them, and was undone by `restyle()` and `place()`.
* New `restyle()` rebuilds chosen parts of a `path_diagram()` with new settings (e.g., `restyle(dg, "latent variances", looseness = 2)`), keeping their labels and placement and leaving other parts as they are. Parts are chosen by their `id`s in lavaan syntax, by keywords such as `"loadings"`, `"latent variances"`, or `"covariances"`, or with tidyselect helpers such as `starts_with("speed =~")`.
* Constructors (and `ob_style()`, `connect()`, and other functions that pass `...` to a style) now warn about argument names they do not know, instead of ignoring them silently. For example, `ob_rectangle(radius = unit(5, "mm"))` warns that `radius` was ignored (the argument is `vertex_radius`). This found mistakes in the articles: the rounded corners in the rectangles and polygons articles, and an `ob_intercept()` and an `ob_covariance()` in the causal paths article, had been given arguments that were ignored. Extra columns in data given to `data2shape()` are still dropped without a warning, and `as.geom()` still takes ggplot2 geom parameters.
* New SEM node presets for path diagrams: `ob_observed()` (a superellipse with `m1 = 15`, a 2-by-2 rounded square), `ob_latent()` (a circle with `radius = sqrt(.5 + sqrt(5) / 2) * sqrt(4 / pi)`, about 1.44, whose area is about the golden ratio times the observed node's), and `ob_error()` (a circle with `radius = 0.5`). They are `ob_ellipse()` and `ob_circle()` with other defaults, so every argument can still be changed, and `connect()`, `ob_variance()`, and `ob_covariance()` work with them as with any ellipse or circle. They set only the shapes, not label styles.
* New `ob_function()` draws the curve of a function, y = f(x), over a domain (`xlim`), as an object rather than a `stat_function()` layer. `origin` says where the function's point (0, 0) goes in the plot, `x_scale` and `y_scale` stretch the curve, and `angle` turns it, so a normal density can be drawn at any size and place in a plot with equal axes, without changing the plot's scales or aspect ratio. It is vectorized (a list of functions, with their own domains), is drawn as an `ob_path` (`@path`), so it takes the same styles, arrowheads, and labels set along the curve, and is drawn in pieces where the function is not finite (e.g., 1/x at 0). `height` sets `y_scale` so that the curve's farthest point from its axis is that many units away (e.g., `height = 4` for a density 4 units high, whatever its standard deviation). `@point_at(x)` gives the point of the curve at the function's `x` (e.g., the peak of a density at its mean), `@point_at_x()` and `@point_at_y()` find where the curve crosses vertical and horizontal lines in the plot (solved exactly, returning one `ob_point` as `intersection()` does), and `@tangent_at()` and `@normal_at()` give the tangent line and a point perpendicular to the curve. `@area(from, to, baseline = 0)` makes an `ob_polygon` of the region between the curve and its baseline, for shading under a curve (e.g., the tail of a density). `nudge()`, `rotate()`, and `rescale()` move, turn, and stretch the curve, `midpoint()` measures along its length, `intersection()` solves where it crosses lines, segments, circles, ellipses, rectangles, and polygons (along the function, not between drawn points), and `connect()` joins it at its point nearest the other object. Functions that do not take a vector of values are wrapped with `Vectorize()`, with a message. `bind()` and `[` work as for other shapes.
* New `ob_brace()` draws curly braces between two points, for grouping objects (e.g., the indicators of a latent variable) or marking a span. `depth` sets how far the tip sticks out (negative values point it the other way), `position` slides the tip along the brace (default 0.5, the middle), `curvature` sets the proportion of the shorter side of the tip that is curved rather than straight (from 1, all curls, to 0, a square brace), `radius` fixes the width of the curls instead (half of `depth` makes quarter circles), `pointed = FALSE` removes the tip (making a bracket), `offset` moves the brace perpendicular to the line between its end points (toward the tip if positive, away if negative), and a label goes beyond the tip. The brace points to the left of the direction from `p1` to `p2`. `connect()` starts or ends at the tip, and `nudge()`, `rotate()`, `rescale()`, `bind()`, and `[` work as for other shapes.
* `ob_array()` works with `ob_ngon()`, `ob_reuleaux()`, `ob_polygon()`, and `ob_label()`. Polygons are spaced by their bounding boxes and moved with their labels; labels are spaced by `sep` between their centers, and take new text with `label`.
* `ob_reuleaux()` gains `x` and `y`, which override the coordinates of `center`, as in the other shapes.
* `ob_path()`, `ob_bezier()`, and `ob_arc()` gain `distort` (a ggarrow distortion, e.g., `"sinewave"`), and `ob_bezier()` and `ob_arc()` gain `force_arrow`, which `ob_segment()` already had. They were silently ignored before. Because `connect()`, `ob_variance()`, and `ob_covariance()` pass their dots on, `connect(arc_bend = ..., distort = "sinewave")` and connectors with `from_offset` or `to_offset` now draw the distortion too.

## Bug fixes

* Labels now move with their shapes. After `nudge()`, `rotate()`, or `rescale()`, labels on circles, ellipses, rectangles, `ob_ngon()`, `ob_reuleaux()`, arcs, and segments, and after `rotate()` or `rescale()` labels on polygons, were drawn where they had been, because these shapes store their label's position when they are made. A sloped segment label also turns with its segment. `nudge()` of a segment (and adding or subtracting a point) dropped its label, `id`, and other properties; it keeps them now.
* `rotate()` of an arc (or wedge or circular segment) about a point other than its center moved the center but did not turn the start and end angles, so the arc pointed the wrong way. It now turns as a whole.
* `intersection()` of an arc or Bézier curve with a circle, ellipse, rectangle, n-gon, or Reuleaux polygon returned the first of the curve's drawn points past the edge, up to one point spacing (about 0.01 units for an arc of radius 1) off it, so connectors made with `arc_bend` started and ended off the edges. The crossing is now solved along the curve and lies on the edge (to within 1e-10, or about 1e-8 for polygons and n-gons, whose `inside()` allows that much). Bézier curves failed with any of these shapes ("Property not found"); they now work, either way round, and arcs and Bézier curves now also intersect `ob_polygon()`. Connectors made with `from_offset` or `to_offset` now end on the edges of the shapes they join, instead of at the first drawn point outside them. For a wedge, only its arc is intersected, not its sides.
* `ob_path()` with an empty label (`""`) for some paths failed to draw ("undefined columns selected"), and an `NA` label (e.g., from `bind()` of labeled and unlabeled paths) drew with a warning about missing values. Paths without label text are now drawn without a label.
* A label set along an arc, Bézier curve, or path (`label_sloped = TRUE`) drew a second copy of the whole curve under it, without resection or arrowheads, because geomtextpath 0.2.1 draws the path even when asked for text only. It showed as a doubled line, most plainly where a `path_diagram()` regression arcs over a variable, past the gap `resect` leaves at each end. The label layer now hides its path.
* Arcs lost their `id` when subset with `[` or combined with `bind()` (e.g., `ob_arc(id = c("a", "b"))["b"]@id` was empty), because the `@tibble` of an arc had no `id` column. Wedges and circular segments kept it. It now has one, as other shapes do.
* `unbind()` of an `ob_shape_list` returns a plain list of its objects, as documented. It returned the `ob_shape_list` itself.
* Replacing part of a segment, path, Bézier curve, or arc with `[<-` (e.g., `s["q"] <- new_segment`) failed, because it assumed a shape with a `@center`. Connectors are now replaced one by one, keeping their labels.
* When some objects had a named linetype (e.g., `"dashed"`) and others none, drawing them failed, because the default linetype (the number 1) could not go in a column of names. The default is now given by name (`"solid"`).
* `bind()` and `[` reset `label_sloped` on segments, paths, Bézier curves, and arcs to the constructor's default, because it was not stored with the rest of each object's data. So the labels of bound variances (made with `label_sloped = FALSE`) followed the curve, upside down below a node. They now keep each object's value.
* Binding labeled and unlabeled segments (or other shapes) and plotting them gave a ggplot2 warning about removed rows, because the unlabeled ones had `NA` labels. Those are no longer drawn. An `ob_label` that holds only such placeholders also no longer warns about missing `label.margin` and `label.padding` columns.
* When the package was loaded with source references (e.g., with `devtools::load_all()` or installed with `--with-keep.source`), objects reported a preset made with `redefault()` as their class: `S7::S7_class(ob_circle())` was the `ob_latent()` function, `S7::S7_class(ob_ellipse())` was `ob_observed()`, and arcs were `ob_wedge()`. Values were right, but rebuilding an object from its class used the preset's defaults. Objects now report their own class. Normal installs were not affected.
* A label centered on an arc (e.g., `ob_label(center = ob_arc(end = 90))`, which labels the angle) was meant to be justified toward the arc's center, but the justification was passed to the style under a misspelled name (`polar2just`) and ignored. It is now applied, so such labels sit inside the arc instead of centered on it. Found by the new warning for unknown arguments.
* A `ggplot2::margin()` set as a default with `redefault()` (e.g., `redefault(ob_label, label.padding = margin(3, 2, 0, 2))`) made every label from the new function fail with "`@label.padding` must be <list>, not <double>", although the same margin passed to `ob_label()` worked. Under ggplot2 4.0, a margin is a unit rather than a list, and the empty value left in its place was a number. Defaults of `label.padding`, `label.margin`, and the other list styles (`gradient`, `arrow_head`, `arrow_fins`, `arrow_mid`) now work, so the `fig-path` and `fig-wedge` figures in the causal paths article build again.
* A label with `position = NA` and no `center` now goes at the middle of every shape, as it already did on paths. Before, it was not drawn on segments and unsloped arcs (its center was `NA`), and it was drawn at (0, 0) on unsloped Bézier curves.
* `ob_array()` of an `ob_point()` dropped the point's style (e.g., `ob_array(ob_point(0, 0, color = "red"), k = 3)` made points with no color), because the style was passed where `y` goes. The copies now keep the style, and an argument such as `color = "blue"` overrides it.
* A plain number given as `vertex_radius` made polygons, regular polygons, Reuleaux polygons, and rectangles disappear, because ggforce reads a number as a fraction of the panel width (e.g., `vertex_radius = 0.1` rounded off 10% of the plot, which erased any smaller shape). Only `grid::unit()` values worked. A number is now in plot units, like the radius of a circle, so `ob_polygon(tri, vertex_radius = 0.15)` rounds corners by 0.15 units; this is exact when the axes have the same scale (e.g., `coord_equal()`, the default of `ggdiagram()`). Units such as `grid::unit(3, "mm")` work as before. A radius larger than the shape still erases it.
* `str()` of a `degree()` angle showed its value in turns (e.g., `0.125` for 45 degrees), including inside shapes (an arc's `@end` of 90 degrees showed as `0.25`). It now shows `"45°"`, as `radian()` and `turn()` angles already showed their own units.
* Labels drawn along a curve (on paths, and on Bézier curves and arcs with `label_sloped = TRUE`) ignored `label.color`, `text.color`, and `label.size`, because geomtextpath names them `boxcolour`, `textcolour`, and `boxlinewidth`. They are now used, as they are for other labels. Unset, they draw as before.

* `ob_line()` ignored some arguments and silently made the line y = 0: `slope` without `intercept` (e.g., `ob_line(slope = 1)`), more than one `xintercept` (e.g., `ob_line(xintercept = c(1, 2))`), and a partial set of `a`, `b`, and `c`. Now `slope` alone makes a line through the origin, `slope` with `xintercept` makes a line through (`xintercept`, 0) (vertical if the slope is infinite), every `xintercept` is used, and a partial set of `a`, `b`, and `c` is an error.

* `circle_from_3_points()` made three identical circles, instead of one, when the three points were given as one `ob_point` (e.g., `circle_from_3_points(ob_point(c(0, 1, 1), c(3, 1, 7)))`).
* `str()` failed on any list that held a ggdiagram object (e.g., `str(list(ob_circle()))`, or the arrowheads of a connector), because the `str()` methods did not take the extra arguments `str()` passes on. They now do.
* `equation()` of lines and segments wrote coefficients of 1 and terms of 0, and could write zero as "-0": the line y = x was "y = 1x - 0" (general form "-1x + 1y - 0 = 0"), and y = 4 in general form was "-0x + 1y - 4 = 0". They are now "y = x", "-x + y = 0", and "y - 4 = 0", in all three forms and in both markdown and LaTeX. Code that compares equation text may need updating.
* `inside()` could call a point on a polygon's edge "inside" (1) instead of "on the edge" (0), because its edge test needed two products of floating-point numbers to be exactly equal. It now allows for rounding.
* The `point_at()` of a regular polygon (`ob_ngon()`) returned the center for an `NA` angle. It now returns an `NA` point, as circles, ellipses, and rectangles do.
* Hatch marks on arcs (`@hatch()` with `k > 1`) were spaced 2 * pi times farther apart than `sep`, because `sep / radius` (radians) was read as turns. They are now `sep` apart along the arc.
* `ob_rectangle()` ignored an edge anchor (`north`, `south`, `east`, or `west`) unless both `width` and `height` were given, making a rectangle at the origin instead. An anchor alone, or with only one of `width` and `height`, now places the rectangle there (sizes default to 1). Also, `west` and `east` with a `height` put the rectangle `height / 2` too low (e.g., `ob_rectangle(east = ob_point(4, 0), width = 4, height = 2)` was centered at y = -2, not 0).
* The `point_at()` of a rectangle dropped points for `NA` angles, so fewer points came back than angles went in. It now returns an `NA` point, as circles and ellipses do.
* `==` for circles compared each circle's radius with itself, so circles with the same center and different radii were equal. It now compares the radii of both circles.
* `bind()` put every Reuleaux polygon at the origin, because `ob_reuleaux()` did not take `x` and `y`.
* When shapes with and without a style were bound into one object (e.g., `bind(c(ob_path(p1, color = "red"), ob_path(p2)))`), the shapes without a style got no color or linewidth from `ob_path()`, `ob_polygon()`, `ob_ngon()`, `ob_reuleaux()`, and `ob_intercept()`, so outlines were not drawn and paths disappeared. They now get the geom's defaults, as circles, rectangles, and the other shapes already did.
* `bind()` on a class it does not support gave the error "could not find function `.fn`". It now names the class (e.g., `ob_intercept`, whose binding is not yet supported).
* `force_arrow` in `ob_path()` was stored but never reached the geom, and a value set in a `style` was ignored. Both work now.

* `ob_line()` checked a `slope` or `intercept` given with `a`, `b`, and `c` against `-b / a` and `-c / a` instead of `-a / b` and `-c / b`, so consistent values were rejected (e.g., `ob_line(a = 1, b = 2, c = -4, slope = -0.5)`) and inconsistent ones were accepted. It also raised an error only when every value was inconsistent. It now checks each line, with a small tolerance for rounding.
* `get_depth()` ignored `max_depth` and always stopped at a depth of 20. It now uses the value given.
* The error for a path group with fewer than 2 points gave the wrong number of points (always 1).
* Errors from `ob_bezier()` label functions said "ob_segment", and errors from `inside()` with an `ob_reuleaux` said "ob_ngon".

## Documentation and internal changes

* Every class help page has a section on getting and setting properties: the arguments can be read and set with `@`, and the additional (computed) properties can only be read. The exceptions are marked: arguments that cannot be changed after the object is made (e.g., the compass points of `ob_rectangle()`, or the `slope` of `ob_line()`) and computed properties that can be set (e.g., `@radius` of `ob_intercept()`).
* `ob_segment()` and `ob_label()` default `x` and `y` to `numeric(0)`, as the other shapes do, and `label_sloped` follows `label` in `connect()`. Results do not change.
* Every exported help page now has examples, including `connect()`, `place()`, `ob_array()`, `ob_segment()`, `ob_line()`, `ob_polygon()`, `ob_label()`, `ob_style()`, `intersection()`, `projection()`, `rotate()`, and `rescale()` (25 pages in all).
* The help page of `circle_from_3_points()` says it returns an `ob_circle` (it said `ob_point`), explains how `p1`, `p2`, and `p3` work together, and has an example with the 3 points in one `ob_point`.
* The `connect()` methods are now in `R/connect.R`, and each is written with only the work it does (finding where the connector starts and ends), so that they no longer repeat all of the generic's arguments. Connectors are unchanged.
* The `centerpoint` class (the parent of shapes with a center) and its methods moved from `R/labels.R` and `R/ellipses.R` to `R/centerpoint.R`.
* The help pages of `ob_path()` and `ob_bezier()` say that `fill` is stored but not drawn (ggarrow arrows have no fill); in `ob_arc()`, `fill` colors wedges and circular segments.

## Dependency changes

* Now requires cli >= 3.6.0.

# ggdiagram 0.3.0 _2026-11-16_

* Updates for compatibility with S7 > 0.2.2 (@t-kalinowski, #9).

## Breaking changes

* `ob_segment` now defaults to black when no color is specified (or inherited) unless `color = NA` is set explicitly. Objects derived from segments, such as `@midpoint()`, therefore carry `color = "black"`.
* The `connect` color now comes from the `from` object. Previously the `to` object's color overrode it.
* `ob_path@segment` no longer carries arrowheads or fins, and each segment keeps the style of its own path.

## New features

* Color gradients for arrows. `ob_segment`, `ob_path`, `ob_bezier`, and `ob_arc` gain a `gradient` property: a vector of 2 or more colors (or a list of such vectors, one per object) that makes a smooth gradient from the arrow's fins to its head. Gradients are drawn as grid gradient fills, so they require a graphics device that supports them (e.g., ragg, svg, or pdf). For paths, beziers, and arcs, the gradient follows a straight line from start to end, not the curve.
* New functions `geom_arrow_segment_gradient()` and `geom_arrow_gradient()` apply the gradients in ordinary ggplot2 code (ggarrow does not accept gradient colors). The approach was inspired by `ggforce::geom_link()` and its color gradients along segments, by Thomas Lin Pedersen, the author of ggforce.
* Gradients are interpolated in the OKLab color space by default, which avoids the dull midpoints of RGB interpolation (e.g., blue to yellow no longer passes through gray). The gradient is sampled at many closely spaced stops, following the approach in Matt DesLauriers' post [Perceptually Smooth Multi-Color Linear Gradients](https://observablehq.com/@mattdesl/perceptually-smooth-multi-color-linear-gradients). Use the `space` argument of the gradient geoms, or `options(ggdiagram.gradient_space = ...)`, to choose `"oklab"`, `"oklch"`, `"lab"`, `"lch"`, or `"rgb"`.
* `connect` now uses a color gradient by default when the `from` and `to` objects have different colors. An object's color is its `color`, or its `fill` if `color` is `NA`, or black if both are `NA`. If the two colors are identical, no gradient is used and the connector has that color. Specifying `color`, `gradient`, or a style with a color overrides this behavior.
* `ob_style` and `ob_segment` gain `distort` (a ggarrow distortion, e.g., `"sinewave"`) and `force_arrow` (draw the arrowhead even if the segment is too short). `ob_path` gains `force_arrow`.

## Bug fixes

* `ob_latex()` now calls `xelatex` correctly when TinyTeX is not installed (the old `system2()` call was malformed). It also runs in non-stop mode so a LaTeX error can't hang the R session.
* Fixed bug in `round_probability` so that `NA` does not throw an error when digits are specified.

## Documentation and internal changes

* New "Color gradients" sections in the segments, paths, Bézier, and arc/wedge articles.
* Reorganized source files: generics moved to `R/generics.R` and helper functions to `R/helpers.R`.
* Added copyright holder (`cph`) role to the maintainer in `DESCRIPTION`.
* Code linted with jarl (e.g., `||` instead of `|` in scalar conditions, leading zeros on decimals).

## Dependency changes

* Now requires ggarrow >= 0.2.0 and farver >= 2.1.0 (needed for gradients).
* Minimum R version is now 4.4.0 (ggdiagram now uses base R's `%||%`).
* stats is now declared in Imports. Removed unused Suggests (marquee, rmarkdown, svglite); added snakecase (used in articles).

# ggdiagram 0.2.0 _2026-05-04_

* Better documentation of objects (used Posit Assistant to identify undocumented properties).
* More complete set of tests (used Posit Assistant to generate many of them)
* `ob_angle` objects (i.e., `degree`, `radian`, and `turn`) gain an `@upright` slot useful for preventing angled text from being upside down.
* `ob_reuleaux` and `ob_ngon` gain additional function slots similar to those of `ob_circle`.
* `ob_segment`, `ob_bezier`, and `connect` can set label positions with equal x and y coordinates via the `@set_label_x` and `@set_label_y` property functions.
* Added `map2_ob` function to map over 2 ggdiagram objects
* Added `rescale` function to resize ggdiagram objects
* Made `ob_intercept` a special case of `ob_ngon`.
* Breaking change: Renamed all instances of `@segments` to `@segment` for the sake of consistency.

# ggdiagram 0.1.3 _2025-10-15_

* [6](https://github.com/wjschne/ggdiagram/issues/6) ggforce 0.5.0 or higher is now required

# ggdiagram 0.1.2 _2025-09-15_

* Fix print method for `class_color`
* Fix bug in polygon slot for `ob_ellipse`

# ggdiagram 0.1.1 _2025-09-14_

* ggplot2 4.0.0 broke ggdiagram 0.1.0. New version requires ggplot2 4.0.0 or higher. 
* Fix print method for `class_color`
* Fix `@tangent_at` for ellipses when given a point



# ggdiagram 0.1.0 _2025-08-18_

* Initial CRAN submission.
