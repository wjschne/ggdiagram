# ggdiagram Conventions

The rules ggdiagram follows, so that new objects look and behave like the
existing ones. Each rule has an ID (e.g., ARG-3) that commits, NEWS
entries, and reviews can refer to.

This file says what to do. [`ARCHITECTURE.md`](ARCHITECTURE.md) says how
ggdiagram works: the class hierarchy, how an object becomes a layer, how a
style value is chosen, the verbs, and the work done at draw time. A rule here
that depends on one of those facts links to it rather than repeating it, so
that each fact has one home.

**Keeping this document current**

* A change that sets or changes a convention updates this file in the same
  commit. A change to how ggdiagram works (a new abstract class, a new geom
  wrapper, a new draw-time step, a moved file) updates `ARCHITECTURE.md`
  instead.
* Rules marked *Checked* are enforced by `tests/testthat/test-conventions.R`
  (in part, where the marker says which part). Others rely on review. Prefer
  adding a check over adding prose. A check compares the departures it
  finds with the known ones, listed under [Open
  inconsistencies](#open-inconsistencies), so a new departure fails it, and
  so does fixing a known one until it is taken off the list in the test.
  Checks of the source files (CODE-1, CODE-2, ARG-5, DOC-5, DOC-7) are skipped
  where the source is not available, as in `R CMD check`.
* Before each CRAN release, review this file against the code (see
  `dev/priorities.md`).
* Known departures from a rule are listed under [Open
  inconsistencies](#open-inconsistencies) until they are fixed or accepted
  as exceptions.

## New-object checklist

For a new shape (or a new preset of an existing one):

- [ ] If only defaults differ from an existing shape, make it with `redefault()` instead of a new class ([CLASS-7](#classes))
- [ ] S7 class named `ob_<noun>`, `package = "ggdiagram"`, parent from the hierarchy ([CLASS-1](#classes))
- [ ] Properties built from a `<prefix>_props` list with primary, extra (if any), styles, derived, funs, and info parts ([CLASS-2](#classes))
- [ ] Constructor arguments in the standard order, with empty style defaults ([ARG](#arguments))
- [ ] Vectorized: one object holds many shapes ([CLASS-5](#classes))
- [ ] Methods: `str`, `get_tibble`, `get_tibble_defaults`, `[` (only if `shape`'s will not do), `as.geom` (or a `@geom` that calls it), and `place`, `connect`, `ob_array`, `rotate`, `rescale`, and `reflect` where they make sense ([CLASS-6](#classes))
- [ ] Help page: every argument and every property documented, examples that run ([DOC](#documentation))
- [ ] Listed in `_pkgdown.yml` and, if it is a new kind of shape, in an article ([DOC-5](#documentation))
- [ ] Placed under a descriptive heading in its file ([CODE-4](#code))
- [ ] Tests of each property and method ([TEST](#tests)), and the shape added to `test-data-plots.R` ([CLASS-6](#classes))
- [ ] NEWS entry under the right heading ([NEWS](#news))
- [ ] A new file is in `Collate` and in ARCHITECTURE.md's [layer table](ARCHITECTURE.md#layers-of-the-package); a new draw-time step (a grob edited in `makeContent()`, a coord change) has a row in its [draw-time table](ARCHITECTURE.md#draw-time-work)

---

## Classes

**CLASS-1: Shapes are S7 classes named `ob_<noun>`.** *Checked:* every S7
class has `package = "ggdiagram"`, and every exported constructor of a class
with a style is named `ob_<noun>`.
Each class sets `name` and `package = "ggdiagram"`, and inherits from the
abstract classes in `R/a_early.R`: `has_style` (anything with a style and an
`id`), `shape` (anything that can be subset and made unique), `xy` (shapes
defined by points), and `centerpoint` (shapes defined by a center: circles,
ellipses, rectangles, regular polygons, Reuleaux polygons, stars). Every
class that holds shapes, one row each, inherits `shape` (directly or through
`xy` and `centerpoint`), including polygons, paths, Bézier curves, and
labels, which have no center to inherit from; `length()` and `names<-` then
work for all of them. A class defines its own `[` only when `shape`'s, which
rebuilds the object from its table, would lose something (e.g., an arc's
`type`). It has no `unique()` of its own: `shape`'s compares whole rows and
labels. A shape
with a center inherits from `centerpoint`, so that it gets `connect()`,
`place()`, `rotate()`, `ob_variance()`, and `ob_covariance()` without
methods of its own. Other classes are named `class_<noun>` (e.g.,
`class_color`, `class_margin`, `class_arrowhead`).

`ob_path_diagram` is not a shape but a whole diagram, whose properties
are shapes (nodes, paths, variances, and covariances) plus the layout and
the lavaan parameter table. It is named `ob_` because users work with it
as with the shapes (`@` to read and change parts, `+` to plot), and, like
them, it is made by its own constructor, `ob_path_diagram(model, ...)`.
It is not vectorized (CLASS-5) or built from a `<prefix>_props` list
(CLASS-2). Its node properties have setters that redraw the connectors of
a node that moved. `ob_graph` is a whole diagram in the same way, made from
a table of arrows, with the properties `@nodes` and `@edges`. The same
functions change both kinds of diagram (`place()`, `nudge()`, `restyle()`,
and `omit()`), and the `id` of an arrow is `"from -> to"`, or
`"from <-> to"` with two heads. Styles set by hand
with `@` on the connectors of an `ob_graph` or an `ob_path_diagram` (and on
their labels) are kept when they are redrawn.

Functions that choose parts of a diagram (`restyle()`, `omit()`,
`align_labels()`) take ids, keywords, or a tidyselect selection. Connectors
have ids in lavaan syntax (`"visual =~ x1"`) and keywords that name a kind
of connector (`"loadings"`, `"latent variances"`, `"intercepts"` for the
paths from intercept triangles). Nodes have their variable names
(`"visual"`, `"e_x1"`, `"1_x1"`) and the keywords `"latent"`, `"observed"`,
`"error nodes"`, `"intercept nodes"`, and `"nodes"`; only `restyle()` takes
them. Labels are chosen only with keywords that end in `" labels"`
(`"latent labels"`, `"loading labels"`, `"error labels"`, ...), or one
part's label with its id followed by `" label"` (`"visual =~ x1 label"`,
`"visual label"`; lavaan names cannot contain spaces, so this cannot be a
variable's name), and only by `restyle()`; their settings are `ob_label` properties, kept with the
connector's recipe for connector labels. Keywords win over a variable with the same name. A tidyselect
selection chooses among connectors only, because node names are prefixes
of connector ids (`starts_with("x1")` would also match `"x1 ~~ x1"`).
Functions that choose only variables (`place()`, `nudge()`, and
`arrange_indicators()`, which chooses latent variables) take names, the
keywords `"latent"` and `"observed"` (only `"latent"` for
`arrange_indicators()`), or a tidyselect selection among the variables
alone, where that clash cannot happen (`path_select_vars()`). Names given
in order keep it, for arguments with one value for each. All of them also
take a call that gives names or ids (`names(cols)`), including the
relationship selectors (`indicators_of()`, `loadings_of()`, `paths_to()`,
...), which choose by place in the model and take the node keywords
`"latent"`, `"observed"`, `"error nodes"`, and `"nodes"` in place of
names (keywords win here too). These are evaluated with the
diagram in a data mask (`path_selector_mask()`), so they read relations
from `@data` and choose only parts the diagram has; the exported functions
of the same names only explain, with an error, that they work in `id`. A
new selector is added to both, and to the `path_selectors` help page.
*Why:* connectors are rebuilt from recipes, so their settings are kept;
nodes are not rebuilt, so `restyle()` sets their properties as `@` would,
and a keyword for nodes must not be read as one for connectors.

A product of two variables in a model (`x:w`) is drawn as an arrow from its
second variable to the path of its first, by default (`moderators`), because
lavaan keeps the order in which a product is written. The arrow is a
connector with the id of the product's path (`"y ~ x:w"`) and the role
`"moderation"`. It is made after the path that it ends on, and again
whenever that path is (`path_moderating()`). `@data` keeps every parameter,
also those that are not drawn. Decided 2026-12-24.

A connector meets a line at a fraction of its length, given by
`from_position` or `to_position` in `connect()` (as `position` does for
labels, CLASS-5). It is not tied to the line, which can be moved without it.
Decided 2026-12-24.

A path diagram of a model with several groups holds a whole diagram for each
group in `@groups`; its own parts are those of the first group, with every
parameter that any group has. A function that changes a diagram works in each
group through `path_in_groups()`: parts are chosen from the diagram's own
(`path_select()`), and those that a group does not have are skipped there.
Functions that change the look of parts, or remove them, take `group`;
functions that move variables do not, because the groups share one layout.
The facets' variable is always `.group`, which no layer's data has otherwise.
*Why:* each group's numbers come from its own table, so none is copied from
another group. Decided 2026-12-24.

How `ob_path_diagram()` draws residuals is a style object
(`residual_style()`), given to its `residuals` argument as an object or by
the name of a style as it is, as marks are for lines. New choices about
residuals are arguments of `residual_style()`, not of `ob_path_diagram()`.

What a function shows inside the nodes of a diagram (`show_variance()`) is
kept as data (`@shares`) and drawn from the nodes as they are when the
diagram is added to a plot (`path_node_layers()`), so that it follows later
`restyle()` and `place()`. Its layers are marked with `mark_node_part()`, so
that `check_diagram()` does not count them as shapes.

What a function lists beside a diagram (`show_effects()`) is one of its
parts (`@effect_labels`), written and placed again whenever the diagram is
added to a plot, so that it stays clear of nodes moved later. Its text, place,
and style are kept if they were set with `@`. Decided 2026-12-30.

What a function draws under the paths of a diagram (`show_intervals()`) is kept
as data (`@intervals`) and drawn from the paths as they are when the diagram is
added to a plot. Its layers are marked with `mark_band()`, so that
`check_diagram()` does not count them as arrows. All `show_*()` functions remove
what they show with `FALSE`. Decided 2026-12-30.

`ob_group` makes several objects act as one. Like `ob_shape_list` and the
whole diagrams, it is not a `has_style` class: it has no style of its own,
and its style properties read and set those of its members. So the rules for
shape constructors (ARG-1 to ARG-3) do not cover it, and `ob_group(a, b)`
takes its members in `...`, first, as `bind(a, b)` does. A style given to the
constructor is a default for its members (one left as its class makes it,
such as a black line, counts as not set), and a style set with `@` replaces
theirs. It is placed and connected by its `@frame`. A new transformation
needs a method for it. Code that takes apart lists of objects (`bind()`, and
`[` on an `ob_shape_list`) keeps groups whole. Decided 2026-12-22.

A function that arranges ordinary shapes and returns them in an `ob_group`
is named `ob_<noun>` like a class (`ob_parts()`), because its result is used
as a shape is. It needs no class of its own. It makes one object, so its
style arguments take one value or one for each part, and `label`, which
defines the parts, comes first. Decided 2026-12-22.

In the same way, a function that works out the shape of an ordinary object
from other objects (`ob_outline()`) returns that object (an `ob_polygon`), and
needs no class. It takes the objects in `...`, first, so it has no
arguments for each style property: named arguments in `...` are styles. A
diagram followed by names stands for its parts, chosen as `restyle()` chooses
them. Decided 2026-12-24.

**CLASS-2: Properties are assembled from a `<prefix>_props` list.**
Each shape file defines a list (e.g., `cr_props` for circles) with these
parts, in this order, spliced into `properties` with `rlang::list2(!!!...)`:

| Part | Holds |
|---|---|
| `primary` | The geometry the user sets (e.g., `radius`) |
| `extra` | Other arguments that are neither geometry nor style, such as `label` and `label_sloped` (only in shapes that have them; points never do, CLASS-8) |
| `styles` | `ob_style@properties[<prefix>_styles]` (CLASS-3) |
| `derived` | Computed values with getters (e.g., `area`, `bounding_box`, `length`, `polygon`, `style`, `tibble`) |
| `funs` | Functions of the object (CLASS-4) |
| `info` | `aesthetics`, a `class_aesthetics_list` that maps properties to the geom |

Shared parts are separate lists (e.g., `compass_props` for `@east`,
`@north`, and the other compass points).

**CLASS-3: Style properties come from `ob_style`.**
Each shape lists the style properties it takes in a `<prefix>_styles`
character vector and copies their definitions from `ob_style@properties`, so
that a style property has one definition. Its `@style` getter collects those
properties into an `ob_style`, and its setter adds a style to them
(`self@style + value`).

**CLASS-4: Functions of an object are properties that return closures.**
They are called with `@` (e.g., `c1@point_at(45)`). Functions that find
something at a location are named `<thing>_at` (`point_at`, `normal_at`,
`tangent_at`, `angle_at`); functions that make a related shape are named for
the shape (`arc`). Angles are accepted as numbers (degrees) or `ob_angle`
objects and converted with `degree()`. Functions that find where shapes
cross (`intersection()`, and the `point_at_x()` and `point_at_y()` of a
Bézier curve) return one `ob_point` holding every point found, empty
(`ob_point(numeric(0), numeric(0))`) when there is none, never `NULL` or a
list of points.

**CLASS-5: Objects are vectorized.**
One object holds any number of shapes, one row each in `@tibble`.
`@length` gives the number, `[` subsets by position or by `id`, `bind()`
combines objects of one class, and `unbind()` splits them. An
`ob_shape_list` subsets the same way: positions choose its objects, an
`id` chooses a shape inside them, and the result is one object when every
piece has one class, otherwise an `ob_shape_list`. Internal code that walks
a shape list uses `S7::S7_data()` (or `unbind()`) for a plain list, because
`[` on the list itself dispatches to this method. A constructor
recycles its arguments and, when it gets one shape and several labels, makes
one shape per label. A label given with no `center` is placed at its
`position` along the shape (the middle when `position` is `NA`) when the
shape is made, and that center is stored
in `@label@center` (segments, arcs, Bézier curves), so the label can be read
and moved like any other. Later changes to the shape or to `position` do not
move it. A label set later (`x@label <- "a"`) is placed the same way, so a
class with a label uses the shared property `pr_label`, or, if it needs its
own setter, calls `place_new_label()` in it. Text set along a curve (paths, and sloped labels on arcs and
Bézier curves) starts its run at the same `position`. A `position` (in
labels and in `midpoint()`) is a fraction of the shape's length. Exception:
a brace's label goes beyond its tip, and the brace's own `position` (also a
fraction of its length) says where the tip is.

**CLASS-6: Every shape has the standard methods.**
`str()` (through `str_properties()`, with `...` as its last argument, so
that `str()` of a list that holds the object works), `get_tibble()`, `get_tibble_defaults()`
(the geom's defaults, for `@tibble` columns the user left empty, taken
from `default_style_geom_shape()` or `default_style_geom_arrow()` where the
shape uses those geoms), `[`, and
`as.geom()` (or the `has_style` method), with `@geom()` calling `as.geom()`.
It also has `place()`, `connect()`, `ob_array()`, `rotate()`, `rescale()`,
and `reflect()` methods where they make sense, either its own or inherited
(CLASS-1).
A shape with an `ob_array()` method has a `[` method (`shape`'s, or its own,
CLASS-1) of the form `function(x, i, j)` that, when given two indices (`nargs() > 2`), turns
them into positions with `grid_index()`, so that grids made with
`ob_array(k = c(rows, columns))` (whose cells have ids `"r{i}c{j}"`) can be
indexed as `x[i, j]`. Choosing none of the shapes gives an object of the
same class with none, not an error or a default shape: a class's own `[`
returns `empty_shape(x)` when `selects_none(x, i)`, and its `@tibble` getter
ends with `shape_tibble()`. A position past the last shape is an error, which
`slice_styles()` raises. A shape is added to the "Objects with no shapes"
tests in `test-misc.R`.

A layer made for an object ignores the plot's own aesthetics and legends
(`inherit.aes = FALSE`, `show.legend = FALSE`), because the object has its
own data. `make_geom_helper()` sees to it; a layer made another way sets both.
*Checked* in `test-data-plots.R`, which a new shape is added to.

**CLASS-7: A shape that differs only in its defaults is a `redefault()`
preset, not a new class.** `ob_wedge` and `ob_circular_segment` are
`ob_arc` with other `type`, `color`, and `fill` defaults. A preset shares its
parent's help page (`@rdname`) or has a short page of its own that names
the parent.
*Why:* a preset gets every property and method of its parent, and fixes to
the parent reach it.
Functions can have presets too, when the new default is meaningful with no
other arguments: `connect_elbow()` is `connect()` with `route = "hv"`, on
`connect()`'s help page. Choices checked with `rlang::arg_match()` in a
function that has presets give the choices explicitly, because the preset
changes the default.

**CLASS-8: Points are coordinates, with no label of their own.** As in
TikZ, where a coordinate has no text and a node does, `ob_point` takes no
`label` argument and stores no label. A labeled point is a point plus an
`ob_label` centered on it, made with the point's `@label()` function (e.g.,
`p@label("A", polar_just = ob_polar(degree(135), r = 1.5))`); the node role
belongs to `ob_label` and to shapes with a `label` (CLASS-2). Decided
2026-12-21.
*Why:* `ob_label@center` is an `ob_point`, so a label on points would make
each class contain the other (against the `Collate` order, and open to a
label whose center has a label). Points are the most-made objects (anchors,
point arithmetic, `@point_at()`, connector ends), so an extra property
slows every diagram. Every operation that returns points (`+`,
`midpoint()`, `intersection()`, compass points, the points of
`ob_function()`) would need a rule for what happens to the label. A helper
that returns a point and its label together is allowed, as long as it
leaves both classes unchanged.

## Arguments

**ARG-1: Constructor arguments come in a standard order.** *Checked,* for
the exported constructors of classes with a style: `...` comes last, `id`
just before it, and only `x`, `y`, `xend`, and `yend` between `style` and
`id`; the style arguments form one run just before `style` (with `n` and
`angle` allowed among them); `label` comes before them; and `label_sloped`
follows `label`. Not checked: the order within the geometry and within the
style arguments.

1. The geometry, starting with what defines the shape (`center`, `p`, `p1`
   and `p2`, `x` and `y` for points), then its size and orientation
   (`radius`, `a`, `b`, `width`, `height`, `angle`).
2. `label`, then label options (`label_sloped`).
3. Options of the geometry (`n`, `type`, `vertex_radius`).
4. Style properties, in alphabetical order except where related properties
   are grouped (`arrow_head`, `arrow_fins`, `arrowhead_length`, ...).
5. `style`.
6. `x`, `y` (and `xend`, `yend`), which override the coordinates of the
   center or end points.
7. `id`.
8. `...`, passed to `ob_style()`. A name in `...` that is neither a style
   property nor one of its other spellings (`colour`, ...) is ignored with
   a warning (class `ggdiagram_unknown_style`) that names it and the
   function called, so that a misspelled or renamed argument does not fail
   silently. Internal code must not pass such names: `data2shape()` and
   `bind()` drop columns the constructor cannot take, and `as.geom()`
   methods, whose `...` may hold ggplot2 geom parameters, use
   `quiet_style()`.

`x` and `y` (and `xend` and `yend`) default to `numeric(0)` and are used
only when they have values. `label_sloped` follows `label`, also in
`connect()`. It defaults to `TRUE` for paths, Bezier curves, and curved
connectors. Exceptions: it is `FALSE` for arcs, because labels along a curve
read better upright, and for elbow connectors (`connect(route = )`), whose
labels would bend around the corners. For segments and straight connectors it
is empty, which means that text decides (`text_slopes()`): up to 5 characters
(the option `ggdiagram.short_label`) are level on the line, and longer text slopes beside
it. Labels given together are treated alike, by the longest. An `ob_label`
slopes, as before. Decided 2026-12-26.

Whether a label slopes is kept in the label (`ob_label`'s `sloped`, one
value for each label), so that it stays with the label when objects are
bound or taken apart. The `label_sloped` of a line is a view of its labels'
values (`pr_label_sloped`), and new kinds of lines use that property. A value
set in the label wins over `label_sloped`, and a segment's label with an
`angle` of its own keeps the angle. Decided 2026-12-23.

**ARG-2: Style arguments default to empty.** *Checked* for the exported
constructors of classes with a style, allowing presets their own defaults
(CLASS-7) and the arrowhead defaults of ARG-3 and ARG-3a.
`numeric(0)`, `character(0)`, `logical(0)`, or `list()` mean "not set":
the value comes from `style`, then from `...`, then from the geom's
defaults (`get_tibble_defaults()`). Geometry arguments have real defaults
(e.g., `center = ob_point(0, 0)`, `radius = 1`). Arguments that must be
given and have no default use `S7::class_missing`.

**ARG-2a: Supplied arguments win over `style`, and `style` wins over
defaults.** A value is taken from the first of: `...`, the arguments the
caller supplied, `style`, the defaults of unsupplied arguments (including
defaults set with `redefault()`), and the styles of the points or center the
object is made from. Each constructor calls
`style <- style_with_defaults(style, <prefix>_styles)` first, which puts the
defaults of unsupplied style arguments beneath `style` and empties those
arguments, and then combines `<inherited styles> + style +
ob_style(<arguments>) + ob_style(...)`. Pass the class's style list, so that
geometry arguments named like style properties (`n` and `angle` in
`ob_ngon`) are left alone. A new geometry argument takes a name that is not
a style property: `ob_callout()` chooses its body with `type`, because
`shape` is the style property for point shapes (decided 2026-12-21). An S7 generic with style arguments (`connect()`,
`ob_variance()`, `ob_covariance()`) calls it before `S7::S7_dispatch()`,
because S7 passes every argument to the method as supplied. Exception:
`ob_segment` falls back to black when no color is set, and only the `color`
argument, its default, or `...` can set it to `NA` (a style's `NA` does not
count), as in 0.3.0. *Why:* until 2026-12, `ob_segment` let styles win while
other objects let arguments win, and defaults such as `n = 360` and
`arrowhead_length = 7` could not be changed with a style.

**ARG-2b: A style that is `NA` everywhere is none; `NA` beside set values
is unset.** `color = NA` draws no border, as in ggplot2. In a vector with
other values, `NA` is a style left unset, drawn with the geom's default
(`get_tibble_defaults_helper()`). `bind()` keeps the two apart by giving a
color an object set to none (`NA` in every row of that object) as
`"transparent"` when other objects set it or leave it unset
(`bind_none_colors()`), and `[<-` does the same for a replacement set to
none when the object has other rows (`assign_none_colors()`); `[` drops a style that was set in some rows but is
`NA` in every chosen row, so the slice leaves it unset, and turns colors that
are `"transparent"` in every chosen row back into `NA` (`slice_styles()`).
Every `[` method slices with `slice_styles()`. *Why:* until 2026-12,
`bind(c(ob_circle(color = NA), ob_circle(color = "red")))` drew the first
circle with a black border, and a slice of an unset color drew none.

**ARG-2c: A closed shape whose `fill` is not set has none, and one whose
`color` is not set has a black outline.**
`ggforce::geom_shape()` has a dark fill and no outline, so the `get_tibble_defaults()` method of
a shape drawn with it ends with `default_outline()` (decided 2026-12-22 for
the shapes that were new then). *Why:* a white cylinder on a pale background
nearly vanished, while a rectangle given the same `fill` had a border. The
fill was decided 2026-12-27: black labels on the dark fill had a contrast of
1.7 to 1 (DRAW-18), and circles, ellipses, and rectangles never had one.
Exceptions: `ob_polygon`, `ob_ngon`, `ob_star`, `ob_intercept`, `ob_wedge`,
and `ob_circular_segment` have no outline when they have a `fill` or a `shade` and `color` is not set
(`default_outline("unfilled")`). They were on CRAN before the rule, and an
outline would change how existing diagrams look. Connectors, covariances, and variances take the color of the outline as
it is drawn, or the fill where none is (`connect_end_color()`), made darker if
its contrast with the page is under 4.5 to 1 (decided 2026-12-30: between pale
boxes with no outline, arrows nearly vanished). The label of a
shape with `color = NA` is black, or white in the middle of a dark fill
(`label_shape_color()`); the fill's color could not be read on it.

**ARG-3: The same idea has the same name, and the same default, everywhere.**
*Checked* for `id`: every exported constructor of a class with a style has
`id = character(0)`. `class_color()` alone takes its `id` from the names of
`color` when `id` is not given, because a named vector of colors (e.g.,
`c(Gv = "red")`) already says which color is which; its colors stay
unnamed, and colors made from it (`@darken()`, `[`, ...) keep the ids.
Shapes do not, because they take several vectors (`x`, `y`, `radius`),
so "the names" would be ambiguous.

| Idea | Name | Default |
|---|---|---|
| Direction from an object | `where` | depends on the function (`"right"` in `place()`, `"east"` in `ob_array()`, `"north"` in `ob_variance()`) |
| Distance between objects | `sep` | `1` (`node_sep = 0.75` and `layer_sep = 1.5` in `ob_graph()`; `node_sep = 0.4` in `ob_path_diagram()`, with `layer_sep = 2.55` for the distance between layers; there `node_spacing` and `layer_spacing`, distances between centers, replace them when given; `error_sep = 0.75` and `error_spacing` for error nodes; in `arrange_indicators()`, `layer_sep = 2` from the latent variable to the row of its indicators and `node_sep = 0.25` between them) |
| Objects a shape is drawn around, and the padding | `fit`, `fit_sep` | `NULL`, `0.25` (in `ob_rectangle()`, `ob_ellipse()`, and `ob_circle()`; `ob_outline()` takes the objects in `...`) |
| Objects a shape stays clear of, and the padding | `avoid`, `avoid_sep` | `NULL`, `fit_sep` (in `ob_outline()`) |
| Number of copies | `k` | `2` |
| Anchor point of a bounding box | `anchor` | `"center"` |
| Number of points used to draw a curve | `n` | per shape (360 for circles and ellipses, 101 for Béziers) |
| Distance cut from the ends of an arrow | `resect`, `resect_head`, `resect_fins` | empty |
| Arrowheads | `arrow_head`, `arrow_fins`, `arrow_mid` | per shape |
| Size of the arrowheads | `arrowhead_length` (`length_head` and `length_fins` for one end) | `the$arrowhead_length`: 7 unless changed with `set_default_arrowhead_length()` |
| Waves along a line | `distort` (made with `wave_snake()`, `wave_zigzag()`, or `wave_coil()`, or the name of one, e.g., `"coil"`, sized in mm; or the name of a ggarrow distortion). Always a string, so that waves are bound and grouped as names are | empty |
| Color gradient that fills a shape | `shade` (made with `shade_linear()`, `shade_radial()`, or `shade_ball()`) | empty (filled with `fill`) |
| Lines or dots drawn over a shape's fill | `pattern` (made with `pattern_lines()`, `pattern_crosshatch()`, or `pattern_dots()`) | empty (no pattern) |
| Shadow drawn under a shape | `shadow` (made with `shadow_drop()`; `TRUE` for the defaults) | empty (no shadow) |
| Marks on a line (ticks, slashes, crosses, chevrons, dots) | `mark` (made with `mark_ticks()` and the other `mark_*()` functions, or the name of one, e.g., `"slash"`), sized in mm | empty (no marks) |
| Draw the arrowhead on an arrow that is too short | `force_arrow` | empty (`FALSE`) |
| Control-point distance of a curve | `looseness` | `1` |
| Bulge of an arc, as a proportion of half the chord | `arc_bend` | `NULL` (no arc) in `connect()` and `ob_covariance()` |
| How a connector runs | `route` | `c("straight", "hv", "vh", "hvh", "vhv")` in `connect()`; `c("direct", "elbow")` in `ob_graph()`, which chooses the bend or the legs of each arrow |
| Labels a connector starts and ends at, cut back to their boxes when drawn | `from_label`, `to_label` | empty (`list()`) in `ob_segment()`, `ob_path()`, `ob_arc()`, and `ob_bezier()`; set by `connect()` |
| Arc whose bend is measured on the page, not in the units of the axes | `bend_on_page` | empty (`FALSE`) in `ob_arc()`; `TRUE` in the arcs `connect()` makes |
| Corner radius | `vertex_radius` | empty (square corners); a number or `grid::unit()` in polygons, rectangles, and stars, a number in `connect(route = )`. Rectangles also take numbers named with corners or sides (`c(north = 0.3)`); unnamed values of length 4 are an error, because they could be meant for four rectangles |
| Rotation of control points | `bend` | `0` |
| Identifier of each shape | `id` | `character(0)` |
| Length of each hatch mark, centered on the line | `height` in `@hatch()` | `0.1` |
| Distance between the ends of a variance | `width` | `NULL` in `ob_variance()` (set by `theta` and the object's size); in `ob_path_diagram()`, one width for all the variances (`path_variance_width()`) |
| How widely the ends of a variance or covariance leave an object | `theta` | `50` in `ob_variance()` (the angle between its two ends); `45` in `ob_covariance()` (each end's angle from the line between the objects) |

A function that sets several kinds of distance names each for what it
separates, with `_sep` between edges and `_spacing` between centers (e.g.,
`node_sep`, `layer_sep`, and `error_sep` in `ob_path_diagram()`); plain
`sep` is for a function with one distance (e.g., `place()`), and for one
part chosen in `restyle()` (e.g., an error node's `sep`).

**ARG-3a: Arrows take the same arrow properties.** `ob_segment`, `ob_path`,
`ob_bezier`, and `ob_arc` take every arrow property ggarrow or ggdiagram draws
(`arrow_head`, `arrow_fins`, `arrowhead_length`, `length_head`,
`length_fins`, `distort`, `force_arrow`, `gradient`, `mark`, `resect`,
`resect_head`, `resect_fins`, `linewidth_head`, `linewidth_fins`,
`stroke_color`, `stroke_width`), and functions that make arrows
(`connect()`, `ob_variance()`, `ob_covariance()`) pass them on through
`...`. Their default `arrowhead_length` is the session default,
`the$arrowhead_length` (7 unless changed with `set_default_arrowhead_length()`,
as `set_default_arrowhead()` changes `the$arrow_head`), a formal default that
yields to a style (ARG-2a).
The label of a line has the line's color (its gradient's color at the label's
position) unless the label has a color of its own (`label_line_color()`). If
its contrast with the label's box is under 4.5 to 1, it is made darker or
lighter (`readable_color()`, DRAW-18). With no box, that is done when the plot
is built, by what is behind the label (`page_label_layers()`). A box whose
`fill` is not given takes the color behind it then, too. Its `fill` is
`label_page_fill` (`"grey100"`, R's other name for white), so that a `"white"`
that a user gave can be told from it and kept: in code, compare with
`label_page_fill`, not `"white"`. The
label of a wedge does not, because it is on a filled shape.
`fill` is kept on paths and Bezier curves, where it is not drawn, and
is used by arcs for wedges and circular segments. Likewise `shade`, `pattern`,
and `shadow` are kept on arcs drawn as lines, where they are not drawn, and
are drawn for wedges and circular segments.
*Why:* until 2026-12, `distort` and `force_arrow` were silently dropped by
most arrows, and `ob_arc()` and `connect(arc_bend = )` drew different
arrowheads.

**ARG-4: Directions accept several forms.**
A `where` or angle argument accepts a number (degrees), an `ob_angle`
(`degree()`, `radian()`, `turn()`), a compass name (`"east"`,
`"northwest"`), or a relative name (`"right"`, `"above"`, `"below"`,
`"left"`).

**ARG-4a: Angles combined with angles keep the unit of the first.**
`c()`, `+`, and `-` of two angles return the class of the first
(`degree(30) + radian(pi)` is `210°`). A number combined with an angle is
read in the angle's unit (`degree(30) + 10` is `40°`), also in comparisons
(`degree(90) == 90`). The quotient of two
angles is the ratio of their sizes, a plain number (`degree(30) /
degree(10)` is `3`), and a product or power of two angles is an error,
since neither is an angle. *Why:* an expression reads left to right, so its
first angle sets the unit, and `c()` already worked this way.

**ARG-5: Choices are character vectors resolved with `rlang::arg_match()`.**
*Checked:* no `match.arg()` calls in `R/`.
The first element is the default (e.g., `output = c("markdown", "latex")`).
Pass `error_call` as CODE-2 says for errors: `rlang::caller_env()` in an
S7 method, and the helper's `call` argument in an internal helper.
*Why:* `match.arg()` errors with base `stop()` and names `match.arg()`,
not the user's function. Unlike `match.arg()`, `rlang::arg_match()` does
not accept partial names (`"gen"` for `"general"`); it suggests the full
one.
A choice that includes `"none"` also takes `FALSE` for it, and `TRUE` is
an error, since it names no choice. Map it with `false_to_none()` before
`rlang::arg_match()` (e.g., `residuals` and `estimates` of
`ob_path_diagram()`). *Why:* `FALSE` is how many R users say "none" first
(as in ggplot2's `show.legend = FALSE`).

**ARG-6: Argument and property names are snake_case.**
Exceptions: ggplot2 and ggtext names kept as those packages spell them
(`label.color`, `label.margin`, `label.padding`, `label.r`, `label.size`,
`text.color`, `size.unit`), and `as.geom`.

**ARG-7: Functions that repeat a step for each item use purrr's
names.** The items are `.over` (or `.x` and `.y`, as in `map_ob()`), and
expressions evaluated for each item refer to it with the pronouns `.x`
(the item) and `.y` (its id or name), as in `purrr::imap()`. When the
items are connectors, `.from` and `.to` are the objects they join. Arguments
that hold those expressions are quoted and evaluated with the pronouns in
a data mask (e.g., `restyle_each(dg, "latent", loadings_of(.x), color =
.x@color)`).

## Documentation

**DOC-1: Every argument and every property is documented.**
Arguments with `@param`; properties with `@prop`, saying what the property
gives (and, for functions, what they take). Each class page includes
`@template properties` (`man-roxygen/properties.R`), which states the rule:
arguments are properties that can be read and set with `@`, and the
properties under `@prop` are computed and can only be read. Only the
exceptions are marked: an argument that cannot be changed after the object
is made is marked *Read-only after creation.* (e.g., the compass points of
`ob_rectangle`), and a computed property that can be set is marked
*Settable.* (e.g., `@rectangle` of `ob_latex`). An argument that is used only
when the object is made and is not kept as a property is marked *Used when
the object is made, not kept as a property.* (e.g., `fit`). *Why:* of about 265
non-style values, the arguments are nearly all settable and the computed
properties nearly all read-only, so marking every property would repeat
one marker on almost every line.

**DOC-2: Style arguments are inherited** with `@inherit ob_style params`,
not written again in each class.

**DOC-3: Every exported help page has examples, and they run without
`library()` calls** (*Checked:* every exported object's help page, except
re-exports and internal pages, has examples without `library()` or
`require()`) and use `pkg::fun()` for other packages. They draw
realistic diagrams, each in a few seconds at most. R CMD check draws them
with `pdf()`, which cannot show some Unicode characters (e.g., the minus
sign and figure space of `signs_centered()`), so examples do not plot such
text. Examples that need software outside R (e.g., LaTeX for `ob_latex()`)
check for it, write files only to `tempdir()`, and go in `\donttest{}`.

**DOC-4: Non-ASCII characters are written as `\u` escapes in R code**
(e.g., `"−"` for the minus sign). Roxygen comments may contain UTF-8.

**DOC-5: Every exported function is listed in `_pkgdown.yml`** (*Checked:*
by its help page's name or an alias) under the
section for what it does (Shapes, Alter shapes, Get information about
shapes, Automation, Angles, Color, Labels).

**DOC-6: Generics list their methods** with `doclisting::methods_list()` in
a "Methods" section and `doclisting::methods_inline()` in the `x` argument.
A generic that dispatches on more than one argument, or on a parent class
such as `centerpoint`, lists its classes with `generic_classes()`
(`R/helpers.R`) instead, because `methods_list()` would list every
combination of classes, or a class users cannot make. Its arguments then
refer to the "Methods" section. When some of the pairs have no method, the
details say which.

**DOC-7: Code in the articles and `README.qmd` is no wider than 80
characters** (*Checked:* every line of the R chunks, except chunk options,
`#|`). Break a call that is wider so that each argument has its own line.
*Why:* wider lines run past the edge of the code box on the website, so
readers must scroll to see them. The scratch articles (`_*.qmd`) are not
checked.

## Tests

**TEST-1: Each property, function property, and method has a test.**
Tests check values (`expect_equal()`) where the value is known, not only
that the call runs (`expect_no_error()`). Geometry gives the known value:
a point on a shape satisfies the shape's equation, a normal point is the
given distance from the edge, a tangent's slope follows from the shape,
connectors start and end on edges, and placed shapes are `sep` apart. Check
drawing with `ggplot2::ggplot_build()` (e.g., the range and color of the
drawn points), and printing with `expect_output()`. Values computed
approximately (e.g., where an arc crosses a shape) are checked with a
tolerance.

**TEST-2: Suggested packages are skipped when missing**
(`skip_if_not_installed()`), and tests that need LaTeX are skipped when it
is not installed.

**TEST-3: One test file per shape**, named `test-<shape>.R`, with sections
for each part of the shape.

**TEST-4: Check cadence.** Targeted tests after each change (the test files
it affects, `devtools::document()` and `run_examples()` for help pages,
`quarto render` for articles), then the full `devtools::test()` before a
commit that finishes a feature. GitHub Actions runs `R CMD check` with the
CRAN versions of the dependencies and the snapshot tests
(`R-CMD-check.yaml`): on Ubuntu with R release after a push to main, and on
Linux (R devel, release, oldrel-1), Windows, and macOS for a pull request,
every Monday, and on demand ("Run workflow", before a CRAN submission). A
push that changes only text no check reads (`dev/`, NEWS, the README,
`inst/WORDLIST`, the articles, ...) runs no check. A failure there is fixed
next. A changed snapshot is accepted only after the change is seen to
be the one intended (TEST-5). The full local `R CMD check --as-cran`,
win-builder, and R-hub (`rhub.yaml`) run before a CRAN submission.

`R CMD check` runs the tests in the installed package's namespace, on a
`pdf()` device, and perhaps without LaTeX. A test that makes a class gives
its `package` if that matters, one that measures Greek letters opens a
`ragg` device, and one that calls `ob_latex()` checks `latex_available`
(`helper-latex.R`).

CRAN allows 10 minutes for the whole check, so its tests and examples are
kept short (0.4.0 was rejected at 17 minutes, 10 of them tests). A test that
takes more than 0.5 s (timed with `NOT_CRAN` unset) starts with
`skip_on_cran()`, and `test-visual.R` skips on CRAN as a whole; they still
run locally and on GitHub, where `NOT_CRAN` is true. Each example takes
under 5 s with its `\donttest{}` part, which `--as-cran` also runs; longer
demonstrations go in the articles, linked from `@seealso`.

**TEST-5: Drawing is checked by snapshot.** `tests/testthat/test-visual.R`
draws one plot of each kind of shape and connector, and the main kinds of
path diagram, with `vdiffr::expect_doppelganger()`. Like
`test-canary.R` (TEST-6), it is not tied to a shape (TEST-3). A new shape or a new way of drawing adds a
plot there. When a change to drawing is intended, the changed snapshots are
looked at (`testthat::snapshot_review()`) before they are accepted; a
snapshot that changes without such a change is a bug. The file skips on
CRAN (TEST-4), where vdiffr would compare nothing, and its SVG engine does not draw gradients or patterns (which
need clipping paths), so they are checked by value (TEST-1). Snapshots are made on Windows. A plot with
label boxes sized to their text (e.g., labels on curved paths) depends on
the system's fonts, so it is drawn with `vis(..., text_sized = TRUE)`, last
in its test because `vis()` then skips the rest, and compared only on
Windows. A plot with shapes that polyclip combines (e.g., coils and outlines),
whose points can be listed differently on a Mac or in another version of R, is
drawn with `vis(..., combined = TRUE)`, with the same effect. The other
plots are compared on every platform of the GitHub check.

**TEST-6: Reliance on another package's internals has a canary.** Code that
reads or changes a grob made by another package (ggarrow, geomtextpath,
ggforce, gridtext), or that copies the arguments of one of its functions, has
a test in
`tests/testthat/test-canary.R` of the fact it relies on. The test uses the
other package without ggdiagram's own geoms, so that a failure means the
other package changed, and `expect_canary()` names the functions to fix. The
file skips on CRAN (TEST-4); GitHub runs it every Monday with the CRAN
versions.
*Why:* much of this code gives up quietly after an error (e.g.,
`shaft_setbacks()` returns 0), so a change would show only as a worse drawing.

## Code

**CODE-1:** tidyverse style, roxygen2 with markdown, and the native pipe
(`|>`) (*Checked:* no `%>%` in `R/`). The package re-exports magrittr's `%>%` for users, but its code
does not use it.

**CODE-2: Errors, warnings, and messages use cli** (*Checked:* no
`stop()`, `warning()`, or `message()` calls in `R/`)
(`cli::cli_abort()`, `cli::cli_warn()`, and `cli::cli_inform()`), not
`stop()`, `warning()`, or `message()`. Name arguments with `{.arg}`,
functions with `{.fn}`, classes with `{.cls}`, and values with `{.val}`;
describe a wrong input with `{.obj_type_friendly}`; put hints in `i =`
bullets. The error names the function the user called:

* An internal helper that raises a condition takes
  `call = rlang::caller_env()` and passes it on (e.g., `character_index()`,
  `cardinalpoint()`, `ob_array_helper()`).
* An S7 method passes `call = rlang::caller_env()`, which names the
  generic (e.g., "Error in `inside()`") rather than the method.
* A property setter passes `call = NULL`, because its own call is an S7
  internal.
* Validators of S7 classes and properties return a character string, as S7
  requires, rather than raising an error.
* Inputs are checked before a `purrr::map()` loop, not inside it, because
  purrr wraps errors raised in the loop in an "In index" error.

*Why:* 0.3.0 used `stop()` throughout, so errors named internal helpers
and S7 methods, and messages did not show the values that were wrong.

**CODE-2a: Label text goes through `label_markdown()` before it is
parsed.** Any code that gives a label's text to gridtext, ggtext, or
geomtextpath passes it through `label_markdown()`, which repairs markdown
that would show its marks (`*&beta;*~0~`, `x~*i*~`), escapes text that
would become a tag they cannot draw (`+`, `1. Consent`, `# trials`), and makes
code and strikeout spans, which they can (`label_spans()`). Text for
gridtext and ggtext goes through `label_richtext()`, which does that and
keeps the width of spaces beside styled text. The object keeps the text as written.

**CODE-3: Other packages are called with `pkg::fun()`.** Packages used
unconditionally are in Imports; packages used only in articles or tests are
in Suggests.

**CODE-4: Each file in `R/` is organized under descriptive headings**,
written as RStudio sections (`# Heading ----`). A shape's file has its
`<prefix>_props` list (with `# primary ----`, `# derived ----`,
`# functions ----`, and `# info ----` subheadings), then the class, then
its methods. Methods of a generic between two classes go in the file of the
class they are mostly about, or in the generic's own file (e.g.,
`R/intersections.R`). The `centerpoint` class and its methods are in
`R/centerpoint.R`, and `connect()` methods in `R/connect.R` (CODE-4a). Because R runs top-level code in file order at build
time, files are listed in `Collate` in `DESCRIPTION`, and a class comes
after the classes it uses.

**CODE-4a: `connect()` methods are in `R/connect.R`, made with
`connect_method()`.** A method that only finds where the connector starts
and ends is written as `connect_method(\(from, to, args, call) ...)`, which
gives it the generic's arguments; it passes the rest on with
`connect_points(p_from, p_to, args)` and cuts arcs and Bezier curves with
`trim_connector()`. Only the `ob_point`-to-`ob_point` method, which makes the
segment, arc, or Bezier curve, lists the arguments itself. A new argument of
`connect()` reaches every method without changes to them. *Why:* each of the
16 methods repeated the generic's 28 arguments twice.

**CODE-5: Shared state lives in `the`**, the package environment in
`R/a_early.R` (e.g., `the$short_arrows`).

**CODE-6: Options are named `ggdiagram.<name>`, and each sets a default, which
whatever is given in the code beats.** They are listed in
`diagram_options` (`R/options.R`), with a default and a check of the value,
and read with `diagram_option()`, never `getOption()`. *Checked:* the help
page `?ggdiagram_options` lists all of them (`test-options.R`). An option that
ggplot2's themes have too takes the name it has there (e.g., `paper`), and
gives its value to the plot's theme. A default that is black is written
`diagram_option("ink")`, or `ink_or()` if it is a geom's, and a closed shape
puts its style over `over_default_style()`, so that `ggdiagram.ink` and
`ggdiagram.fill` reach every shape (`test-options.R` lists the shapes). The
option `theme` (a `color_theme()`) is the default of those that are colors, so
one that is set beats it. Other colors of a theme are read with
`theme_part()`. A color in a theme's `colors`, and its `ink`, has a contrast
with the `paper` of at least 4.5 to 1 (`test-color-theme.R`). *Why:* a value given in the code must
always win, or a script would draw differently on another computer with no way
to prevent it.

## NEWS and versions

**NEWS-1:** Entries go under these headings, in this order: "Breaking
changes", "New features", "Bug fixes", "Documentation and internal
changes", "Dependency changes". Speed-ups that leave the results the same go under "Documentation and internal changes".

**NEWS-2:** An entry says what changed, what happened before, and how to
get the old behavior if it changed. Each breaking change is listed under
"Breaking changes". Entries compare with the last release: a function,
class, or argument new in this release has its "New features" entry and
no other, since its earlier states were never released.

**NEWS-3: The version lives in `DESCRIPTION`, and NEWS.md follows it.**
Between releases the version ends in `.9000` (e.g., 0.3.0.9000), set with
`usethis::use_dev_version()` right after a release, and NEWS.md's top
heading is "ggdiagram (development version)". At release, set the version
with `usethis::use_version()` and change the heading to the version and the
date (`# ggdiagram 0.4.0 _2026-12-20_`).

**NEWS-4: The version says what an existing script will notice.** Compare
the release with the one before it, and take the largest that applies:

- **Major** (1.0.0 to 2.0.0): code that worked may now fail, or draw
  something different without being asked to. Examples: a function,
  argument, or property removed or renamed; an argument's meaning or units
  changed; a default changed so that existing diagrams look different; a
  class that a shape returns changed; the oldest supported R or ggplot2
  raised.
- **Minor** (0.3.0 to 0.4.0): code that worked still works and draws the
  same diagram, but new things can be drawn. Examples: a new function,
  class, argument, or style property; a new value an argument accepts; a new
  article.
- **Patch** (0.3.0 to 0.3.1): the same code draws the same diagram, or the
  one its documentation already described. Bug fixes, error messages,
  documentation, and speed. No new argument and no default changed.

A fix that changes how many diagrams look (e.g., a corrected anchor or label
position) is still a patch, because the diagram moves to what the
documentation said it would be. A changed default is a breaking change even
when the new default is better, because a script that did not set the
argument draws something different.

While the version is below 1.0.0, the first number stays 0, and a breaking
change raises the minor version instead (0.2.0 to 0.3.0), as R packages
commonly do; its NEWS entries still go under "Breaking changes" (NEWS-1).
The move to 1.0.0 is the maintainer's call: it says that the names of
functions, arguments, and properties are settled, so that later breaking
changes are rare and raise the major version.

**NEWS-5: Supersede what still works; deprecate what is wrong or in the
way.** When something better replaces a function, property, or argument:

- **Supersede** it if it still gives correct results. It keeps working,
  without a warning. Its help begins with "Superseded by ..." and says when
  it is still useful, articles and examples use the replacement, and the
  replacement's NEWS entry mentions it. Example: `@hatch()`, superseded by
  the `mark` property on 2026-12-23.
- **Deprecate** it if it gives wrong results, or if keeping it blocks
  another change. It warns (CODE-2) and names the replacement, which must
  already be in a CRAN release. Remove it no sooner than the next minor
  version after the warning was released.

---

## Open inconsistencies

Each needs a decision: fix it, or record it as an exception to the rule.
Found while drafting this document on 2026-12-03.

Resolved on 2026-12-03: 1 (errors moved from `stop()` to cli; the details
are recorded under CODE-2), and 3 and 4 (arrow properties and the
arrowhead default, recorded as ARG-3a), and 11 (arguments, style, and
defaults, recorded as ARG-2a), and 8 (`get_tibble_defaults()` and
`ob_array()` methods for every shape but `ob_intercept`, which cannot be
bound yet; see `dev/priorities.md`), and 7 (examples on every exported help
page, recorded under DOC-3).

Resolved on 2026-12-03, later: 2 (`%>%` replaced with `|>`, recorded
under CODE-1), 5 (`x` and `y` default to `numeric(0)`, `label_sloped`
follows `label`, and the arc default is an exception, recorded under
ARG-1), and 9 (section headings in `R/helpers.R`). Also 6 (which properties can be
set, recorded under DOC-1).

Resolved on 2026-12-05: 10 (every `expect_no_error()` check in the tests, 366 in 18 files, was replaced with value checks, as TEST-1 asks). The checks found bugs, since fixed: anchors and `NA` angles in rectangles and `ob_ngon`, hatch spacing on arcs, the `inside()` edge test, unsimplified line equations, `str()` of lists holding ggdiagram objects, `circle_from_3_points()` with one 3-point `ob_point`, `str()` showing degrees in turns, `ob_line()` ignoring `slope` alone, several `xintercept` values, or part of `a`, `b`, and `c`, and labels along curves dropping `label.color`, `text.color`, and `label.size`. They also found inconsistencies 12 and 13, and the Bézier questions in `dev/priorities.md`.

Resolved on 2026-12-05, later: 13 (`ob_label()` read a number given as `polar_just` as radians; it now reads degrees, as `ob_style()` already did and ARG-4 asks).

Resolved on 2026-12-05, later still: 14 (a Bézier curve's `midpoint()` read `position` as the curve's parameter; it now measures along the length, as paths, segments, arcs, and labels do, recorded under CLASS-5).

Resolved on 2026-12-05, last: 12 (`height` in `@hatch()` was the length of each mark for arcs but half of it for segments; it is now the length for both, default 0.1, recorded under ARG-3).

Resolved in the release review on 2026-12-08, which checked the functions added since 0.3.0 (`ob_brace()`, `ob_function()`, the SEM presets, `ob_path_diagram()`, `ob_path_diagram`, `restyle()`, `align_labels()`, and `place()` for diagrams) and swept the code for the rules that can be searched for (`stop()`, `%>%`, `package = "ggdiagram"`, non-ASCII code, examples, `_pkgdown.yml`): 15 (the `extra` part of the property lists, recorded under CLASS-2, and `ob_label`'s `extras` renamed to `extra`), 16 (choices resolved with `rlang::arg_match()`, recorded under ARG-5; the 17 `match.arg()` calls were converted), and 17 (examples on the `ob_path_diagram` help page, as DOC-3 asks).

Found and resolved on 2026-12-10 by the first run of `tests/testthat/test-conventions.R`: 18 (`ob_label()`'s `plot_point`, `position`, and `spacing` moved before the style arguments, ARG-1), 19 (`ob_polar()` takes `...`, ARG-1), 20 (`ob_label()`'s `label.margin` and `label.padding` default to empty, and the margins are applied beneath `style`, ARG-2 and ARG-2a), 21 (`ob_reuleaux()`'s `color` defaults to empty, with black beneath `style`, ARG-2), and 22 (examples use `ggplot2::` rather than `library(ggplot2)`, DOC-3).

Found and resolved on 2026-12-14, while writing the Transformations article: 23 (`nudge()` documented `...` for style properties, but its methods had none, so `nudge(r, x = 1, fill = "red")` failed) and 24 (`rescale()` took no `...`). Both generics now set the properties given in `...` after dispatch, as `rotate()`, `reflect()`, `stretch()`, and `slant()` do, so every transformation takes the style properties of its result (ARG-3).

Found and resolved on 2026-12-21, while revising the Paths article: 25 (`ob_path`'s `as.geom()` method ignored `label_sloped`, so path labels, including those on elbow connectors, always bent along the path, though ARG-1 says elbow connectors' labels are upright). Paths now draw level labels when `label_sloped` is `FALSE`, at their `position` along the path, as Bézier curves and arcs do (ARG-1).

Found and resolved on 2026-12-21, while revising the Angles article: 26 (arithmetic between two angles returned the class of the second, while `c()` returned the class of the first, and `*`, `/`, and `^` between two angles returned an angle in turns, so `degree(30) / degree(10)` printed `0°`). Recorded as ARG-4a: sums and differences keep the first angle's unit, a quotient is a plain ratio, and products and powers of two angles are errors.

Found and resolved on 2026-12-21, while revising the Colors article: 27 (ARG-3: `amount` ran in opposite directions in `class_color`'s `@lighten()` and `@darken()`). `@lighten()`'s `amount` is now the share of white, as `@darken()`'s is the share of black (a breaking change; NEWS).

Found and resolved on 2026-12-21, while revising the Colors article: 28 (`class_color`'s three averages disagreed). `mean_color()`, `mean()`, and `@mean` now share one average, in OKLab, the space gradients and shades blend in (a breaking change; NEWS).

Found and resolved on 2026-12-21, while revising the Colors article: 29 (a `class_color` set with `@` as a shape's `color` or `fill` stayed a `class_color`, while the constructors stored text, so several colors set this way could not be drawn). The color properties of `ob_style` (which the shapes share), `class_pattern`, and `class_shadow` now use `prop_color()`, whose setter stores text.

Found and resolved on 2026-12-21, in the release review of the functions exported since 2026-12-08: 29 (CODE-2: errors from a bad `mirror` in `reflect()`, and from `shade_ball()` and `pattern_crosshatch()`, named a method or an inner function; the mirror is now checked before dispatch, and the other two check their own arguments), 30 (DOC-1: `ob_star` did not document `@geom`), 31 (ARG-3: `arrange_indicators()` had two distances, `sep` and `between`; renamed `layer_sep` and `node_sep`, the names `ob_path_diagram()` uses for the same distances, before release), and 32 (NEWS-1 and NEWS-2: NEWS had entries for changes to functions new in this release, speed-ups under "Bug fixes", a changed default of `ob_covariance()` under "Bug fixes", and no entry for new dependencies; recorded in NEWS-1 and NEWS-2).

Resolved on 2026-12-22: 33 (DOC-6: the help pages of `reflect()`, `rotate()`, `rescale()`, `nudge()`, `place()`, and `connect()` now list their classes, with the new `generic_classes()`, recorded under DOC-6), and 34 (TEST-5: a snapshot of shadows was added; vdiffr's SVG engine does not draw patterns, which is recorded as an exception under TEST-5).

Resolved on 2026-12-22, later: 35 (ARG-2c: six older shapes have no outline when `color` is not set; accepted as an exception, recorded under ARG-2c).

Found and resolved on 2026-12-25: 36 (ARG-2b: `[` of `ob_rectangle` did not slice with `slice_styles()`, so a rectangle with no border, bound to a red one and sliced out, had the color `"transparent"` rather than `NA`).

Open: none.
