# ggdiagram architecture

How ggdiagram turns `ob_circle(...)` into a picture, written so that a
maintainer or an AI assistant can find the right file without reading all 71
of them. `dev/CONVENTIONS.md` says what to do; this file says how the package
works. A rule there that depends on a fact here links to it, and this file
links to rules by ID (e.g., CLASS-2) rather than repeating them. When this
file and the code disagree, the code is right and this file is stale.

Written 2026-12-24 from the code at the 0.4.0 release plus the path-diagram
work after it. Sections marked *(skimmed)* describe files read for structure
only, not line by line.

## The shape of it

ggdiagram is an S7 package that sits on top of ggplot2. An object (`ob_circle`,
`ob_segment`, ...) is a table of shapes plus the verbs that find, place, and
connect them. Adding one to a plot turns its table into ordinary ggplot2
layers.

```
ob_circle(...)                       constructor (ARG-1, ARG-2a)
   │  style_with_defaults() → style + arguments + ... → one row per shape
   ▼
S7 object  ◄── @center, @radius, ... properties; @tibble is the table
   │
   ├─ verbs: place() connect() intersection() inside() rotate() ...   ← return new objects
   │
   ▼  ggdiagram() + obj        (S7 method for ggplot2::update_ggplot)
as.geom(obj)
   │  get_tibble_defaults()  fill empty style columns with the geom's defaults
   │  make_geom_helper()     split into layers, build aes(), call the geom function
   ▼
ggplot2 layers  ──►  CoordDiagram  ──►  grid grobs, adjusted at draw time
   (ggforce, ggarrow, ggtext,           (labels measured, marks, waves, shades,
    geomtextpath, ggplot2)               patterns and shadows added in mm)
```

Two ideas run through everything:

- **An object is a table.** Every shape class stores one row per shape, so
  `bind()`, `[`, recycling, and `@tibble` work the same way everywhere
  (CLASS-5).
- **Anything that needs millimeters waits for draw time.** A label's box, the
  spacing of marks, a wave's wavelength, a gradient, and the room a plot
  leaves for text are all unknown until the device is known. These are done
  by editing grobs in `makeContent()` methods or by a custom coord, not in
  the constructors. See [Draw-time work](#draw-time-work).

## Layers of the package

Files load in `Collate` order (see [Load order](#load-order)); this table is
by role, bottom to top.

| Layer | Files | What it is |
|---|---|---|
| Foundations | `a_early.R`, `options.R` (with `color_theme.R`), `helpers.R`, `generics.R`, `style.R`, `colors.R`, `angles.R`, `str.R` | Abstract classes, `the`, `ggdiagram()`, `ob_style`, angles, colors, the generics, `make_geom_helper()`, fast tibble helpers |
| Helpers | `gradients.R`, `format.R`, `shape_helpers.R`, `lavaan.R` (all loaded right after `helpers.R`) | Arrow gradients and connector colors; formatting text and numbers; arrays, fitting, and making shapes from data; reading a lavaan model's parameters and depths |
| Decorations | `shade.R`, `pattern.R`, `shadow.R`, `mark.R`, `wave.R` | Style values that need draw-time work (`class_shade`, `class_pattern`, `class_shadow`, `class_mark`, waves) |
| Points, lines, labels | `points.R`, `lines.R`, `labels.R` (with `label_text.R`, `label_fit.R`, `label_draw.R`, `label_middle.R`, `label_sizes.R`, `label_coord.R`), `centerpoint.R`, `segments.R`, `paths.R`, `bezier.R`, `arcs.R`, `angle_mark.R` (a function that makes an `ob_path`), `brace.R`, `function.R` | Things without an interior, and `ob_label`, which every shape can carry |
| Closed shapes | `circles.R`, `ellipses.R`, `rectangles.R`, `polygons.R` (also `ob_ngon`, `ob_reuleaux`, `ob_intercept`), `star.R`, `trapezoid.R`, `block_arrow.R`, `cylinder.R`, `cloud.R`, `callout.R`, `sem.R` | Shapes with an area; `sem.R` is three `redefault()` presets |
| Verbs | `connect.R`, `intersections.R`, `inside.R`, `distances.R`, `rotate.R`, `rescale.R`, `reflect.R`, `stretch.R`, `equations.R` | Functions of shapes that return other objects or numbers |
| Assemblies | `group.R`, `parts.R`, `outline.R` | Several objects that behave as one |
| Diagram builders | `path_diagram.R` (the class and constructor) with `path_layout.R`, `path_columns.R`, `path_waves.R`, `path_build.R`, `path_restyle.R`, `path_select.R`, `path_place.R`, `path_align.R`, and its satellites (`residual_style.R`, `moderators.R`, `path_groups.R`, `path_models.R`, `path_colors.R`, `path_loops.R`, `multilevel.R`, `variance_shares.R`, `path_effects.R`, `path_intervals.R`, `path_staircase.R`, `path_levels.R`); `graph.R` (the class) with `graph_layout.R`, `graph_dag.R`, `graph_routes.R`, `graph_self_loops.R`, `graph_build.R`, and `graph_restyle.R`; `diagram_helpers.R` (what both share) | Whole diagrams built from a lavaan model or an edge list |
| Tools | `check_diagram.R`, `data_plots.R`, `zzz.R` | Checking a drawn plot (`check_diagram()`) and finding a size for it (`suggest_size()`, from the plot's table of grobs), objects on data plots, install-time slimming |

The largest files are `connect.R` and `polygons.R` (about 1,800 and 1,700
lines). `R/helpers.R` (about 800 lines) holds
what every file uses: named positions, argument and style
handling, geom defaults, fast tibbles, and the `NA` rules of styles.

## Classes

The hierarchy, read from the loaded package (an arrow means "inherits from"):

```
has_style                      id; abstract; print()
└─ shape                       `[`, unique(), length(); abstract
   └─ xy                       abstract
      ├─ ob_point  ──► ob_polar
      └─ centerpoint           center, label; place, connect, nudge, ob_variance, ob_covariance
         ├─ ob_circle, ob_ellipse, ob_rectangle, ob_arc
         ├─ ob_ngon ──► ob_intercept;  ob_reuleaux
         └─ ob_star, ob_trapezoid, ob_block_arrow, ob_cylinder, ob_cloud, ob_callout
   └─ ob_line, ob_segment, ob_brace, ob_function, ob_polygon, ob_path,
      ob_bezier, ob_label                              (shape, not xy)
Not has_style:       ob_group, ob_shape_list (a list), ob_path_diagram, ob_graph,
                     ob_latex, ob_style, the angles, and the class_* helpers
```

- **`has_style`** is what makes something addable to a plot. Its
  `as.geom()` method (`style.R`) is the default; most shapes call it with
  `S7::super(x, has_style)` and add a label layer.
- **`shape`** gives `[` by position or `id`, `unique()`, and `length()`. Its
  `[` rebuilds an object from `@tibble` with `data2shape()` (and
  `rebuild_class()`, for a class that a user derives from one of ours).
  Closed shapes use that `[`. Lines, segments,
  arcs, curves, braces, and labels have their own. `unique()` compares
  whole rows by hash, so objects inside a table (e.g., a polygon's points)
  are compared by value, and the labels too, which most tables do not hold.
  Only `ob_point` has its own.
- **An object can hold no shapes** (e.g., `x[x@width > 99]`). Many
  constructors cannot make one, so `[` makes it from the object
  (`selects_none()`, `empty_shape()` in `a_early.R`). `bind()` leaves such
  objects out, and `as.geom()`, `rotate()`, `affine()`, `connect()`,
  `intersection()`, and `place()` return before they dispatch. `shape_tibble()`, which every `@tibble` getter ends with, gives
  them no rows even if a style is set.
- **A position past the last shape** is an error, raised by `slice_styles()`
  (`check_positions()`). A shape can have fewer labels than shapes, so its
  label is sliced with `slice_label()`, which gives none past the last.
- **`centerpoint`** is what lets a new shape with a center get `connect()`,
  `place()`, and `ob_variance()` with no methods of its own (CLASS-1). It
  stores `@center` and `@label`.
- `ob_shape_list` holds a mixed set of objects and subsets like one object
  (CLASS-5); `ob_group` is a different thing (see [Assemblies](#assemblies)).
- Presets are not classes: `ob_wedge`, `ob_observed`, `ob_latent`,
  `ob_composite`, `ob_error`, and `connect_elbow` are `redefault()` copies of their parents
  (CLASS-7). They share the parent's S7 class, which is why `zzz.R` takes
  care not to rebind a class under a preset's name.

### Anatomy of a shape

`R/circles.R` is the plainest example. A shape file defines, in order:

1. `<prefix>_styles`: the style properties it takes, copied from
   `ob_style@properties` (CLASS-3).
2. `<prefix>_props`: a list with `primary`, `styles`, `derived`, `funs`, and
   `info` parts, spliced into `properties` (CLASS-2). `derived$tibble` is the
   getter that builds the table; `info$aesthetics` is the
   `class_aesthetics_list` that says how to draw it.
3. The class, with a hand-written constructor.
4. Methods: `str`, `get_tibble`, `get_tibble_defaults`, `ob_array`, and the
   verbs it takes part in (CLASS-6). `[` comes from `shape`.

Function properties (`@point_at`, `@tangent_at`, `@arc`) are getters that
return closures (CLASS-4), so the object does not store them.

### Aesthetics: how a shape says how to draw itself

`class_aesthetics_list` (`a_early.R`) has the geom function and five lists of
property names. `make_geom_helper()` reads it:

| Field | Meaning |
|---|---|
| `geom` | The geom *function* to call (see the table below) |
| `required_aes`, `mappable_bare` | Mapped as bare names in `aes()` (e.g., `x`, `y`, `group`) |
| `mappable_identity` | Mapped with `I()`, so values are used as they are (e.g., `fill`, `linewidth`) |
| `not_mappable` | Properties a geom takes as a parameter, not an aesthetic (e.g., `radius`, `arrow_head`). One layer is made for each distinct combination of values |
| `omit_names` | Columns of `@tibble` that are never passed on |

| Shapes | Geom |
|---|---|
| `ob_circle`, `ob_ellipse` | `ggforce::geom_circle` / `geom_ellipse`, wrapped by `shade_geom()` |
| `ob_rectangle`, `ob_polygon`, `ob_ngon`, `ob_reuleaux`, `ob_intercept` | `geom_shape_diagram()`: `ggforce::geom_shape` with `GeomShapeDiagram` (below) |
| `ob_segment` | ggarrow, as `geom_arrow_segment_maybe_gradient` |
| `ob_path`, `ob_bezier`, `ob_arc` | ggarrow, as `geom_arrow_maybe_gradient` (arcs' wedges: `shade_geom(geom_polygon)`) |
| `ob_brace` | `ggplot2::geom_path` |
| `ob_point` | `ggplot2::geom_point` |
| `ob_line` | `geom_vline` / `geom_abline` |
| `ob_label` | `geom_label_text()`: `ggtext::geom_richtext` with `text_width`, `halign`, `valign`, `center_letters`; text on a curve uses geomtextpath's `GeomLabelpath` (and `GeomBentLabelpath` for arcs bent on the page) |

The newer closed shapes (`ob_star`, `ob_trapezoid`, `ob_block_arrow`,
`ob_cylinder`, `ob_cloud`, `ob_callout`, `ob_function`) each have their own
`as.geom()` method; *(skimmed)* they follow the same helper.

## Style: how a value gets chosen

`ob_style` (`style.R`) is a class with one property for every style a shape
can take (about 50). Shapes copy the definitions they need (CLASS-3), so a
property has one definition. Styles add with `+`, later wins, empty values
are skipped.

A constructor resolves a value in this order (ARG-2a, which has the reasons):

```
...   >   arguments the caller supplied   >   style   >   defaults of unsupplied arguments
```

Mechanically: `style_with_defaults(style, <prefix>_styles)` runs first. It
looks at which style arguments the caller left `missing`, moves their default
values *beneath* `style`, and empties those arguments. The constructor then
builds `style + ob_style(<arguments>) + ob_style(...)`. Defaults set with
`redefault()` are ordinary defaults, so they go through the same path. S7
generics that take style arguments (`connect()`, `ob_variance()`,
`ob_covariance()`) call it before `S7_dispatch()` because S7 hands every
argument to the method as supplied.

Empty is meaningful. `numeric(0)`, `character(0)`, and `list()` mean "not
set"; the geom's own default fills the gap later, in
`get_tibble_defaults()`. ARG-2b and ARG-2c cover `NA`.

Two caches make this fast: `.ggd_cache` (an environment in `style.R`) holds a
template `ob_style`, and the `fast_*` helpers in `style.R`, `helpers.R`, and
`points.R` build S7 objects by copying a valid template instead of
validating every property (`ob_style` has about 50). They fall back to the
validating constructor when a value's type is unexpected, so they change
speed and not results.

Taking one shape (`x[2]`, and so `unbind()` and `map_ob()`) does not call a
constructor either: `slice_one()` (`a_early.R`) cuts each stored property. It
gives `NULL`, and `[` makes the shape anew, when a constructor would change
something. A constructor that starts to fill in or change a property needs the
same in `slice_one()`; `test-slice-one.R` compares the two ways.

### Decorations are style values

`shade`, `pattern`, `shadow`, and `mark` are style properties like `fill`,
but their values are classed lists (`class_shade`, `class_pattern`,
`class_shadow`, `class_mark`), built on lists so that tibble rows can be
grouped by them. They cannot be drawn as aesthetics, so a layer that has one
is wrapped: `shade_geom()` returns a geom function whose layer is rebuilt
with a `draw_layer` that adds the gradient, pattern, or shadow after the
geom draws. Marks and waves wrap the grob ggarrow returns. All of these
finish at draw time. [Draw-time work](#draw-time-work) lists them.

## From object to picture

1. **`+`.** Adding an `has_style` object to a ggplot dispatches
   `update_ggplot(<has_style>, <ggplot>)` (`generics.R`), which adds
   `as.geom(object)`. `ob_group`, `ob_path_diagram`, `ob_graph`, and `ob_latex`
   have their own `update_ggplot` methods. A `+` method for `class_gg` and
   `ob_shape_list` covers the rest.
2. **`as.geom()`** builds `get_tibble_defaults(x)`: the shape's table with
   each empty style column filled from the geom's defaults
   (`get_tibble_defaults_helper()`, with `default_style_geom_shape()` or
   `default_style_geom_arrow()` for shapes that use those geoms). Then it
   calls `make_geom_helper()`.
3. **`make_geom_helper()`** (`generics.R`) is the one place a layer is
   made: drop `omit_names`, add `group` so `I()` does not disturb drawing
   order, nest by the `not_mappable` columns, and call the geom function
   once per nest with `aes()` built by `aes_injection()`. Units are stored as
   numbers in the table and restored here. The call is made from
   `globalenv()` so the layer does not capture an internal frame (which made
   saved plots hundreds of MB; `test-serialize.R` guards it).
4. **A label** is a second layer. `as.geom(<shape>)` returns
   `list(shape_layer, label_layer)`; the label comes from `x@label`, an
   `ob_label` stored on the shape (CLASS-2, CLASS-5, CLASS-8).
5. **`ggdiagram()`** (`a_early.R`) returns a `ggplot()` with `theme_void`
   and `coord_diagram()`. Its font, line, and point arguments are kept with
   the plot (attribute `geom_defaults`, class `ggdiagram_plot`) and are for
   that plot only. Geoms look defaults up in the geoms themselves, so
   `with_geom_defaults()` puts the plot's there and puts back what was there
   before. It does so at three times: when an object is added
   (`add_as_geom()`; a connector that ends at a label measures the label
   then), when the plot is built (`ggplot_build.ggdiagram_plot()`), and when
   it is drawn (`ggplot_gtable.ggdiagram_built()`). Code that runs later
   still (a grob's `makeContent()`) sees the session's defaults, so what it
   needs must be settled while the panel is drawn, as
   `label_fixed_padding()` does. An object added with a new `update_ggplot`
   or `+` method must go through `add_as_geom()`.

### `GeomShapeDiagram`

`ggforce::geom_shape` reads a numeric `radius` (ggdiagram's `vertex_radius`)
as a fraction of the panel, which erased small shapes. `GeomShapeDiagram`
(`helpers.R`) converts a plain number to a fraction of the panel's x range,
so it means plot units; a `grid::unit()` passes through. It is exact when the
axes share a scale, which `ggdiagram()`'s coord guarantees.

## Labels

An `ob_label` is a table of text boxes: `center`, `label`, `angle`, `hjust`,
`polar_just`, `position`, `text_width`, `box_width`, `sloped`, and so on.
It is also the label of other shapes. Things to know:

- **Where it lives.** A shape's `@label` holds an `ob_label` (or
  `character(0)`). The constructor makes it from a string with
  `centerpoint_label()`, which puts an `ob_label` at the shape's center and
  warns if it has another (`check_label_center()`), so code that gives a new
  shape the label of an old one centers the label first (as `@circle` of an
  arc does); a label set
  later is placed by the shape's constructor, too (`place_new_label()`, in the
  setter of `pr_label`, `labels.R`). An `ob_label` made without a center is
  marked until it gets one (`label_unplaced()`). Text goes through `label_markdown()` before it
  reaches ggtext (CODE-2a).
- **Placement is fixed when the shape is made.** A segment's, arc's, or
  Bézier's label stores its center at construction; later changes to the
  shape move it only through the verbs that call `move_label()` (CLASS-5).
- **Text on a curve** uses geomtextpath, so it is a different layer from text
  in a box. Segments, paths, and connectors choose between them with
  `label_sloped`, and may emit both when the values are mixed. For a segment,
  an empty `label_sloped` leaves the choice to the length of the text
  (`text_slopes()`, ARG-1).
- **A connector can be cut back to its label.** `connect()` gives each layer
  `label_end_info()` so that `resect` can be measured from a label's box,
  which is known only at draw time.
- **`valign` is worked out when drawn.** `label_shape_room()` gives a label the
  outline of its shape, and `makeContent.ggdiagram_valign_label()` moves its
  box up or down to the edge once its size is known. `check_diagram()` does the
  same with `label_valign_shift()`.
- **Boxes are measured on the device.** `ggdiagram()` draws with
  `CoordDiagram`, a `CoordCartesian` with a fixed ratio that, in
  `setup_params()`, measures every label box in mm and, in
  `setup_panel_params()`, widens the limits until each fits. To let the coord
  see them, `make_geom_helper()` copies a label's padding, margin, and widths
  into `label_box_*` data columns. On a plot not made by `ggdiagram()`, add
  `label_room()` (`data_plots.R`) to get the same widening.

## Spatial verbs

All are S7 generics (or functions over them) that return new objects.
Counts are methods registered, read from the loaded package.

| Verb | Dispatches on | Notes |
|---|---|---|
| `place(x, from, where, sep)` | `x`, `from` (11 methods) | Most shapes get it from `centerpoint`; a few pairs (e.g., a line and a circle) have their own |
| `connect(from, to, ...)` | `from`, `to` (14) | See below |
| `intersection(x, y)` | `x`, `y` (about 70 method definitions) | Exact for lines, segments, circles, ellipses; arcs and curves are found numerically (`curve_params()`, `curve_crossings()`) |
| `inside(x, y)`, `distance(x, y)`, `projection(p, object)`, `midpoint()` | various | |
| `nudge`, `rotate`, `rescale`, `reflect`, `affine` (`stretch.R`) | `object` (11–23 each) | Each moves a shape's label with it (`move_label()`); transformations take style properties of the result in `...` (`transform_set()`) |
| `ob_array(x, k, sep, where)` | `x` (14) | Copies a shape; `k = c(rows, columns)` makes a grid with ids `r1c2` |
| `bind()`, `unbind()` | `x` (6 each) | Combine and split objects of one class (CLASS-5); `[` with `ob_shape_list` and `unique()` rely on them |
| `ob_variance()`, `ob_covariance()` | `centerpoint` | Loops and arcs for SEM, shared by every shape with a center |
| `equation()`, `label_object()` | lines, circles, ... | Text descriptions |

### `connect()`

With `trunk`, `connect_trunk()` (`connect_trunk.R`) makes the elbow connectors
of one shape together: one path has the shared stem, the others start where
they leave it, and ends that meet a line have no arrowhead or `resect`.

`R/connect.R`, with CODE-4a for the rules. The base method is
`connect(<ob_point>, <ob_point>)`, which makes the segment, arc, Bézier
curve, or elbow `ob_path`, and lists all of `connect()`'s arguments. Every
other method is made with `connect_method(function(from, to, args, call))`,
which finds the start and end points, trims them to the shape's edge, and
calls `connect()` again with `connect_points(p_from, p_to, args)`. Elbow
connectors (a `route` other than `"straight"`) and connectors to lines are
intercepted by the wrapper before it reaches `fn`. `trim_connector()` cuts
arcs and Bézier curves at the shapes' edges. A new argument added to the
generic reaches every method unchanged.

Because the endpoint of an arc is found by intersecting a curve with an
edge, it can be off by up to one drawn point (about 0.01 units); this is
recorded in `dev/priorities.md`.

## Assemblies

- **`ob_group`** (`group.R`). A list of members (shapes, connectors, labels,
  other groups) in drawing order. It has no style of its own: reading or
  setting a style property reads or sets the members'. It is placed,
  rotated, and connected by its **frame** (`group_frame()`): the box around
  the members, or a member that fills it.
- **`ob_parts()`** (`parts.R`) makes rectangles side by side and puts them
  in an `ob_group`. There is no class for them.
- **`ob_outline()`** (`outline.R`) returns an `ob_polygon` that follows a set of
  objects' edges. It does not follow them if they move later.

## Diagram builders

These turn a model or an edge list into a whole diagram of ordinary objects
and keep enough to rebuild it when a part moves. *(skimmed; the design is in
`dev/lavaan-design.md`, whose "Decisions made" supersede its options.)*

### `ob_path_diagram()` (`path_diagram.R` and the files after it)

```
lavaan fit │ syntax │ parameter table
   │ path_partable()                 one table of parameters
   ▼
path_layout()                        rank (layer) and order of each variable, then x, y
   │   node_ranks(), path_primary_parents(), path_spread(),
   │   path_general_factor()          (layer 0, across from the group factors)
   │   path_serial_mediators()        (two mediators, raised so that paths are straight)
   │   path_growth_factors()          (in order of the power of time)
   │   path_growth_step(), path_growth_gaps() (as far apart as the waves, loadings on one line)
   ▼
nodes from makers                    observed / latent / composite / error  (ob_observed, ob_latent, ob_composite, ob_error)
   │
   ▼
connector recipes                    each path, variance, covariance kept as a recipe:
   │                                 its maker, label, id, endpoints, later restyle() settings
   ▼
path_geometry() fills each recipe from the current nodes → objects
   ▼
ob_path_diagram                      parts: covariances, variances, paths, errors,
                                     intercepts, observed, latent, composites, error_labels,
                                     corner_labels
```

- The parts are properties. Setting a node part (`dg@observed["x1"]@center <- ...`
  or `place(dg, ...)`) runs a setter that rebuilds everything attached to the
  nodes that moved, from the recipes (`path_rebuild()`).
- Within a rebuild, straight paths of the same kind are made by one call to
  the maker and then taken apart (`path_make_together()`), if the maker is
  `connect()` itself. Other makers are called once for each path.
  `test-path-together.R` compares the two ways.
- After a move, the rebuild waits, so that a chain of moves is rebuilt once
  (`path_deferred()`, in `path_build.R`). The attribute `waiting` is an
  environment with the ids of the connectors and a copy of the diagram as the
  move left it. Reading `@recipes`, `@paths`, `@variances`, `@covariances`, or
  `@corner_labels` rebuilds them from that copy (`path_part_getter()`,
  `path_drawn()`), and setting one puts all of them in the diagram first
  (`path_settle()`). So code outside `path_deferred()` never sees old
  connectors, but reading a recipe costs a rebuild: code that needs only the
  names or roles in the recipes reads `path_unread(x)`. `restyle()` of
  connectors does not wait, because making them is what checks the settings,
  and neither do diagrams in which a rebuild moves nodes (`path_can_wait()`).
- Connectors are made from copies of the nodes without style, so a style that
  differs from the one a connector was made with was set by hand with `@`.
  Each recipe holds that look (`look`), and the changes found since
  (`by_hand`), which are set again on the new connector; a setting given to
  `restyle()` later replaces them. `ob_graph()` does the same
  (`note_by_hand()`, `set_by_hand()`, `drop_by_hand()`, in
  `diagram_helpers.R`).
- Whenever connectors are rebuilt, lined up, or omitted, labels of regressions
  slide along their paths, clear of other labels, paths, and nodes
  (`path_slide_labels()`, in `path_align.R`). It reads the connectors as
  drawn, and keeps the positions in the recipes. Aligned labels and those
  given a `position` stay. Diagrams with moderators spread their labels
  instead (`path_spread_moderator_labels()`).
- Variances share one `width` (`path_variance_width()`, in `path_build.R`),
  measured from the nodes, and from how many covariances
  crowd a side, at each rebuild. If it changes (a node was made
  smaller, or omitted), all of them are redrawn. A variance with a `theta` or
  `width` of its own, and those on error nodes, are left out
  (`path_shares_width()`).
- Covariances of observed variables beside variances or error nodes are placed
  by `path_cov_beside()`: their ends are spread between the variance and the
  corner, so they are redrawn when the shared `width` changes.
- Covariances of mediators leave from their facing sides: those of neighbors go
  straight between them (`path_cov_faces()`), and others go around the mediators
  between them (`path_cov_goes_around()`, `path_cov_around()`).
  `path_turn_variances()` moves the variances there to a corner, and
  `path_faced()` and `path_around_gaps()` make room.
- `path_passed()` finds middle layers that two or more paths go through in a
  first layout, and `path_layout()` spaces their variables wider (DRAW-9),
  unless `node_sep` or `node_spacing` is given.
- A wide row of indicators is further from its latent variables, unless
  `layer_sep` or `layer_spacing` is given: `path_layer_gaps()` measures a first
  layout, and `path_layout()` takes the result as its least distances.
  `path_label_gaps()` does the same for the labels of the loadings, which need
  more of a wider diagram, as text does not shrink with it.
- Loadings of an indicator that several latent variables share are spread over
  its side (`path_loading_end()`), so `path_rebuild()` and `omit()` redraw them
  together.
- The makers are arguments (`observed = ob_observed`, `path = redefault(connect, resect = 2)`),
  so a user restyles a role with `redefault()` and no new vocabulary.
- `restyle()`, `omit()`, `place()`, `arrange_indicators()`, and `align_labels()`
  act on a selection by id or by relationship (`indicators_of()`,
  `paths_to()`, ...), then rebuild.
- Panel models (`path_waves.R`): with `waves`, `path_wave_layout()` takes the
  place of `path_layout()`. Its layers are the rows (random intercept,
  indicators, variables), so labels are aligned and arcs drawn as elsewhere;
  `path_wave_connectors()` keeps the rest in the recipes, as `restyle()` does.
- Small structural models (`path_columns.R`): if `path_columns_suit()` (or
  `columns = TRUE`), `path_columns_layout()` takes the place of `path_layout()`,
  as `path_wave_layout()` does. Its layers are the columns, with the indicators
  first and last, and `path_columns_connectors()` keeps the sides of
  covariances and the places of labels in the recipes.
- Composites (`path_composites.R`) are laid out as latent variables are:
  `path_indicator_ops` has both `=~` and `<~`, and `path_construct_types` both
  types of node. The recipe of a weight is a loading with `made = TRUE`, and has
  the composite first in `vars`, though its arrow ends there
  (`path_arrow_vars()`): `path_geometry()` turns it around last.
  `path_composite_rows()` chooses the variances and covariances to leave out.
  They stay in `@data`.
- Satellites: multiple groups (`path_groups.R`: the diagram holds a whole
  diagram per group in `@groups`, all built from one parameter table so they
  share a layout, and what is done to the main parts is done in each group),
  several models (`path_models.R`: each model is a group, and the columns
  `missing` and `differs` of its table choose the paths that are dashed),
  two-level lavaan models (`path_levels.R`: a diagram is made of each level, and
  `path_join_levels()` puts their nodes and recipes into one, with recipes of
  role `"part"` for the arrows to the scores. `@levels` has the variables of each
  level, and `path_level_view()` shows path_geometry() and others only the level
  they draw, since layers and directions are those of a level. A random slope is
  made a variable of the between level by `path_slope_tables()`, and the name on
  its path is the column `slope_label`, read by `path_name_labels()`. `@bands` are sized
  when read, by `path_level_bands()`),
  long chains of variables drawn as stairs (`path_staircase.R`: the row that
  `path_layout()` makes is folded), feedback loops (`path_loops.R`: variables of a loop share a
  layer), moderators drawn as arrows to paths (`moderators.R`), multilevel
  models (`multilevel.R`), variance shares (`variance_shares.R`), the list of defined effects
  (`path_effects.R`: `path_defined_effects()` works out what each formula is
  from the labels of the paths when the diagram is made, and
  `path_place_effects()` writes and places the list when it is drawn), paths as
  wide as their intervals (`path_intervals.R`: `path_interval_end()` spreads the
  ends when the paths are built, and `path_draw_intervals()` draws the bands
  under the paths as they are when the diagram is added to a plot), and how
  residuals are drawn (`residual_style.R`, `class_residual_style`). Residuals
  start on the side that `path_outward()` gives; `path_clear_sides()`,
  `path_turn_variances()`, and `path_residuals_off_paths()` then turn those that
  are in the way of a path or covariance (not with waves or columns).

### `ob_graph()` (`graph*.R`)

The same idea for an edge list or a DAG (`graph_dag.R` reads one):
`graph_layout()` ranks and orders nodes, `graph_routes()` finds a path for
each arrow that misses the nodes, `graph_label_positions()` keeps their labels
apart (`slide_labels()`, in `diagram_helpers.R`), `graph_loop_*()` draws arrows from a node to itself, and `ob_graph`
keeps the arrows as recipes so they can be redrawn after a move
(`graph_redraw()`, in `graph_build.R`). `restyle()` and
`omit()`, which are defined with `ob_path_diagram`, hand an `ob_graph` to
`graph_restyle()` and `graph_omit()`.

With `trunk`, `graph_trunks()` (`graph_trunks.R`) plans the arrows between
neighboring layers before the others find their ways: which ones branch or
merge, where each trunk meets its nodes (`graph_ports()`), and which crossbars
come first (`graph_crossbars()`). The lines are from `trunk_lines()`, as in
`connect()`. The other arrows of those nodes use the sides that are free.

## Draw-time work

These all follow one pattern: store a value in the object, and let a grid
method or a coord finish it once the device is known. When something
"looks different in a different size figure," look here.

| What | Where | How |
|---|---|---|
| Room for label boxes | `CoordDiagram` (`label_coord.R`); `label_room()` (`data_plots.R`) | Measure boxes, widen limits |
| Colors of a line's labels, and of their boxes | `page_label_layers()`, `label_match_page()` (`label_draw.R`); `CoordDiagram$setup_data` | The coord finds the filled shapes behind each; the geom's `use_defaults()` has the theme, gives the box the color behind it, and makes the text readable |
| Overflow warnings and `check_diagram()` | `label_overflow_grob()` (`label_fit.R`), `check_diagram.R` | `CoordDiagram$draw_panel` adds marker grobs around layers that ask to be checked; `check_diagram()` draws the plot and reads the result back *(skimmed)* |
| Gradients (`shade`), patterns, shadows | `shade_layer()` (`shade.R`, `pattern.R`, `shadow.R`) | Wraps `draw_layer`; grobs are marked and filled when drawn. Needs a device with gradient support (R 4.1+), and vdiffr's SVG engine draws none, so these are tested by value (TEST-5) |
| Labels at the middle of what is seen of an arrow | `label_middle_layers()`, `makeContent.ggdiagram_middle_label` and `..._middle_textpath` (`label_middle.R`) | The label layer has the layers of its lines; its geom rebuilds each line's grob to measure the heads and gaps, and the label is moved by the difference (only if its `position` is `NA`; DRAW-16) |
| Marks on lines | `mark_lines()`, `makeContent.ggdiagram_marked` (`mark.R`) | Reads the line's mm geometry from ggarrow's grob |
| Wavy lines | `wave_lines()`, `makeContent.ggdiagram_wave` (`wave.R`) | Same |
| Rounded corners | `GeomShapeDiagram` | Number → fraction of panel width |
| Arrowhead shrinking | Options `ggdiagram.arrowhead_length` and `ggdiagram.shrink_arrowheads` | Arrows too short for their heads draw smaller heads (`shrink_short_arrows()`), and so do elbow connectors whose last leg is, once a rounded corner has been drawn as tight as it can be (`fit_heads_to_legs()`; both in `gradients.R`). Code that measures a drawn arrow calls both |
| Connectors cut to a label's box | `label_end_info()` (`connect.R`) | See Labels |

## Shared state and install-time machinery

- **Options** (`options.R`) hold the defaults that users can change (CODE-6):
  `diagram_options` lists each with its default and a check, and
  `diagram_option()` reads one, when an object or plot is made.
  `choose_options()` asks its questions, and `diagram_settings()` makes its
  list, from the same table, so a new option needs only a row there and one
  in the help page. `ink` and `fill` are read when an object is made (and
  again for styles that are unset when it is drawn), and `ggdiagram()` gives
  `ink` and `paper` to its theme. A color theme (`color_theme.R`, the option
  `theme`) is where `option_default()` looks for `ink`, `paper`, and `fill`
  that are not set, so code that reads those options follows it.
  `path_color_by()` (`path_colors.R`) is the last step in making a path
  diagram. It restyles the parts that still have the default colors, so the
  colors are kept in the recipes, as those from `restyle()` are. The box of a label that is not on a line
  takes the theme's `paper` when the plot is built (`label_on_paper()`).
  `set_default_arrowhead()` and `set_default_arrowhead_length()` set theirs.
- **`the`** (`a_early.R`) holds the package's own state (e.g.,
  `the$arrow_head`, its arrowhead). `.ggd_cache` holds private caches.
- **State that lasts for one call** is in environments too, so that functions
  deep in a call can see it:

  | Environment | Set by | Holds |
  |---|---|---|
  | `path_node_cache`, `path_defer` | `path_build.R` | The bare nodes, and the connectors still to rebuild, while a path diagram is changed or rebuilt |
  | `label_html_kept`, `label_sizes_kept` | `label_fit.R`, `label_sizes.R` | The HTML and the sizes of the latest labels, which are each measured and drawn (kept after the call) |
  | `path_known` | `path_groups.R` | The diagram parts are chosen from while each group is changed, and the parameter tables whose p-values choose paths by significance, and that say which paths are missing from a model |
  | `path_riding` | `multilevel.R` | Whether nodes are being moved by the package rather than by hand |
  | `the$page_view`, `the$page_view_building` | `page_view()` (`connect.R`) | The last plot asked about and its view (kept after the call) |
  | `the$short_arrows`, `label_overflow` | drawing; read by `check_diagram()` | Arrows and label text that did not fit |
  | `label_sizes_kept` | `label_sizes.R` | The latest measured label sizes (kept after the call) |
- **`zzz.R`** does three things at install or load time, all to keep objects
  small and fast, none changing behavior: `strip_class_srcrefs()` and
  `force_srcfile_bindings()` stop saved objects from carrying the package
  source (a plot of one labeled rectangle once serialized to 388 MB);
  `slim_method_signatures()` removes copies of whole classes from S7 method
  signatures (the first `intersection()` call took 3 s loading them); and
  `compile_s7_methods()` byte-compiles methods, which `R CMD INSTALL` does not
  do for S7 method tables. The last runs only on install, so
  `pkgload::load_all()` does not compile.
- **`do_nothing()`** in `a_early.R` is never run. It names packages used only
  through `::` so that `devtools::check()` finds them.

## Load order

R runs top-level code in file order at build time, so `Collate` in
`DESCRIPTION` is order-sensitive and a class must come after the classes it
uses (CODE-4). The order follows the layers above: foundations (with the
four helper files straight after `helpers.R`), decorations, `style.R`, points, labels (what draws them before the class), `centerpoint.R`, lines and curves,
closed shapes, `connect.R`, the diagram builders, the other verbs, assemblies,
`check_diagram.R`, `zzz.R`. `sem.R` comes after `ellipses.R` because it calls
`redefault(ob_ellipse, ...)` at build time. New files go in `Collate`.

## Dependencies on other packages' internals

These break silently when a package changes. Look here first after an
upgrade. `ggdiagram` states minimums in `DESCRIPTION`. Those of ggarrow,
geomtextpath, ggforce, ggtext, and gridtext have canary tests
(`test-canary.R`, TEST-6), which name the functions that rely on what changed;
the others do not.

- **ggplot2 (>= 4.0.4).** S7 `update_ggplot()` for adding objects; `CoordDiagram`
  subclasses `CoordCartesian` and overrides `setup_params`,
  `setup_panel_params`, and `draw_panel`; geom defaults can refer to the
  theme (`from_theme()`), which `label_boxes_mm()` works around.
- **ggforce.** `GeomShape$draw_panel(expand, radius)` and `shapeGrob()`'s
  reading of a plain radius (the cause of the 2026-12 `vertex_radius` bug);
  the fields of its `shape` grob (`x`, `y`, `id`, `expand`, `radius`), whose
  corners `makeContent.ggdiagram_shape()` rounds, and that it becomes a polygon;
  `GeomCircle`, whose defaults ellipses use too (ggforce exports no
  `GeomEllipse`).
- **ggarrow.** The `arrow_path` grob class, which `mark_lines()` and
  `wave_lines()` retag; its fields (`id_rle`, `shaft_width`, `resect`, ...);
  how much of a line an arrowhead takes, which `ornament_setback()` works
  out again; and the argument names `make_geom_helper()` passes
  (`length`, `length_head`, `stroke_*`, `resect_*`, `distort`).
- **geomtextpath.** The line in a `labelpath` grob's `textpath$data`, which
  `page_bend_grob()` bends, and `GeomLabelpath$draw_panel`'s argument list, copied in
  `GeomBentLabelpath` because ggplot2 only passes the parameters a
  `draw_panel` names.
- **ggtext.** `GeomRichText$default_aes`, and `$draw_panel`, which
  `GeomLabelText` replaces.
- **gridtext.** The boxes and words in its grobs, which `move_to_letters()`
  and `makeContent.ggdiagram_label_check()` read (`xext` and `yext` of a
  `richtext_grob`'s children, the box and text grobs of a `textbox_grob`);
  that their sizes include padding; and the few tags it draws. It has no
  strikeout, so `strike_out()` marks such labels, and
  `makeContent.ggdiagram_strikeout()` adds the lines when they are drawn. It
  finds the struck words by making the label again with colors for its spans
  (`struck_words()`).
- **S7 (>= 1.0.1).** Every argument reaches a method as "supplied"
  (hence ARG-2a's rule on generics); `S7_class_ref` and method-signature
  attributes are rewritten in `zzz.R`; a method table is an environment
  (`attr(generic, "methods")`).
- **grid.** Gradient fills and patterns (R 4.1+).

## Structural debt

Recorded so a change does not make it worse; roughly in order of payoff.
Items about rules go in CONVENTIONS' open-inconsistencies table instead.

1. **Path diagrams and graphs each have their own recipes.**
   `path_geometry()` and `path_rebuild()` do for one what `graph_redraw()`
   does for the other, and `restyle()` and `omit()` branch to
   `graph_restyle()` and `graph_omit()`, so a change to one often needs the
   same change in the other. What they already share is in
   `diagram_helpers.R` (ranking nodes, estimating label sizes, sliding labels
   clear of each other, setting the text and properties of labels, keeping
   styles set by hand) and `path_place.R` (moving
   nodes, for both despite its name). Whether to merge the rebuilding itself
   is undecided. Labels are placed by two pieces of code, on purpose:
   `slide_labels()` for graphs and path diagrams, and
   `path_spread_moderator_labels()` for diagrams with moderators. A
   moderator's arrows can share a start or a line, so their labels must be
   spread out for a reader to tell whose each is. `slide_labels()`, which
   only keeps a label off what it covers, stacked them (tried 2026-12-25).
2. **Some state is passed through environments rather than arguments.** See
   [Shared state](#shared-state-and-install-time-machinery). A function that
   reads one gives a different answer inside the call that set it, which its
   arguments do not show. Most are reset with `on.exit()`. Do not add one
   where an argument would do.
3. **Draw-time grob surgery** (marks, waves, shades, label boxes) depends on
   the shape of other packages' grobs (see the dependency list). What it
   relies on has canary tests (TEST-6), so a change is noticed, but it would
   still have to be followed.

## Testing

`tests/testthat/test-<shape>.R` per shape (TEST-3); `test-conventions.R`
checks the rules marked *Checked* in CONVENTIONS; `test-visual.R` holds the
vdiffr snapshots (TEST-5); `test-canary.R` checks what ggdiagram relies on in
other packages (TEST-6); `test-serialize.R` guards saved-object size;
`test-data-plots.R` checks that every shape's layer ignores the plot's own
aesthetics (CLASS-6). Cadence and the CRAN time limit are in TEST-4.
