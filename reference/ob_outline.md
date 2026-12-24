# An outline around objects

Draws an outline that follows a set of objects, for a region behind
them: a cluster in a graph, a factor and its indicators, or a level of a
model. It stays `fit_sep` away from the edges of all of them.

To draw a rectangle, circle, or ellipse around objects instead, use
`fit` in
[`ob_rectangle()`](https://wjschne.github.io/ggdiagram/reference/ob_rectangle.md),
[`ob_circle()`](https://wjschne.github.io/ggdiagram/reference/ob_circle.md),
or
[`ob_ellipse()`](https://wjschne.github.io/ggdiagram/reference/ob_ellipse.md).

## Usage

``` r
ob_outline(
  ...,
  type = c("hull", "contour"),
  fit_sep = 0.25,
  avoid = NULL,
  avoid_sep = fit_sep,
  label = character(0),
  style = S7::class_missing,
  id = character(0)
)
```

## Arguments

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  the objects: shapes, lines, labels, points, groups, or lists of them;
  or a diagram and names of its parts (see What is enclosed). Named
  arguments are style properties of the outline (see
  [`ob_style`](https://wjschne.github.io/ggdiagram/reference/ob_style.md)).

- type:

  `"hull"` (the default) for the shape of a rubber band around the
  objects, or `"contour"` for one that follows the gaps between them

- fit_sep:

  distance between the objects' edges and the outline, 0 or more

- avoid:

  objects to leave out: an object, a list of them, or names of parts of
  the diagram in `...`

- avoid_sep:

  distance between the edges of the objects in `avoid` and the outline

- label:

  A character, angle, or
  [`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  object, at the center of the outline

- style:

  an
  [`ob_style`](https://wjschne.github.io/ggdiagram/reference/ob_style.md)
  for the outline

- id:

  character string to identify the outline

## Value

an
[`ob_polygon`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md)
with one polygon

## Details

The outline is an
[`ob_polygon`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md).
It can be connected to, placed, moved, and styled as other polygons are.
Without a `fill`, it is a line (black, unless `color` is given); with a
`fill` alone, it has no line. It does not follow objects that are moved
later, so make it after they are where they go. Add it to the plot
before them, so that it is drawn behind them.

To label an outline, put a label beside it (e.g.,
`place(ob_label("Cluster 1"), outline, "above", sep = 0.1)`). The
`label` of the outline itself is at its center, where an object may be.

## What is enclosed

Shapes and lines are enclosed whole, and groups and lists by their
members. A label or a point counts as its center, because its size is
not known until it is drawn.

After a diagram made by
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
or
[`ob_graph()`](https://wjschne.github.io/ggdiagram/reference/ob_graph.md),
names choose its parts, as in
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md):
`ob_outline(dg, "visual", indicators_of("visual"))`. `avoid` can name
parts of the same diagram. A diagram alone stands for all its nodes.

## Objects left out

The outline bends around the objects in `avoid`. If one is well inside,
the outline opens to it from the nearest edge. Objects that are enclosed
keep at least half of `fit_sep`, so an object that is very close to them
may not be left out entirely. An object that the enclosed objects
surround cannot be left out, and gives a warning.

## See also

[`ob_group()`](https://wjschne.github.io/ggdiagram/reference/ob_group.md),
which makes objects act as one

## Examples

``` r
a <- ob_circle(ob_point(0, 0), radius = 0.6)
b <- ob_rectangle(ob_point(4, 1), width = 1.6, height = 1)
d <- ob_ellipse(ob_point(2, 3.5), a = 1, b = 0.5)
other <- ob_circle(ob_point(2, 1.2), radius = 0.3, fill = "gold")

hull <- ob_outline(a, b, d, fill = "gray90")
ggdiagram() + hull + a + b + d


# closer, and around an object that does not belong
contour <- ob_outline(a, b, d, type = "contour", avoid = other)
ggdiagram() + contour + a + b + d + other


# nodes of a diagram, by name
dg <- ob_graph(data.frame(from = c("a", "a", "b", "c"), to = c("b", "c", "d", "d")))
ggdiagram() +
  ob_outline(dg, "b", "c", linetype = "dashed", color = "firebrick") +
  dg
```
