# Fill shapes with lines or dots

`pattern_lines()`, `pattern_crosshatch()`, and `pattern_dots()` make
patterns of evenly spaced lines, crossed lines, and dots, as in TikZ's
`patterns` library. Give them to the `pattern` property of circles,
ellipses, rectangles, polygons, regular polygons, stars, Reuleaux
polygons, intercepts, wedges
([`ob_wedge()`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md)),
and circular segments
([`ob_circular_segment()`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md)),
or to
[`ob_style()`](https://wjschne.github.io/ggdiagram/reference/ob_style.md).
The name of a pattern (`"lines"`, `"crosshatch"`, or `"dots"`) given as
`pattern` makes that pattern with its defaults.

## Usage

``` r
pattern_lines(
  angle = 45,
  spacing = 2,
  color = diagram_option("ink"),
  linewidth = 0.25
)

pattern_crosshatch(
  angle = 45,
  spacing = 2,
  color = diagram_option("ink"),
  linewidth = 0.25
)

pattern_dots(
  angle = 45,
  spacing = 2,
  size = 0.6,
  color = diagram_option("ink")
)
```

## Arguments

- angle:

  The direction of the lines, or of the rows of dots: a number (degrees)
  or an
  [`ob_angle`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md).
  0 makes horizontal lines, and 90 vertical ones. In
  `pattern_crosshatch()`, a second set of lines runs at `angle + 90`.

- spacing:

  The distance between the lines, or between the dots, in mm

- color:

  The color of the lines or dots

- linewidth:

  The width of the lines, in the units of ggplot2's `linewidth` (about
  0.75 mm each)

- size:

  The diameter of the dots, in mm

## Value

A pattern, to give to the `pattern` property of a shape

## Details

A pattern is drawn over the shape's `fill` (or its `shade`), and under
its border. It is cut to the shape's edge, and its lines and dots keep
their size and spacing however large the shape is, so patterns suit
diagrams printed in black and white. When a shape is turned with
[`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md) or
mirrored with
[`reflect()`](https://wjschne.github.io/ggdiagram/reference/reflect.md),
its pattern turns with it. The shape's `alpha` applies to the pattern's
color.

Patterns are cut to the shape with grid clipping paths (R 4.1 or later),
so they need a graphics device that can draw them, such as ragg, svg,
cairo, or pdf. A device that does not report that it can (e.g., the
default [`png()`](https://rdrr.io/r/grDevices/png.html) device on
Windows) draws the shape without its pattern, with a warning once per
session.

## Examples

``` r
ggdiagram() +
  ob_rectangle(width = 2, height = 2, pattern = pattern_lines()) +
  ob_circle(
    ob_point(2.5, 0),
    fill = "lightyellow",
    pattern = pattern_crosshatch(spacing = 3, color = "gray40")
  ) +
  ob_ngon(
    ob_point(5, 0),
    n = 6,
    fill = "white",
    pattern = pattern_dots(color = "firebrick")
  )
```
