# Draw a shadow under a shape

`shadow_drop()` makes a drop shadow, as in TikZ's `shadows` library: a
copy of the shape in a dark, partly transparent color, drawn under the
shape and moved down and to the right. Give it to the `shadow` property
of circles, ellipses, rectangles, polygons, regular polygons, stars,
Reuleaux polygons, intercepts, wedges
([`ob_wedge()`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md)),
and circular segments
([`ob_circular_segment()`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md)),
or to
[`ob_style()`](https://wjschne.github.io/ggdiagram/reference/ob_style.md).
`shadow = TRUE` makes a drop shadow with the defaults.

## Usage

``` r
shadow_drop(
  x_offset = 1,
  y_offset = -1,
  color = "black",
  alpha = 0.3,
  blur = 0
)
```

## Arguments

- x_offset, y_offset:

  How far the shadow is moved right and up from the shape, in mm. The
  defaults move it 1 mm right and 1 mm down.

- color:

  The color of the shadow

- alpha:

  The opacity of the shadow, from 0 (none) to 1 (solid)

- blur:

  How far the edge of the shadow fades out, in mm. 0 makes a sharp edge.

## Value

A shadow, to give to the `shadow` property of a shape

## Details

The offsets and the blur are in mm, so a shadow keeps its size however
large its shape is or however the plot is scaled. The light that casts
the shadow does not move with the shape, so shadows are not turned by
[`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md) or
mirrored by
[`reflect()`](https://wjschne.github.io/ggdiagram/reference/reflect.md).
The shape's `alpha` applies to its shadow as well. Each layer's shadows
are drawn under all of the layer's shapes, and over the layers drawn
before it.

A blurred shadow (`blur > 0`) is drawn as many faint copies of the
shape, spread over a circle of radius `blur`, so that its edge fades
out. It needs no special graphics device.

## Examples

``` r
ggdiagram() +
  ob_rectangle(
    width = 2,
    height = 1,
    fill = "white",
    shadow = shadow_drop()
  ) +
  ob_circle(
    ob_point(2.5, 0),
    radius = 0.6,
    fill = "lightyellow",
    shadow = shadow_drop(x_offset = 1.5, y_offset = -1.5, blur = 1)
  )
```
