# Move an object

Moves a shape, with its label, by `x` and `y`, or by an
[`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md).
Polygons, paths, and Bézier curves move every point. For an object
holding several shapes, give one distance for all of them or one per
shape (e.g., `nudge(p, x = c(0, 2))`).

## Usage

``` r
nudge(object, x, y, ...)
```

## Arguments

- object:

  an object of one of the classes under Methods

- x:

  nudge right and left, or an
  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  giving both distances (then omit `y`)

- y:

  nudge up and down

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties of the moved object (e.g., `color`)

## Value

object of same class as `object`

## Methods

`nudge()` is an S7 generic with methods available for the following
classes:

[`ob_arc`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md),
[`ob_bezier`](https://wjschne.github.io/ggdiagram/reference/ob_bezier.md),
[`ob_block_arrow`](https://wjschne.github.io/ggdiagram/reference/ob_block_arrow.md),
[`ob_brace`](https://wjschne.github.io/ggdiagram/reference/ob_brace.md),
[`ob_callout`](https://wjschne.github.io/ggdiagram/reference/ob_callout.md),
[`ob_circle`](https://wjschne.github.io/ggdiagram/reference/ob_circle.md),
[`ob_cloud`](https://wjschne.github.io/ggdiagram/reference/ob_cloud.md),
[`ob_cylinder`](https://wjschne.github.io/ggdiagram/reference/ob_cylinder.md),
[`ob_ellipse`](https://wjschne.github.io/ggdiagram/reference/ob_ellipse.md),
[`ob_function`](https://wjschne.github.io/ggdiagram/reference/ob_function.md),
[`ob_graph`](https://wjschne.github.io/ggdiagram/reference/ob_graph.md),
[`ob_group`](https://wjschne.github.io/ggdiagram/reference/ob_group.md),
[`ob_intercept`](https://wjschne.github.io/ggdiagram/reference/ob_intercept.md),
[`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md),
[`ob_ngon`](https://wjschne.github.io/ggdiagram/reference/ob_ngon.md),
[`ob_path`](https://wjschne.github.io/ggdiagram/reference/ob_path.md),
[`ob_path_diagram`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
[`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md),
[`ob_polar`](https://wjschne.github.io/ggdiagram/reference/ob_point.md),
[`ob_polygon`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md),
[`ob_rectangle`](https://wjschne.github.io/ggdiagram/reference/ob_rectangle.md),
[`ob_reuleaux`](https://wjschne.github.io/ggdiagram/reference/ob_reuleaux.md),
[`ob_segment`](https://wjschne.github.io/ggdiagram/reference/ob_segment.md),
[`ob_star`](https://wjschne.github.io/ggdiagram/reference/ob_star.md),
[`ob_trapezoid`](https://wjschne.github.io/ggdiagram/reference/ob_trapezoid.md)

## Examples

``` r
ob_circle() |> nudge(x = 2)
#> ── <ob_circle> 
#> # A tibble: 1 × 3
#>       x     y     r
#>   <dbl> <dbl> <dbl>
#> 1     2     0     1
ob_circle() |> nudge(ob_point(2, 1), fill = "gold")
#> ── <ob_circle> 
#> # A tibble: 1 × 4
#>       x     y     r fill 
#>   <dbl> <dbl> <dbl> <chr>
#> 1     2     1     1 gold 
# Alternative to nudge:
ob_circle() + ob_point(2, 0)
#> ── <ob_circle> 
#> # A tibble: 1 × 3
#>       x     y     r
#>   <dbl> <dbl> <dbl>
#> 1     2     0     1
```
