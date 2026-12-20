# Get a circle from 3 points

Makes the circle that passes through three points. The points must not
lie on one line.

## Usage

``` r
circle_from_3_points(p1, p2 = NULL, p3 = NULL, ...)
```

## Arguments

- p1:

  an
  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  with 3 points, or an
  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  with 1 point (with `p2` and `p3`)

- p2:

  an
  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  with 1 point, or `NULL` (the default) when `p1` has 3 points

- p3:

  an
  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  with 1 point, or `NULL` (the default) when `p1` has 3 points

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  arguments passed to
  [`ob_circle`](https://wjschne.github.io/ggdiagram/reference/ob_circle.md)
  (e.g., `color` or `label`)

## Value

an
[`ob_circle`](https://wjschne.github.io/ggdiagram/reference/ob_circle.md)
object

## Examples

``` r
circle_from_3_points(ob_point(1,1),
                     ob_point(2,4),
                     ob_point(5,3))
#> ── <ob_circle> 
#> # A tibble: 1 × 3
#>       x     y     r
#>   <dbl> <dbl> <dbl>
#> 1     3     2  2.24

# The 3 points in one ob_point
p <- ob_point(c(1, 2, 5), c(1, 4, 3))
ggdiagram() +
  circle_from_3_points(p, color = "dodgerblue") +
  p
```
